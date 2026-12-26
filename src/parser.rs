//! Builds the syntax tree. Each function reads one rule of the grammar in the design document.

use crate::ast::*;
use crate::diagnostic::{Diagnostic, Span};
use crate::layout::{self, Piece};
use crate::lexer::{self, Kind, Lexed, Token};

type Result<T> = std::result::Result<T, Diagnostic>;

/// How deep expressions and types may stand inside each other. More could run out of stack, which is
/// 2 MB in a thread.
const MAX_DEPTH: usize = 64;

/// Reads a file. If anything is wrong, the result is one error for each part of the file that has one.
pub fn parse(source: &str) -> std::result::Result<File, Vec<Diagnostic>> {
    parse_with_marks(source).map(|parsed| parsed.file)
}

/// A parsed file, with what the formatter needs to know about its tokens.
pub(crate) struct Parsed {
    pub file: File,
    pub lexed: Lexed,
    pub starts_item: Vec<bool>,
    pub partner: Vec<usize>,
    pub marks: Marks,
}

/// What only the parser knows about the tokens. All numbers are places in the list of tokens.
#[derive(Default)]
pub(crate) struct Marks {
    /// No space before this token, such as the `(` of a call.
    pub tight_before: Vec<bool>,
    /// No space after this token, such as a minus in front of a number.
    pub tight_after: Vec<bool>,
    pub heads: Vec<Head>,
    pub bodies: Vec<BodyMark>,
}

/// An `if` or a `for`.
#[derive(Clone, Debug)]
pub(crate) struct Head {
    pub start: usize,
    pub ands: Vec<usize>,
    pub then: usize,
    pub otherwise: Option<Else>,
    /// The first token after it.
    pub end: usize,
}

impl Head {
    pub fn otherwise_token(&self) -> Option<usize> {
        self.otherwise.map(|otherwise| otherwise.token)
    }
}

/// The `else` of an `if` or a `for`.
#[derive(Clone, Copy, Debug)]
pub(crate) struct Else {
    pub token: usize,
    /// The token that its expression comes after: the `else`, or the `then` in `else why then x`. Arms
    /// have none, because they start on the line of the `else`.
    pub opener: Option<usize>,
}

/// What stands after a `=>`, `then` or `else`.
#[derive(Clone, Copy, Debug)]
pub(crate) struct BodyMark {
    pub opener: usize,
    /// The first token after it.
    pub end: usize,
}

pub(crate) fn parse_with_marks(source: &str) -> std::result::Result<Parsed, Vec<Diagnostic>> {
    let lexed = lexer::lex(source).map_err(|e| vec![e])?;
    let layout = layout::arrange(source, &lexed.tokens).map_err(|e| vec![e])?;
    let mut parser = Parser::new(source, &lexed.tokens, layout.pieces, &layout.partner);
    let (file, errors) = parser.file();
    if !errors.is_empty() {
        return Err(errors);
    }
    let marks = parser.marks;
    Ok(Parsed { file, lexed, starts_item: layout.starts_item, partner: layout.partner, marks })
}

/// Which `if` or arm an `else` belongs to depends on where it stands.
#[derive(Clone, Copy, Default)]
struct Context {
    /// After a `then` on the same line, where another `if` can't stand.
    after_then: bool,
    /// On the same line as the `=>` of an arm, where an `else` on a new line starts the next arm.
    on_arm_line: bool,
}

struct Parser<'a> {
    source: &'a str,
    tokens: &'a [Token],
    pieces: Vec<Piece>,
    /// For each token, its place among the pieces.
    piece_of: Vec<usize>,
    partner: &'a [usize],
    at: usize,
    /// The token that was read last.
    last: usize,
    next_id: u32,
    depth: usize,
    context: Context,
    marks: Marks,
}

impl<'a> Parser<'a> {
    fn new(source: &'a str, tokens: &'a [Token], pieces: Vec<Piece>, partner: &'a [usize]) -> Self {
        let mut piece_of = vec![0; tokens.len()];
        for (index, piece) in pieces.iter().enumerate() {
            if !matches!(piece.kind, Kind::Indent | Kind::Outdent | Kind::End) && !piece.span_is_empty() {
                piece_of[piece.token] = index;
            }
        }
        Parser {
            source,
            tokens,
            pieces,
            piece_of,
            partner,
            at: 0,
            last: 0,
            next_id: 0,
            depth: 0,
            context: Context::default(),
            marks: Marks {
                tight_before: vec![false; tokens.len()],
                tight_after: vec![false; tokens.len()],
                ..Marks::default()
            },
        }
    }

    // --- moving through the pieces

    fn piece(&self) -> Piece {
        self.pieces[self.at]
    }

    /// The kind of a piece further on. After the end there are only ends.
    fn ahead(&self, steps: usize) -> Kind {
        self.pieces.get(self.at + steps).map_or(Kind::End, |p| p.kind)
    }

    fn is(&self, kind: Kind) -> bool {
        self.ahead(0) == kind
    }

    fn advance(&mut self) -> Piece {
        let piece = self.piece();
        if piece.kind != Kind::End {
            self.at += 1;
        }
        if !matches!(piece.kind, Kind::Next | Kind::Indent | Kind::Outdent | Kind::End) {
            self.last = piece.token;
        }
        piece
    }

    fn eat(&mut self, kind: Kind) -> bool {
        let found = self.is(kind);
        if found {
            self.advance();
        }
        found
    }

    fn expect(&mut self, kind: Kind, wanted: &str) -> Result<Piece> {
        if self.is(kind) { Ok(self.advance()) } else { Err(self.unexpected(wanted)) }
    }

    fn text(&self, piece: Piece) -> &'a str {
        &self.source[piece.span.start..piece.span.end]
    }

    /// From `start` to the end of the token that was read last.
    fn since(&self, start: Span) -> Span {
        start.to(self.tokens[self.last].span)
    }

    fn here(&self) -> Span {
        self.piece().span
    }

    /// A new line, and not a comma.
    fn at_new_line(&self) -> bool {
        self.is(Kind::Next) && self.piece().span_is_empty()
    }

    /// The kind after the bracket that closes the one here.
    fn after_partner(&self) -> Kind {
        let close = self.piece_of[self.partner[self.piece().token]];
        self.pieces.get(close + 1).map_or(Kind::End, |p| p.kind)
    }

    fn unexpected(&self, wanted: &str) -> Diagnostic {
        let piece = self.piece();
        let found = match piece.kind {
            Kind::Next if piece.span_is_empty() => "the line ends".to_string(),
            Kind::Outdent => "the line ends".to_string(),
            Kind::Indent => "a new line starts".to_string(),
            // In a text, the end is the closing brace.
            Kind::End if piece.span_is_empty() => "the file ends".to_string(),
            Kind::Next => "there is a comma".to_string(),
            _ => format!("there is `{}`", self.text(piece)),
        };
        let error = Diagnostic::new(piece.span, format!("expected {wanted}, but {found}"));
        let after_question = self.at > 0 && self.pieces[self.at - 1].kind == Kind::Question;
        let following = if piece.kind == Kind::Next { self.ahead(1) } else { piece.kind };
        match following {
            Kind::In => {
                error.help("`in` only stands in a `for`; `names.contains(name)` asks if a value is there")
            }
            Kind::And if piece.kind == Kind::Next => {
                error.help("a step that starts with `and` stands four spaces further in")
            }
            _ if after_question && !matches!(piece.kind, Kind::Next | Kind::Outdent | Kind::End) => {
                error.help("`?` ends an expression; give the value a name first, or put it in `( )`")
            }
            Kind::Is => {
                error.help("only a name at the start of a step gets a value; `==` compares two values")
            }
            Kind::Else => error.help("an `else` answers a `then`, or starts the last arm"),
            _ => error,
        }
    }

    /// Reads something in brackets or in a body, where the rules about `else` start afresh.
    fn afresh<T>(&mut self, read: impl FnOnce(&mut Self) -> Result<T>) -> Result<T> {
        self.within(Context::default(), read)
    }

    fn within<T>(&mut self, context: Context, read: impl FnOnce(&mut Self) -> Result<T>) -> Result<T> {
        let outer = std::mem::replace(&mut self.context, context);
        let result = read(self);
        self.context = outer;
        result
    }

    fn deeper<T>(&mut self, read: impl FnOnce(&mut Self) -> Result<T>) -> Result<T> {
        if self.depth >= MAX_DEPTH {
            return Err(
                Diagnostic::new(self.here(), "this is nested too deeply").help("give a part of it a name")
            );
        }
        self.depth += 1;
        let result = read(self);
        self.depth -= 1;
        result
    }

    /// Items between brackets, with a comma or a new line between them.
    fn bracketed<T>(&mut self, close: Kind, mut item: impl FnMut(&mut Self) -> Result<T>) -> Result<Vec<T>> {
        self.advance();
        let mark = match close {
            Kind::CloseRound => "`)`",
            Kind::CloseSquare => "`]`",
            _ => "`}`",
        };
        self.afresh(|p| {
            let mut items = Vec::new();
            while !p.eat(close) {
                if !items.is_empty() {
                    let comma = p.expect(Kind::Next, &format!("a comma, a new line or {mark}"))?;
                    if p.is(close) {
                        return Err(Diagnostic::new(comma.span, "nothing stands after this comma")
                            .help("leave it out"));
                    }
                }
                items.push(item(p)?);
            }
            Ok(items)
        })
    }

    fn ident(&mut self, wanted: &str) -> Result<Ident> {
        let piece = self.expect(Kind::Name, wanted)?;
        Ok(self.ident_of(piece))
    }

    fn ident_of(&self, piece: Piece) -> Ident {
        Ident { name: self.text(piece).to_string(), span: piece.span }
    }

    fn tight(&mut self, piece: Piece) {
        self.marks.tight_before[piece.token] = true;
    }

    // --- the file

    fn file(&mut self) -> (File, Vec<Diagnostic>) {
        let mut items = Vec::new();
        let mut errors = Vec::new();
        while !self.is(Kind::End) {
            let before = self.at;
            let item = self.item().and_then(|item| match self.ahead(0) {
                Kind::Next | Kind::End => Ok(item),
                _ => Err(self.unexpected("a new line")),
            });
            match item {
                Ok(item) => items.push(item),
                Err(error) => {
                    errors.push(error);
                    self.context = Context::default();
                    self.at = self.at.max(before);
                    self.skip_to_next_item();
                }
            }
            self.eat(Kind::Next);
        }
        (File { items }, errors)
    }

    /// After an error, go on with the next line that isn't indented.
    fn skip_to_next_item(&mut self) {
        while !self.is(Kind::End) {
            let next = self.piece();
            if self.at_new_line() && self.tokens[next.token].column == 0 {
                return;
            }
            self.at += 1;
        }
    }

    fn item(&mut self) -> Result<Item> {
        let start = self.here();
        if self.eat(Kind::Import) {
            let name = self.ident("the name of a file")?;
            return Ok(Item { span: self.since(start), exported: false, kind: ItemKind::Import(name) });
        }
        let exported = self.eat(Kind::Export);
        let kind = match (self.ahead(0), self.ahead(1)) {
            (Kind::TypeName, Kind::Is) => {
                return Err(Diagnostic::new(self.here(), "only a type starts with a capital")
                    .help("write `:` after the name of a type, or start the name with a small letter"));
            }
            (Kind::TypeName, _) => self.type_definition()?,
            (Kind::Name, Kind::Colon) => {
                let name = self.ident("a name")?;
                self.advance();
                if !(self.is(Kind::OpenRound) && self.at_signature()) {
                    return Err(Diagnostic::new(self.here(), "a trait needs the type of a function").help(
                        "write it as `price: (This) => number`; a value gets `=`, and its type is worked out",
                    ));
                }
                ItemKind::Trait { name, signature: self.signature()? }
            }
            (Kind::Name, _) => {
                let name = self.ident("a name")?;
                self.expect(Kind::Is, "`=` after the name")?;
                ItemKind::Value { name, value: self.expression()? }
            }
            _ => return Err(self.unexpected("a type, a value or an import")),
        };
        Ok(Item { span: self.since(start), exported, kind })
    }

    fn type_definition(&mut self) -> Result<ItemKind> {
        let name = self.advance();
        let name = self.ident_of(name);
        let open = self.angled(|p| {
            let piece = p.expect(Kind::TypeName, "a name that starts with a capital")?;
            Ok(p.ident_of(piece))
        })?;
        self.expect(Kind::Colon, "`:` after the name of the type")?;
        Ok(ItemKind::Type { name, open, definition: self.ty()? })
    }

    /// `<T, U>` after the name of a type, or nothing. The design may drop these open types.
    fn angled<T>(&mut self, mut read: impl FnMut(&mut Self) -> Result<T>) -> Result<Vec<T>> {
        if !self.is(Kind::Less) {
            return Ok(Vec::new());
        }
        let open = self.advance();
        self.tight(open);
        self.marks.tight_after[open.token] = true;
        let mut items = vec![read(self)?];
        while self.eat(Kind::Next) {
            items.push(read(self)?);
        }
        let close = self.expect(Kind::Greater, "`>`")?;
        self.tight(close);
        Ok(items)
    }

    // --- types

    fn ty(&mut self) -> Result<Type> {
        self.deeper(|p| {
            let start = p.here();
            let first = p.both()?;
            if !p.is(Kind::Bar) {
                return Ok(first);
            }
            let mut either = vec![first];
            while p.eat(Kind::Bar) {
                either.push(p.both()?);
            }
            Ok(Type { span: p.since(start), kind: TypeKind::Either(either) })
        })
    }

    fn both(&mut self) -> Result<Type> {
        let start = self.here();
        let first = self.simple_type()?;
        if !self.is(Kind::Ampersand) {
            return Ok(first);
        }
        let mut both = vec![Both::Type(first)];
        while self.eat(Kind::Ampersand) {
            both.push(if self.at_methods() {
                Both::Methods(self.bracketed(Kind::CloseRound, Self::method)?)
            } else {
                Both::Type(self.simple_type()?)
            });
        }
        Ok(Type { span: self.since(start), kind: TypeKind::Both(both) })
    }

    /// Whether `( )` holds methods, `name = ..`, and not fields, `name: ..`.
    fn at_methods(&self) -> bool {
        if !self.is(Kind::OpenRound) {
            return false;
        }
        let name = if self.ahead(1) == Kind::Private { 2 } else { 1 };
        self.ahead(name) == Kind::Name
            && (self.ahead(name + 1) == Kind::Is
                || self.ahead(name + 1) == Kind::Dot && self.ahead(name + 3) == Kind::Is)
    }

    /// Whether `( )` is what a function takes. In an arm, `=>` can also follow the type of a pattern,
    /// so parts with names are never a function.
    fn at_signature(&self) -> bool {
        let part = matches!((self.ahead(1), self.ahead(2)), (Kind::Private, _) | (Kind::Name, Kind::Colon));
        self.after_partner() == Kind::Arrow && !part
    }

    fn simple_type(&mut self) -> Result<Type> {
        let start = self.here();
        let kind = match self.ahead(0) {
            Kind::OpenSquare => {
                let mut items = self.bracketed(Kind::CloseSquare, Self::ty)?;
                match (items.pop(), items.is_empty()) {
                    (Some(item), true) => TypeKind::List(Box::new(item)),
                    _ => {
                        return Err(Diagnostic::new(
                            self.since(start),
                            "a list has one type for all of its items",
                        )
                        .help("write it as `[string]`"));
                    }
                }
            }
            Kind::OpenRound if self.at_signature() => TypeKind::Function(Box::new(self.signature()?)),
            Kind::OpenRound => TypeKind::Product(self.bracketed(Kind::CloseRound, Self::row)?),
            Kind::OpenCurly => {
                let variants = self.bracketed(Kind::CloseCurly, Self::variant)?;
                if variants.is_empty() {
                    return Err(Diagnostic::new(
                        self.since(start),
                        "a type with variants needs at least one",
                    )
                    .help("nothing is written `()`"));
                }
                TypeKind::Variants(variants)
            }
            Kind::Name if self.ahead(1) != Kind::Dot => match self.text(self.piece()) {
                "int" => self.plain_type(TypeKind::Int),
                "number" => self.plain_type(TypeKind::Number),
                "string" => self.plain_type(TypeKind::String),
                _ => {
                    return Err(self.unexpected("a type").help(
                        "the plain types are `int`, `number` and `string`; the others start with a capital",
                    ));
                }
            },
            Kind::Name | Kind::TypeName => {
                let name = self.path("a type")?;
                TypeKind::Named { name, open: self.angled(Self::ty)? }
            }
            _ => return Err(self.unexpected("a type")),
        };
        Ok(Type { span: self.since(start), kind })
    }

    fn plain_type(&mut self, kind: TypeKind) -> TypeKind {
        self.advance();
        kind
    }

    /// `Item` or `stock.Item`
    fn path(&mut self, wanted: &str) -> Result<Path> {
        let module = if self.is(Kind::Name) {
            let module = self.ident(wanted)?;
            self.expect(Kind::Dot, "`.`")?;
            Some(module)
        } else {
            None
        };
        let name = self.expect(Kind::TypeName, "a name that starts with a capital")?;
        Ok(Path { module, name: self.ident_of(name) })
    }

    fn row(&mut self) -> Result<Row> {
        if self.is(Kind::OpenSquare) {
            let key = self.simple_type()?;
            let TypeKind::List(key) = key.kind else { return Err(self.unexpected("a type")) };
            self.expect(Kind::Colon, "`:` and the type of the values")?;
            return Ok(Row::Open { key: *key, value: self.ty()? });
        }
        let private = self.eat(Kind::Private);
        if !self.is(Kind::Name) || self.ahead(1) != Kind::Colon {
            return Err(self.unexpected("a field, such as `count: int`"));
        }
        let name = self.ident("a field")?;
        self.advance();
        let ty = self.ty()?;
        let default = if self.eat(Kind::Is) { Some(self.expression()?) } else { None };
        Ok(Row::Field { private, name, ty, default })
    }

    fn variant(&mut self) -> Result<Variant> {
        let name = self.expect(Kind::TypeName, "a variant, which starts with a capital")?;
        let name = self.ident_of(name);
        let holds = if self.eat(Kind::Colon) { Some(self.ty()?) } else { None };
        Ok(Variant { name, holds })
    }

    fn method(&mut self) -> Result<Method> {
        let start = self.here();
        let private = self.eat(Kind::Private);
        let first = self.ident("a method, such as `total = (order) => ..`")?;
        let name = if self.eat(Kind::Dot) {
            Path { module: Some(first), name: self.ident("the name of a trait")? }
        } else {
            Path { module: None, name: first }
        };
        self.expect(Kind::Is, "`=` after the name of the method")?;
        let value = self.expression()?;
        Ok(Method { span: self.since(start), private, name, value })
    }

    fn signature(&mut self) -> Result<Signature> {
        let start = self.here();
        let takes = self.bracketed(Kind::CloseRound, Self::ty)?;
        self.expect(Kind::Arrow, "`=>`")?;
        let gives = self.ty()?;
        let fails = if self.eat(Kind::Question) { Some(self.ty()?) } else { None };
        let mut effects = Vec::new();
        if self.eat(Kind::Bang) {
            effects.push(self.ident("an effect, such as `file`")?);
            while self.eat(Kind::Ampersand) {
                effects.push(self.ident("an effect, such as `file`")?);
            }
        }
        Ok(Signature { span: self.since(start), takes, gives, fails, effects })
    }

    // --- expressions

    fn expr(&mut self, start: Span, kind: ExprKind) -> Expr {
        let id = NodeId(self.next_id);
        self.next_id += 1;
        Expr { id, span: self.since(start), kind }
    }

    fn expression(&mut self) -> Result<Expr> {
        self.deeper(|p| if p.is(Kind::If) { p.condition() } else { p.plain() })
    }

    /// Every expression but an `if`.
    fn plain(&mut self) -> Result<Expr> {
        let start = self.here();
        match self.ahead(0) {
            Kind::For => self.repeat(),
            _ if self.at_function() => {
                let function = self.function()?;
                Ok(self.expr(start, ExprKind::Function(function)))
            }
            _ => {
                let first = self.all()?;
                self.ending(start, first, false)
            }
        }
    }

    fn at_function(&self) -> bool {
        self.is(Kind::OpenCurly) || self.is(Kind::OpenRound) && self.after_partner() == Kind::Arrow
    }

    /// The rest of an operation, after its first attempt: more attempts with `or`, and then either
    /// `?` or `|>` with a function. In a head, a `then` belongs to the `if`.
    fn ending(&mut self, start: Span, first: Expr, in_head: bool) -> Result<Expr> {
        if self.is(Kind::Question) {
            return Ok(self.question(first));
        }
        let mut whole = first;
        while self.eat(Kind::Or) {
            let pattern = if in_head { None } else { self.reason_pattern()? };
            let passes_rest = pattern.is_some();
            let function = if let Some(pattern) = pattern {
                self.named_reason(pattern, Self::attempt_after_reason)?
            } else if self.is(Kind::OpenCurly) {
                self.reasons()?
            } else {
                let next = self.all()?;
                let passed_on = self.is(Kind::Question);
                // After an `or`, the `?` covers only the last attempt.
                let next = if passed_on { self.question(next) } else { next };
                whole = self.joined(whole, next, ExprKind::Or);
                if passed_on {
                    return Ok(whole);
                }
                continue;
            };
            whole = self.expr(start, ExprKind::OrReason { value: Box::new(whole), function, passes_rest });
            if self.is(Kind::Question) {
                return Err(Diagnostic::new(self.here(), "a `?` can't stand after these arms")
                    .help("put it in the arms that should pass a failure on"));
            }
        }
        self.pipes(start, whole)
    }

    /// The pattern for a reason, if one comes next with a `then` after it.
    fn reason_pattern(&mut self) -> Result<Option<Pattern>> {
        let begin = (self.at, self.last);
        if let Ok(pattern) = self.pattern() {
            if self.is(Kind::Then) {
                return Ok(Some(pattern));
            }
            if self.is(Kind::Arrow) {
                let message = "a reason has a `then` after it, and no `=>`";
                return Err(
                    Diagnostic::new(pattern.span, message).help("write `why then ..`, or arms in `{ }`")
                );
            }
        }
        (self.at, self.last) = begin;
        Ok(None)
    }

    /// `then ..`, after the pattern for a reason. It is the same as one arm.
    fn named_reason(
        &mut self,
        pattern: Pattern,
        read: impl FnOnce(&mut Self) -> Result<Outcome>,
    ) -> Result<Function> {
        let start = pattern.span;
        self.expect(Kind::Then, "`then`")?;
        let from = self.here();
        let step = match read(self)? {
            Outcome::Value(value) => Step::Expr(value),
            Outcome::Keyed { key, value } => Step::Keyed { key, value },
        };
        let body = Body { span: self.since(from), steps: vec![step] };
        let span = self.since(start);
        let arm = Arm { span, is_else: false, choices: vec![Choice::Failure(vec![pattern])], body };
        Ok(Function { span, arms: vec![arm] })
    }

    /// What stands after `or why then`. On the same line it ends before the next `or`.
    fn attempt_after_reason(&mut self) -> Result<Outcome> {
        let opener = self.last;
        let value = if self.is(Kind::Indent) {
            self.indented(Self::expression)?
        } else {
            let value = self.all()?;
            if self.is(Kind::Question) { self.question(value) } else { value }
        };
        self.marks.bodies.push(BodyMark { opener, end: self.last + 1 });
        Ok(Outcome::Value(value))
    }

    /// What stands after an `else` or after `why then`: one thing, on the same line or further in on
    /// the next. In a loop it can be `[key] = value`.
    fn alternative(&mut self, in_loop: bool) -> Result<Outcome> {
        let opener = self.last;
        let result = if self.is(Kind::Indent) {
            self.indented(|p| if in_loop { p.outcome() } else { p.expression().map(Outcome::Value) })?
        } else if in_loop && self.at_keyed() {
            self.outcome()?
        } else {
            Outcome::Value(self.plain()?)
        };
        self.marks.bodies.push(BodyMark { opener, end: self.last + 1 });
        Ok(result)
    }

    /// `{ arms }` that take the reason, after an `or` or an `else`.
    fn reasons(&mut self) -> Result<Function> {
        let mut function = self.function()?;
        for arm in &mut function.arms {
            if arm.choices.is_empty() {
                arm.choices.push(Choice::AnyFailure(arm.span));
                continue;
            }
            for choice in &mut arm.choices {
                let wrong = match choice {
                    Choice::Value(patterns) if patterns.len() == 1 => {
                        *choice = Choice::Failure(std::mem::take(patterns));
                        continue;
                    }
                    Choice::Value(_) => Diagnostic::new(arm.span, "there is only one reason to take")
                        .help("write one pattern without brackets"),
                    Choice::Failure(_) | Choice::AnyFailure(_) => {
                        Diagnostic::new(arm.span, "these arms take only the reason, so they need no `?`")
                            .help("write `Unknown => ..` for one reason, and `else => ..` for all others")
                    }
                };
                return Err(wrong);
            }
        }
        Ok(function)
    }

    /// `left and right`, or `left or right`.
    fn joined(&mut self, left: Expr, right: Expr, kind: fn(Box<Expr>, Box<Expr>) -> ExprKind) -> Expr {
        let span = left.span.to(right.span);
        let mut whole = self.expr(span, kind(Box::new(left), Box::new(right)));
        whole.span = span;
        whole
    }

    /// Reads the `?` after a value.
    fn question(&mut self, value: Expr) -> Expr {
        let mark = self.advance();
        self.tight(mark);
        self.expr(value.span, ExprKind::Question(Box::new(value)))
    }

    fn pipes(&mut self, start: Span, mut value: Expr) -> Result<Expr> {
        while self.eat(Kind::PipeInto) {
            if !self.at_function() {
                return Err(self.unexpected("arms in `{ }`, or a function such as `(x) => ..`"));
            }
            let function = self.function()?;
            value = self.expr(start, ExprKind::Pipe { value: Box::new(value), function });
        }
        Ok(value)
    }

    fn all(&mut self) -> Result<Expr> {
        let mut left = self.maybe()?;
        while self.eat(Kind::And) {
            let right = self.maybe()?;
            left = self.joined(left, right, ExprKind::And);
        }
        Ok(left)
    }

    fn maybe(&mut self) -> Result<Expr> {
        let start = self.here();
        if self.eat(Kind::Not) {
            let value = self.compare()?;
            return Ok(self.expr(start, ExprKind::Not(Box::new(value))));
        }
        self.compare()
    }

    fn comparison(&self) -> Option<Operator> {
        Some(match self.ahead(0) {
            Kind::Equal => Operator::Equal,
            Kind::NotEqual => Operator::NotEqual,
            Kind::Less => Operator::Less,
            Kind::Greater => Operator::Greater,
            Kind::LessOrEqual => Operator::LessOrEqual,
            Kind::GreaterOrEqual => Operator::GreaterOrEqual,
            _ => return None,
        })
    }

    fn compare(&mut self) -> Result<Expr> {
        let start = self.here();
        let left = self.range()?;
        let Some(operator) = self.comparison() else { return Ok(left) };
        self.advance();
        let right = self.range()?;
        if self.comparison().is_some() {
            return Err(
                Diagnostic::new(self.here(), "a comparison has two sides").help("write `a < b and b < c`")
            );
        }
        Ok(self.binary(start, operator, left, right))
    }

    fn binary(&mut self, start: Span, operator: Operator, left: Expr, right: Expr) -> Expr {
        self.expr(start, ExprKind::Binary { operator, left: Box::new(left), right: Box::new(right) })
    }

    fn range(&mut self) -> Result<Expr> {
        let start = self.here();
        let left = self.sum()?;
        if !self.eat(Kind::DotDot) {
            return Ok(left);
        }
        let right = self.sum()?;
        Ok(self.binary(start, Operator::Range, left, right))
    }

    fn sum(&mut self) -> Result<Expr> {
        let start = self.here();
        let mut left = self.product()?;
        loop {
            let operator = match self.ahead(0) {
                Kind::Plus => Operator::Add,
                Kind::Minus => Operator::Subtract,
                _ => return Ok(left),
            };
            self.advance();
            let right = self.product()?;
            left = self.binary(start, operator, left, right);
        }
    }

    fn product(&mut self) -> Result<Expr> {
        let start = self.here();
        let mut left = self.prefix()?;
        loop {
            let operator = match self.ahead(0) {
                Kind::Star => Operator::Multiply,
                Kind::Slash => Operator::Divide,
                Kind::Percent => Operator::Remainder,
                _ => return Ok(left),
            };
            self.advance();
            let right = self.prefix()?;
            left = self.binary(start, operator, left, right);
        }
    }

    fn prefix(&mut self) -> Result<Expr> {
        let start = self.here();
        if self.is(Kind::Minus) {
            let minus = self.advance();
            self.marks.tight_after[minus.token] = true;
            let value = self.call()?;
            return Ok(self.expr(start, ExprKind::Negate(Box::new(value))));
        }
        self.call()
    }

    fn call(&mut self) -> Result<Expr> {
        let start = self.here();
        let mut value = self.value()?;
        loop {
            let piece = self.piece();
            let kind = match piece.kind {
                Kind::Dot => {
                    self.advance();
                    if !self.is(Kind::Name) && !self.is(Kind::TypeName) {
                        return Err(self.unexpected("a name after the dot"));
                    }
                    let name = self.advance();
                    ExprKind::Access { value: Box::new(value), name: self.ident_of(name) }
                }
                Kind::OpenRound | Kind::Bang => {
                    let effect = self.eat(Kind::Bang);
                    self.tight(piece);
                    if !self.is(Kind::OpenRound) {
                        return Err(self.unexpected("`(` after `!`"));
                    }
                    self.tight(self.piece());
                    let arguments = self.bracketed(Kind::CloseRound, Self::part)?;
                    ExprKind::Call { function: Box::new(value), effect, arguments }
                }
                Kind::OpenSquare => {
                    self.tight(piece);
                    self.advance();
                    let key = self.afresh(|p| {
                        let key = p.expression()?;
                        p.expect(Kind::CloseSquare, "`]`")?;
                        Ok(key)
                    })?;
                    ExprKind::Lookup { map: Box::new(value), key: Box::new(key) }
                }
                _ => return Ok(value),
            };
            value = self.expr(start, kind);
        }
    }

    fn value(&mut self) -> Result<Expr> {
        let start = self.here();
        let piece = self.piece();
        let kind = match piece.kind {
            Kind::Number => {
                self.advance();
                ExprKind::Number(self.text(piece).to_string())
            }
            Kind::Text | Kind::RawText => {
                self.advance();
                ExprKind::Text(self.text_parts(piece)?)
            }
            Kind::Name if self.text(piece) == "_" => {
                return Err(Diagnostic::new(piece.span, "`_` has no value")
                    .help("it only stands in a pattern, and takes any value without naming it"));
            }
            Kind::Name => {
                self.advance();
                ExprKind::Name(self.text(piece).to_string())
            }
            Kind::TypeName => {
                self.advance();
                ExprKind::Constructor(self.text(piece).to_string())
            }
            Kind::OpenSquare => ExprKind::List(self.bracketed(Kind::CloseSquare, Self::part)?),
            Kind::OpenRound => return self.round(),
            Kind::If | Kind::For => {
                return Err(self.unexpected("a value").help("put it in `( )`, or give it a name first"));
            }
            _ => return Err(self.unexpected("a value")),
        };
        Ok(self.expr(start, kind))
    }

    /// `(a + b)`, or a record such as `(name = "nut", count = 3)`.
    fn round(&mut self) -> Result<Expr> {
        let start = self.here();
        let mut parts = self.bracketed(Kind::CloseRound, Self::part)?;
        let whole = self.since(start);
        let plain = parts.iter().find_map(|part| match part {
            Part::Value(value) => Some(value.span),
            _ => None,
        });
        match plain {
            Some(_) if parts.len() == 1 => match parts.pop() {
                Some(Part::Value(mut value)) => {
                    // With the brackets, so that an error about it shows all of it.
                    value.span = whole;
                    Ok(value)
                }
                _ => Err(Diagnostic::new(whole, "expected a value")),
            },
            Some(span) => Err(Diagnostic::new(span, "every part in `( )` needs a name or a key")
                .help("write `(x = 1, y = 2)`, or `[1, 2]` for a list")),
            None => Ok(self.expr(start, ExprKind::Record(parts))),
        }
    }

    fn part(&mut self) -> Result<Part> {
        if self.is(Kind::Ellipsis) {
            self.advance();
            return Ok(Part::Spread(self.expression()?));
        }
        if self.at_keyed() {
            let (key, value) = self.keyed()?;
            return Ok(Part::Keyed { key, value });
        }
        let mut names = 0;
        while self.ahead(2 * names) == Kind::Name {
            names += 1;
            match self.ahead(2 * names - 1) {
                Kind::Is => {
                    let mut path = vec![self.ident("a name")?];
                    while self.eat(Kind::Dot) {
                        path.push(self.ident("a name")?);
                    }
                    self.advance();
                    return Ok(Part::Named { path, value: self.expression()? });
                }
                Kind::Dot => {}
                _ => break,
            }
        }
        Ok(Part::Value(self.expression()?))
    }

    fn at_keyed(&self) -> bool {
        self.is(Kind::OpenSquare) && self.after_partner() == Kind::Is
    }

    /// `[key]`
    fn key(&mut self) -> Result<Expr> {
        self.advance();
        self.afresh(|p| {
            let key = p.expression()?;
            p.expect(Kind::CloseSquare, "`]`")?;
            Ok(key)
        })
    }

    /// `[key] = value`
    fn keyed(&mut self) -> Result<(Expr, Expr)> {
        let key = self.key()?;
        self.expect(Kind::Is, "`=` after the key")?;
        Ok((key, self.expression()?))
    }

    // --- if and for

    fn condition(&mut self) -> Result<Expr> {
        let start = self.here();
        if self.context.after_then {
            return Err(Diagnostic::new(start, "an `if` can't stand after a `then` on the same line")
                .help("start a new line further in, or put it in `( )`"));
        }
        let mut head = Head { start: self.piece().token, ands: Vec::new(), then: 0, otherwise: None, end: 0 };
        self.advance();
        let test = self.test(&mut head)?;
        self.then(&mut head)?;
        let then = self.branch(Self::expression)?;
        let otherwise = self.otherwise(&mut head, false)?;
        head.end = self.last + 1;
        self.marks.heads.push(head);
        Ok(self.expr(start, ExprKind::If { test, then: Box::new(then), otherwise: otherwise.map(Box::new) }))
    }

    /// The `else` of an `if` or a `for`, if there is one.
    fn otherwise(&mut self, head: &mut Head, in_loop: bool) -> Result<Option<Otherwise>> {
        if self.at_new_line() && self.ahead(1) == Kind::Else && !self.context.on_arm_line {
            self.advance();
        }
        if !self.is(Kind::Else) {
            return Ok(None);
        }
        let token = self.advance().token;
        if self.is(Kind::If) {
            return Err(Diagnostic::new(self.here(), "there is no `else if`")
                .help("an `if` has two outcomes; for more, use arms, `value |> { .. }`"));
        }
        if self.is(Kind::OpenCurly) {
            head.otherwise = Some(Else { token, opener: None });
            return Ok(Some(Otherwise::Takes(self.reasons()?)));
        }
        if let Some(pattern) = self.reason_pattern()? {
            head.otherwise = Some(Else { token, opener: Some(self.piece().token) });
            let function = self.named_reason(pattern, |p| p.alternative(in_loop))?;
            return Ok(Some(Otherwise::Takes(function)));
        }
        head.otherwise = Some(Else { token, opener: Some(token) });
        Ok(Some(Otherwise::Gives(self.alternative(in_loop)?)))
    }

    /// The tests of an `if`, up to its `then`.
    fn test(&mut self, head: &mut Head) -> Result<Vec<HeadStep>> {
        if matches!(self.ahead(0), Kind::If | Kind::For) || self.at_function() {
            return Ok(vec![HeadStep::Test(self.expression()?)]);
        }
        let start = self.here();
        let mut steps = Vec::new();
        loop {
            steps.push(self.test_step()?);
            if !self.is(Kind::And) {
                break;
            }
            head.ands.push(self.advance().token);
        }
        let only_tests = steps.iter().all(|step| matches!(step, HeadStep::Test(_)));
        if !only_tests || !matches!(self.ahead(0), Kind::Or | Kind::Question | Kind::PipeInto) {
            return Ok(steps);
        }
        // More follows, so these were not steps but the start of one expression.
        head.ands.clear();
        let mut tests = steps.into_iter().filter_map(|step| match step {
            HeadStep::Test(value) => Some(value),
            _ => None,
        });
        let Some(mut whole) = tests.next() else { return Err(self.unexpected("a test")) };
        for test in tests {
            whole = self.joined(whole, test, ExprKind::And);
        }
        Ok(vec![HeadStep::Test(self.ending(start, whole, true)?)])
    }

    /// A test, or `pattern = value`.
    fn test_step(&mut self) -> Result<HeadStep> {
        let begin = (self.at, self.last);
        let pattern = self.pattern();
        if self.is(Kind::Is)
            && let Ok(pattern) = pattern
        {
            self.advance();
            return Ok(HeadStep::Match { pattern, value: self.attempt()? });
        }
        (self.at, self.last) = begin;
        let value = self.maybe()?;
        match pattern {
            // It was meant as a pattern after all, so say what is wrong with it.
            Err(error) if self.is(Kind::Is) => Err(error),
            _ => Ok(HeadStep::Test(value)),
        }
    }

    /// What stands after the `=` of a step: a test or a value, with a `?` if it should be passed on.
    fn attempt(&mut self) -> Result<Expr> {
        let value = self.maybe()?;
        if self.is(Kind::Question) { Ok(self.question(value)) } else { Ok(value) }
    }

    fn then(&mut self, head: &mut Head) -> Result<()> {
        if self.at_new_line() && self.ahead(1) == Kind::Then {
            self.advance();
        }
        if self.is(Kind::Or) {
            return Err(self.unexpected("`and` or `then`").help("put `a or b` in `( )`"));
        }
        head.then = self.expect(Kind::Then, "`and` or `then`")?.token;
        Ok(())
    }

    /// What stands after `then`: one thing, on the same line or further in on the next.
    fn branch<T>(&mut self, read: impl FnOnce(&mut Self) -> Result<T>) -> Result<T> {
        let opener = self.last;
        let result = if self.is(Kind::Indent) {
            self.indented(read)?
        } else {
            let context = Context { after_then: true, ..self.context };
            self.within(context, read)?
        };
        self.marks.bodies.push(BodyMark { opener, end: self.last + 1 });
        Ok(result)
    }

    /// One expression on lines of its own.
    fn indented<T>(&mut self, read: impl FnOnce(&mut Self) -> Result<T>) -> Result<T> {
        self.advance();
        let result = self.afresh(read)?;
        if self.is(Kind::Next) {
            let next = self.tokens[self.piece().token].span;
            return Err(Diagnostic::new(next, "only one expression can stand after `then` or `else`")
                .help("for several steps, call a function or use arms"));
        }
        self.expect(Kind::Outdent, "the end of the line")?;
        Ok(result)
    }

    fn repeat(&mut self) -> Result<Expr> {
        let start = self.here();
        let mut head = Head { start: self.piece().token, ands: Vec::new(), then: 0, otherwise: None, end: 0 };
        self.advance();
        let mut steps = vec![self.loop_step(true)?];
        while self.is(Kind::And) {
            head.ands.push(self.advance().token);
            if self.is(Kind::For) {
                return Err(Diagnostic::new(self.here(), "one `for` is enough")
                    .help("write `and item in items` for another loop"));
            }
            steps.push(self.loop_step(false)?);
        }
        self.then(&mut head)?;
        let gives = self.branch(Self::outcome)?;
        // After a `then` on the same line, an `else` belongs to what that `then` is part of.
        let otherwise = if self.context.after_then { None } else { self.otherwise(&mut head, true)? };
        if let (Some(_), Some(token)) = (&otherwise, head.otherwise) {
            let is_loop = |step: &HeadStep| matches!(step, HeadStep::Loop { .. });
            let token = self.tokens[token.token].span;
            let tests = &steps[first_test(&steps)..];
            if tests.is_empty() {
                return Err(Diagnostic::new(token, "this loop has no test, so its `else` is never used")
                    .help("what doesn't fit the pattern before `in` is always left out"));
            }
            if let Some(late) = tests.iter().find(|step| is_loop(step)) {
                let message = "in a loop with an `else`, the tests come last";
                return Err(
                    Diagnostic::new(late.value().span, message).help("put every `in` before the first test")
                );
            }
        }
        head.end = self.last + 1;
        self.marks.heads.push(head);
        let (gives, otherwise) = (Box::new(gives), otherwise.map(Box::new));
        Ok(self.expr(start, ExprKind::For { steps, gives, otherwise }))
    }

    fn outcome(&mut self) -> Result<Outcome> {
        if self.at_keyed() {
            let (key, value) = self.keyed()?;
            return Ok(Outcome::Keyed { key, value });
        }
        Ok(Outcome::Value(self.expression()?))
    }

    fn loop_step(&mut self, first: bool) -> Result<HeadStep> {
        let begin = (self.at, self.last);

        if self.at_keyed() {
            self.advance();
            if let Ok(key) = self.pattern()
                && self.eat(Kind::CloseSquare)
                && self.eat(Kind::Is)
                && let Ok(pattern) = self.pattern()
                && self.is(Kind::In)
            {
                return self.source(Some(key), pattern);
            }
            (self.at, self.last) = begin;
        }

        let pattern = self.pattern();
        let failed = match pattern {
            Ok(pattern) if self.is(Kind::In) => return self.source(None, pattern),
            Ok(_) => None,
            Err(error) => Some(error),
        };
        if first {
            return Err(failed.unwrap_or_else(|| {
                self.unexpected("`in`").help("a loop starts with what it goes through, `for item in items`")
            }));
        }
        (self.at, self.last) = begin;
        let step = self.test_step()?;
        match failed {
            Some(error) if self.is(Kind::In) => Err(error),
            _ => Ok(step),
        }
    }

    /// `in` and what the loop goes through.
    fn source(&mut self, key: Option<Pattern>, pattern: Pattern) -> Result<HeadStep> {
        self.advance();
        let start = self.here();
        let mut source = self.range()?;
        if self.is(Kind::Question) {
            source = self.question(source);
        }
        let source = self.pipes(start, source)?;
        Ok(HeadStep::Loop { key, pattern, source })
    }

    // --- functions

    fn function(&mut self) -> Result<Function> {
        let start = self.here();
        if self.is(Kind::OpenCurly) {
            let arms = self.bracketed(Kind::CloseCurly, Self::arm)?;
            let span = self.since(start);
            if arms.is_empty() {
                return Err(Diagnostic::new(span, "a function needs at least one arm"));
            }
            return Ok(Function { span, arms });
        }
        let takes = self.bracketed(Kind::CloseRound, Self::pattern)?;
        self.expect(Kind::Arrow, "`=>`")?;
        let body = self.body()?;
        let span = self.since(start);
        let arm = Arm { span, is_else: false, choices: vec![Choice::Value(takes)], body };
        Ok(Function { span, arms: vec![arm] })
    }

    fn arm(&mut self) -> Result<Arm> {
        let start = self.here();
        let is_else = self.eat(Kind::Else);
        let mut choices = Vec::new();
        if !(is_else && self.is(Kind::Arrow)) {
            choices.push(self.choice()?);
            while self.eat(Kind::Bar) {
                choices.push(self.choice()?);
            }
        }
        self.expect(Kind::Arrow, "`=>` and what the arm gives")?;
        let context = Context { after_then: false, on_arm_line: true };
        let body = self.within(context, Self::body)?;
        Ok(Arm { span: self.since(start), is_else, choices, body })
    }

    fn choice(&mut self) -> Result<Choice> {
        if self.is(Kind::Question) {
            return Ok(Choice::AnyFailure(self.advance().span));
        }
        let start = self.here();
        let patterns = if self.is(Kind::OpenRound) {
            let patterns = self.bracketed(Kind::CloseRound, Self::pattern)?;
            if patterns.len() < 2 {
                return Err(Diagnostic::new(
                    self.since(start),
                    "brackets in an arm hold two patterns or more",
                )
                .help("write one pattern without brackets"));
            }
            patterns
        } else {
            vec![self.pattern()?]
        };
        if self.is(Kind::Question) {
            let mark = self.advance();
            self.tight(mark);
            return Ok(Choice::Failure(patterns));
        }
        Ok(Choice::Value(patterns))
    }

    /// What stands after `=>`.
    fn body(&mut self) -> Result<Body> {
        let opener = self.last;
        let in_lines = self.eat(Kind::Indent);
        let start = self.here();
        let steps = if in_lines {
            self.afresh(|p| {
                let mut steps = vec![p.step(true)?];
                while p.eat(Kind::Next) {
                    steps.push(p.step(true)?);
                }
                p.expect(Kind::Outdent, "the end of the line")?;
                Ok(steps)
            })?
        } else {
            vec![self.step(false)?]
        };
        self.marks.bodies.push(BodyMark { opener, end: self.last + 1 });
        Ok(Body { span: self.since(start), steps })
    }

    fn step(&mut self, on_own_line: bool) -> Result<Step> {
        let begin = (self.at, self.last);
        let keyed = self.at_keyed();
        let pattern = self.pattern();
        if self.is(Kind::Is)
            && let Ok(pattern) = &pattern
        {
            if !on_own_line && !keyed {
                let message = "a step with a name can't stand on the same line as `=>`";
                return Err(Diagnostic::new(pattern.span, message)
                    .help("start a new line further in, and end with what the function gives"));
            }
            self.advance();
            let value = self.expression()?;
            if keyed && !(on_own_line && self.is(Kind::Next)) {
                // On the last line it is a key and a value for a loop.
                let end = (self.at, self.last);
                (self.at, self.last) = begin;
                let key = self.key()?;
                (self.at, self.last) = end;
                return Ok(Step::Keyed { key, value });
            }
            return Ok(match &pattern.kind {
                PatternKind::Name { name, ty: None } => Step::Name { name: name.clone(), value },
                _ => Step::Match { value: self.fitting(pattern, value, true), pattern: pattern.clone() },
            });
        }
        (self.at, self.last) = begin;
        if keyed {
            let (key, value) = self.keyed()?;
            return Ok(Step::Keyed { key, value });
        }
        let value = self.expression()?;
        match pattern {
            // It was meant as a pattern after all, so say what is wrong with it.
            Err(error) if self.is(Kind::Is) => Err(error),
            _ => Ok(Step::Expr(value)),
        }
    }

    /// Makes every attempt in the value of a step fit the pattern, so that a value that doesn't goes on
    /// to the next `or`. In `Short(n)?` after an `or`, the value is a reason and no attempt.
    fn fitting(&mut self, pattern: &Pattern, value: Expr, is_first: bool) -> Expr {
        let Expr { id, span, kind } = value;
        let mut inside = |value: Box<Expr>, is_first| Box::new(self.fitting(pattern, *value, is_first));
        let kind = match kind {
            ExprKind::Or(first, second) => ExprKind::Or(inside(first, true), inside(second, false)),
            ExprKind::OrReason { value, mut function, passes_rest } => {
                for arm in &mut function.arms {
                    if let Some(Step::Expr(last)) =
                        arm.body.steps.pop_if(|step| matches!(step, Step::Expr(_)))
                    {
                        arm.body.steps.push(Step::Expr(*inside(Box::new(last), false)));
                    }
                }
                ExprKind::OrReason { value: inside(value, true), function, passes_rest }
            }
            ExprKind::Question(value) if is_first || !value.is_reason() => {
                ExprKind::Question(inside(value, true))
            }
            kind @ ExprKind::Question(_) => kind,
            kind => {
                let value = Box::new(Expr { id, span, kind });
                let mut whole = self.expr(span, ExprKind::Fits { pattern: Box::new(pattern.clone()), value });
                whole.span = span;
                return whole;
            }
        };
        Expr { id, span, kind }
    }

    // --- patterns

    fn pattern(&mut self) -> Result<Pattern> {
        self.deeper(Self::any_pattern)
    }

    fn any_pattern(&mut self) -> Result<Pattern> {
        let start = self.here();
        let piece = self.piece();
        let kind = match piece.kind {
            Kind::Number => {
                self.advance();
                PatternKind::Number(self.text(piece).to_string())
            }
            Kind::Minus => {
                self.advance();
                self.marks.tight_after[piece.token] = true;
                let number = self.expect(Kind::Number, "a number after `-`")?;
                PatternKind::Number(format!("-{}", self.text(number)))
            }
            Kind::Text | Kind::RawText => {
                self.advance();
                let mut text = String::new();
                for part in self.text_parts(piece)? {
                    match part {
                        TextPart::Plain(plain) => text.push_str(&plain),
                        TextPart::Hole { value, .. } => {
                            return Err(Diagnostic::new(
                                value.span,
                                "a text in a pattern can't hold a value",
                            )
                            .help("a real brace is written twice, `{{`"));
                        }
                    }
                }
                PatternKind::Text(text)
            }
            Kind::Name if self.ahead(1) != Kind::Dot => {
                let name = self.ident("a name")?;
                let ty = if self.eat(Kind::Colon) { Some(self.ty()?) } else { None };
                if name.name == "_" { PatternKind::Any { ty } } else { PatternKind::Name { name, ty } }
            }
            Kind::Name | Kind::TypeName => {
                let name = self.path("a variant")?;
                let mut holds = None;
                if self.is(Kind::OpenRound) {
                    self.tight(self.piece());
                    let mut patterns = self.bracketed(Kind::CloseRound, Self::pattern)?;
                    if patterns.len() != 1 {
                        return Err(Diagnostic::new(self.since(start), "a variant holds one value").help(
                            "give it one name, and use its fields, as in `Sent(parcel)` and `parcel.days`",
                        ));
                    }
                    holds = patterns.pop().map(Box::new);
                }
                PatternKind::Variant { name, holds }
            }
            Kind::OpenSquare => PatternKind::List(self.bracketed(Kind::CloseSquare, Self::list_pattern)?),
            _ => return Err(self.unexpected("a pattern")),
        };
        Ok(Pattern { span: self.since(start), kind })
    }

    fn list_pattern(&mut self) -> Result<ListPattern> {
        let start = self.here();
        if !self.eat(Kind::Ellipsis) {
            return Ok(ListPattern::One(self.pattern()?));
        }
        let name = if self.is(Kind::Name) { Some(self.ident("a name")?) } else { None };
        Ok(ListPattern::Rest(self.since(start), name))
    }

    // --- text

    fn text_parts(&mut self, piece: Piece) -> Result<Vec<TextPart>> {
        let written = self.text(piece);
        if piece.kind == Kind::RawText {
            let hashes = written[1..].bytes().take_while(|b| *b == b'#').count();
            let plain = &written[hashes + 2..written.len() - hashes - 1];
            return Ok(if plain.is_empty() { Vec::new() } else { vec![TextPart::Plain(plain.to_string())] });
        }
        let base = piece.span.start + 1;
        let inner = &written[1..written.len() - 1];
        let mut parts = Vec::new();
        let mut plain = String::new();
        let mut at = 0;
        while let Some(c) = inner[at..].chars().next() {
            let rest = &inner[at..];
            let here = |length: usize| Span::new(base + at, base + at + length);
            match c {
                '\\' => {
                    let sign = rest[1..].chars().next().unwrap_or('\\');
                    plain.push(match sign {
                        'n' => '\n',
                        't' => '\t',
                        '"' | '\\' => sign,
                        _ => {
                            return Err(Diagnostic::new(
                                here(1 + sign.len_utf8()),
                                format!("`\\{sign}` means nothing"),
                            )
                            .help(
                                r#"only `\n`, `\t`, `\"` and `\\` do; `r".."` takes every sign as it is"#,
                            ));
                        }
                    });
                    at += 1 + sign.len_utf8();
                }
                '{' | '}' if rest[1..].starts_with(c) => {
                    plain.push(c);
                    at += 2;
                }
                '}' => {
                    return Err(Diagnostic::new(here(1), "this `}` closes nothing")
                        .help("a real brace is written twice, `}}`"));
                }
                '{' => {
                    let Some(end) = rest.find('}') else {
                        return Err(Diagnostic::new(here(1), "this `{` is never closed")
                            .help("a real brace is written twice, `{{`"));
                    };
                    if !plain.is_empty() {
                        parts.push(TextPart::Plain(std::mem::take(&mut plain)));
                    }
                    parts.push(self.hole(Span::new(base + at + 1, base + at + end))?);
                    at += end + 1;
                }
                _ => {
                    plain.push(c);
                    at += c.len_utf8();
                }
            }
        }
        if !plain.is_empty() {
            parts.push(TextPart::Plain(plain));
        }
        Ok(parts)
    }

    /// Reads the value between the braces in a text.
    fn hole(&mut self, span: Span) -> Result<TextPart> {
        let inside = &self.source[span.start..span.end];
        let as_data = inside.ends_with(":?");
        let value = if as_data { Span::new(span.start, span.end - 2) } else { span };
        let lexed = lexer::lex_part(self.source, value)?;
        if lexed.tokens.is_empty() {
            return Err(Diagnostic::new(
                Span::new(span.start - 1, span.end + 1),
                "there is no value in these braces",
            )
            .help("a real brace is written twice, `{{`"));
        }
        for token in &lexed.tokens {
            if matches!(
                token.kind,
                Kind::Text | Kind::RawText | Kind::OpenCurly | Kind::Question | Kind::Bang
            ) {
                let mark = token.text(self.source);
                return Err(Diagnostic::new(
                    token.span,
                    format!("`{mark}` can't stand in the braces of a text"),
                )
                .help("give the value a name first, and put the name in the braces"));
            }
        }
        let end = lexed.tokens.len();
        // A hole is a line of its own, wherever in the file it stands.
        let tokens: Vec<Token> = lexed.tokens.iter().map(|token| Token { first: false, ..*token }).collect();
        let mut layout = layout::arrange(self.source, &tokens)?;
        if let Some(last) = layout.pieces.last_mut() {
            last.span = Span::new(value.end, value.end + 1);
        }
        let mut parser = Parser::new(self.source, &tokens, layout.pieces, &layout.partner);
        parser.next_id = self.next_id;
        parser.depth = self.depth;
        let expression = parser.expression()?;
        if parser.at < end {
            return Err(parser.unexpected("`}`"));
        }
        self.next_id = parser.next_id;
        Ok(TextPart::Hole { value: expression, as_data })
    }
}

impl Piece {
    fn span_is_empty(&self) -> bool {
        self.span.start == self.span.end
    }
}
