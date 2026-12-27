//! Builds the syntax tree. Each function reads one rule of the grammar in the design document.

use crate::ast::*;
use crate::diagnostic::{Diagnostic, Span};
use crate::layout::{self, Piece};
use crate::lexer::{self, Kind, Lexed, Token};

type Result<T> = std::result::Result<T, Diagnostic>;

/// How deep expressions and types may stand inside each other. More could run out of stack, which is
/// 2 MB in a thread.
const MAX_DEPTH: usize = 64;

const METHODS_PLACE: &str = "a method has a line of its own: `Cell.sign = ..`";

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
    /// The first token of each step and each line of the file, but not the first ones.
    pub steps: Vec<usize>,
}

/// An `if` or a `for`.
#[derive(Clone, Debug)]
pub(crate) struct Head {
    pub start: usize,
    pub ands: Vec<usize>,
    /// Only a `for` can be without it.
    pub then: Option<usize>,
    /// What it gives ends with lines of its own, such as arms, so an `else` can't follow on the line.
    pub ends_in_lines: bool,
    pub otherwise: Option<usize>,
    /// The first token after it.
    pub end: usize,
}

/// What stands after a `=>`, `->`, `<-`, `then` or `else`, or on the lines under a `|>`, `=` or `or`.
#[derive(Clone, Copy, Debug)]
pub(crate) struct BodyMark {
    pub opener: usize,
    /// The first token after it.
    pub end: usize,
    pub kind: BodyKind,
}

#[derive(Clone, Copy, Debug, PartialEq, Eq)]
pub(crate) enum BodyKind {
    /// Steps, or one expression.
    Steps,
    Arms,
    /// What a type holds, or what it can be.
    Type,
    /// What a value holds: its parts, on lines further in or not.
    Held,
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

const TAKE_APART: &str = "to take a value or a failure apart, write arms under `value |>`";
const NO_BRACES: &str =
    "braces only stand in a text; arms, and the choices of a type, have a line each, four spaces further in";
const FIELDS: &str =
    "fields and keys stand on lines of their own, further in, or in `( )`, as in `Item -> (count -> 5)`";

/// Which `if` or arm an `else` belongs to depends on where it stands.
#[derive(Clone, Copy, Default)]
struct Context {
    /// After a `then` on the same line, where another `if` can't stand.
    after_then: bool,
    /// On the same line as the `=>` of an arm, where an `else` on a new line starts the next arm.
    on_arm_line: bool,
    /// In the head of an `if` or a `for`, where nothing can have lines of its own.
    in_head: bool,
    /// In the type of a pattern, which ends at a `=>`.
    in_pattern: bool,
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

    /// Whether a body on lines of its own ends right before this.
    fn after_lines(&self) -> bool {
        self.at > 0 && self.pieces[self.at - 1].kind == Kind::Outdent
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
            Kind::Else => error.help("an `else` answers the `then` of an `if`, or starts the last arm"),
            Kind::Then => error.help(
                "a `then` belongs to an `if` or a `for`; to take the reason of a failure, write `or why => ..`",
            ),
            Kind::Holds => error.help(FIELDS),
            Kind::OneOf => error.help("`<-` stands after the name of a type, and `a < -1` compares"),
            Kind::Arrow => error.help("arms stand under a `|>`, a `=` or an `or`, one on each line"),
            Kind::OpenCurly => error.help(NO_BRACES),
            Kind::Bar => error.help("a `|` stands between types, or between the patterns of an arm"),
            _ if self.after_lines() => error.help("to go on after these lines, give the value a name first"),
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
            if self.eat(Kind::Next) {
                self.marks.steps.push(self.piece().token);
            }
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
        let exported = self.is(Kind::Export);
        if self.at_method(usize::from(exported)) {
            if exported {
                return Err(self
                    .unexpected("a method")
                    .help("a method can be used wherever its type can, so leave out `export`"));
            }
            let kind = ItemKind::Method(self.method()?);
            return Ok(Item { span: self.since(start), exported, kind });
        }
        self.eat(Kind::Export);
        let kind = match (self.ahead(0), self.ahead(1)) {
            (Kind::TypeName, Kind::Is) => {
                return Err(Diagnostic::new(self.here(), "only a type starts with a capital").help(
                    "write `->` or `<-` after the name of a type, or start the name with a small letter",
                ));
            }
            (Kind::TypeName, _) => self.type_definition()?,
            (Kind::Name, Kind::Colon) => {
                let name = self.ident("a name")?;
                self.advance();
                let ty = self.ty()?;
                let TypeKind::Function(signature) = ty.kind else {
                    return Err(Diagnostic::new(ty.span, "a trait needs the type of a function").help(
                        "write it as `price: This => Number`; a value gets `=`, and its type is worked out",
                    ));
                };
                ItemKind::Trait { name, signature: *signature }
            }
            (Kind::Name, _) => {
                let name = self.ident("a name")?;
                self.expect(Kind::Is, "`=` after the name")?;
                ItemKind::Value { name, value: self.expression()? }
            }
            (Kind::Ampersand, _) => {
                return Err(self.unexpected("a type, a value or an import").help(METHODS_PLACE));
            }
            (Kind::OpenSquare, _) => {
                return Err(self
                    .unexpected("a type, a value or an import")
                    .help("a method for every list is written as `[].name = ..`"));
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
        let definition = self.declared(&name)?;
        if self.at_old_method() {
            return Err(self.unexpected("a new line").help(METHODS_PLACE));
        }
        Ok(ItemKind::Type { name, open, definition })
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

    /// What a name stands for in a type: `->` and what it holds, or `<-` and its choices.
    fn declared(&mut self, name: &Ident) -> Result<Type> {
        let name = &name.name;
        match self.ahead(0) {
            Kind::Holds => {
                let opener = self.advance().token;
                let ty = if self.is(Kind::Indent) { self.deeper(|p| p.fields(name)) } else { self.ty() }?;
                self.body_mark(opener, BodyKind::Type);
                Ok(ty)
            }
            Kind::OneOf => {
                let opener = self.advance().token;
                if !self.is(Kind::Indent) {
                    return Err(self
                        .unexpected("choices, each on a line of its own")
                        .help(format!("write `{name} -> ..` for what it holds")));
                }
                let ty = self.deeper(|p| p.choices(name))?;
                self.body_mark(opener, BodyKind::Type);
                Ok(ty)
            }
            Kind::Colon => Err(Diagnostic::new(self.here(), "`:` only says what type something has")
                .help(format!("write `{name} ->` before what it holds, or `{name} <-` before its choices"))),
            _ => Err(self.unexpected(&format!("`->` or `<-` after `{name}`"))),
        }
    }

    fn body_mark(&mut self, opener: usize, kind: BodyKind) {
        self.marks.bodies.push(BodyMark { opener, end: self.last + 1, kind });
    }

    /// Lines further in, each read in the same way.
    fn lines<T>(&mut self, mut line: impl FnMut(&mut Self) -> Result<T>) -> Result<Vec<T>> {
        self.advance();
        self.afresh(|p| {
            let mut lines = vec![line(p)?];
            while p.eat(Kind::Next) {
                lines.push(line(p)?);
            }
            p.expect(Kind::Outdent, "a new line")?;
            Ok(lines)
        })
    }

    /// The fields and keys of a type, each on a line of its own.
    fn fields(&mut self, whole: &str) -> Result<Type> {
        let start = self.pieces[self.at + 1].span;
        let rows = self.lines(|p| {
            if p.is(Kind::TypeName) {
                let message = format!("after `{whole} ->` stand fields and keys, and this is neither");
                return Err(Diagnostic::new(p.here(), message).help(format!(
                    "write `{whole} <-` if it is one of these lines; a field starts with a small letter"
                )));
            }
            p.row()
        })?;
        Ok(Type { span: self.since(start), kind: TypeKind::Product(rows) })
    }

    /// `Unpaid`, `Status -> Int` and so on, each on a line of its own.
    fn choices(&mut self, whole: &str) -> Result<Type> {
        let start = self.pieces[self.at + 1].span;
        let variants = self.lines(|p| p.variant(whole))?;
        Ok(Type { span: self.since(start), kind: TypeKind::Variants(variants) })
    }

    fn ty(&mut self) -> Result<Type> {
        self.deeper(|p| {
            let start = p.here();
            if p.at_signature() {
                let signature = p.signature()?;
                return Ok(Type { span: p.since(start), kind: TypeKind::Function(Box::new(signature)) });
            }
            let whole = p.map_type()?;
            // In `n: Number => ..`, the arrow belongs to the arm.
            if p.is(Kind::Arrow) && !p.context.in_pattern {
                let signature = p.gives(start, vec![whole])?;
                return Ok(Type { span: p.since(start), kind: TypeKind::Function(Box::new(signature)) });
            }
            Ok(whole)
        })
    }

    /// `[String] -> Int`, where the value can be a map too, or types with `|` between them.
    fn map_type(&mut self) -> Result<Type> {
        let start = self.here();
        if self.at_key() {
            let row = self.deeper(|p| p.open_row(Self::map_type))?;
            return Ok(Type { span: self.since(start), kind: TypeKind::Product(vec![row]) });
        }
        if self.is(Kind::Name) && matches!(self.ahead(1), Kind::Holds | Kind::OneOf) {
            return Err(self.unexpected("a type").help(FIELDS));
        }
        let first = self.both()?;
        if self.is(Kind::Holds) {
            let key = &self.source[first.span.start..first.span.end];
            return Err(Diagnostic::new(first.span, "a type that is the key of a map stands in `[ ]`")
                .help(format!("write `[{key}] -> ..`")));
        }
        if !self.is(Kind::Bar) {
            return Ok(first);
        }
        let mut either = vec![first];
        while self.eat(Kind::Bar) {
            either.push(self.both()?);
        }
        Ok(Type { span: self.since(start), kind: TypeKind::Either(either) })
    }

    /// Whether a key in `[ ]` starts here, and `->` stands after it.
    fn at_key(&self) -> bool {
        self.is(Kind::OpenSquare) && self.after_partner() == Kind::Holds
    }

    /// `[String] -> Int`
    fn open_row(&mut self, value: impl FnOnce(&mut Self) -> Result<Type>) -> Result<Row> {
        let mut keys = self.bracketed(Kind::CloseSquare, Self::ty)?;
        let (Some(key), true) = (keys.pop(), keys.is_empty()) else {
            return Err(Diagnostic::new(
                self.tokens[self.last].span,
                "a map has one type for all of its keys",
            )
            .help("a list as a key has two pairs, `[[Int]] -> ..`"));
        };
        self.expect(Kind::Holds, "`->`")?;
        Ok(Row::Open { key, value: value(self)? })
    }

    fn both(&mut self) -> Result<Type> {
        let start = self.here();
        let first = self.simple_type()?;
        if !self.is(Kind::Ampersand) {
            return Ok(first);
        }
        let mut both = vec![first];
        while self.eat(Kind::Ampersand) {
            if self.is(Kind::OpenRound) && matches!((self.ahead(1), self.ahead(2)), (Kind::Name, Kind::Is)) {
                return Err(self.unexpected("a type").help(METHODS_PLACE));
            }
            both.push(self.simple_type()?);
        }
        Ok(Type { span: self.since(start), kind: TypeKind::Both(both) })
    }

    /// Whether this is `name = ..` or `private name = ..` in a type, where methods used to stand.
    fn at_old_method(&self) -> bool {
        let name = usize::from(self.is(Kind::Private));
        self.ahead(name) == Kind::Name && self.ahead(name + 1) == Kind::Is
    }

    /// Whether `Stock.sell`, `stock.Item.show`, `String.show` or `[].show` starts here, after some other
    /// pieces.
    fn at_method(&self, after: usize) -> bool {
        let at = after + usize::from(self.ahead(after) == Kind::Private);
        matches!(self.ahead(at), Kind::Name | Kind::TypeName) && self.ahead(at + 1) == Kind::Dot
            || (self.ahead(at), self.ahead(at + 1), self.ahead(at + 2))
                == (Kind::OpenSquare, Kind::CloseSquare, Kind::Dot)
    }

    /// The type that a method belongs to, and the dot after it.
    fn owner(&mut self) -> Result<Owner> {
        let owner = match (self.ahead(0), self.ahead(2)) {
            (Kind::OpenSquare, _) => {
                self.advance();
                self.advance();
                Owner::List
            }
            (Kind::Name, Kind::Name) => {
                return Err(self
                    .unexpected("a type")
                    .help("a method belongs to a type with a name, `String`, `Number` or `[]`"));
            }
            (Kind::TypeName, _) if self.text(self.piece()) == "Int" => {
                return Err(Diagnostic::new(self.here(), "an `Int` has the methods of `Number`")
                    .help("write `Number` here"));
            }
            (Kind::TypeName, _) if matches!(self.text(self.piece()), "String" | "Number") => {
                let name = self.advance();
                if self.text(name) == "String" { Owner::Text } else { Owner::Number }
            }
            _ => Owner::Type(self.path("a type")?),
        };
        self.expect(Kind::Dot, "`.` and the name of a method")?;
        Ok(owner)
    }

    /// Whether `( )` is what a function takes. One type alone has no brackets, but the type of a function
    /// does: `(Int => Int) => Int`.
    fn at_signature(&self) -> bool {
        self.is(Kind::OpenRound)
            && !self.context.in_pattern
            && !self.at_rows()
            && self.after_partner() == Kind::Arrow
    }

    /// Whether the `( )` here holds fields or keys, and not the types that a function takes.
    fn at_rows(&self) -> bool {
        let (mut rows, mut keys, mut parts) = (false, 0, 0);
        let close = self.piece_of[self.partner[self.piece().token]];
        let mut at = self.at + 1;
        while at < close {
            let kind = |place: usize| self.pieces[place].kind;
            parts += 1;
            match kind(at) {
                Kind::Private => rows = true,
                Kind::Name => rows |= matches!(kind(at + 1), Kind::Holds | Kind::OneOf | Kind::Colon),
                Kind::OpenSquare => {
                    let end = self.piece_of[self.partner[self.pieces[at].token]];
                    keys += usize::from(kind(end + 1) == Kind::Holds);
                }
                _ => {}
            }
            while at < close && kind(at) != Kind::Next {
                let piece = self.pieces[at];
                at = if piece.kind.opens() { self.piece_of[self.partner[piece.token]] } else { at } + 1;
            }
            at += 1;
        }
        // `([String] -> Int, [Int] -> Int) => ..` takes two maps.
        rows || keys > 0 && keys == parts && (parts == 1 || self.after_partner() != Kind::Arrow)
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
                        .help("write it as `[String]`"));
                    }
                }
            }
            // `(Int => Int)`, next to a `|`
            Kind::OpenRound if !self.at_rows() && self.ahead(1) != Kind::CloseRound => {
                self.advance();
                let wrong = self.unexpected("a field, such as `count -> Int`");
                let inside = self.within(Context::default(), Self::ty)?;
                let TypeKind::Function(_) = inside.kind else { return Err(wrong) };
                self.expect(Kind::CloseRound, "`)`")?;
                inside.kind
            }
            Kind::OpenRound => TypeKind::Product(self.bracketed(Kind::CloseRound, Self::row)?),
            Kind::Name if self.ahead(1) != Kind::Dot => {
                let name = self.text(self.piece());
                let error = self.unexpected("a type");
                return Err(match name {
                    "int" => error.help("write `Int`"),
                    "number" => error.help("write `Number`"),
                    "string" => error.help("write `String`"),
                    _ => error.help("a type starts with a capital"),
                });
            }
            Kind::TypeName if matches!(self.text(self.piece()), "Int" | "Number" | "String") => {
                let name = self.advance();
                match self.text(name) {
                    "Int" => TypeKind::Int,
                    "Number" => TypeKind::Number,
                    _ => TypeKind::String,
                }
            }
            Kind::Name | Kind::TypeName => {
                let name = self.path("a type")?;
                TypeKind::Named { name, open: self.angled(Self::ty)? }
            }
            _ => return Err(self.unexpected("a type")),
        };
        Ok(Type { span: self.since(start), kind })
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

    /// `count -> Int`, or `[String] -> Int`
    fn row(&mut self) -> Result<Row> {
        if self.at_key() {
            return self.open_row(Self::ty);
        }
        if self.at_old_method() {
            return Err(self.unexpected("a field, such as `count -> Int`").help(METHODS_PLACE));
        }
        let private = self.eat(Kind::Private);
        let name = self.ident("a field, such as `count -> Int`, or a key, such as `[String] -> Int`")?;
        let ty = self.declared(&name)?;
        let default = if self.eat(Kind::Is) { Some(self.expression()?) } else { None };
        Ok(Row::Field { private, name, ty, default })
    }

    /// One of the choices of a type. Each is a new name.
    fn variant(&mut self, whole: &str) -> Result<Variant> {
        let at = usize::from(self.is(Kind::Private));
        if self.at_key()
            || self.ahead(at) == Kind::Name && matches!(self.ahead(at + 1), Kind::Holds | Kind::OneOf)
        {
            let message = format!("after `{whole} <-` stand choices, and this is a field or a key");
            return Err(Diagnostic::new(self.here(), message).help(format!(
                "write `{whole} ->` if it has all of these lines; a choice starts with a capital"
            )));
        }
        let is_plain = matches!(self.text(self.piece()), "Int" | "Number" | "String");
        if is_plain
            || matches!(self.ahead(0), Kind::OpenSquare | Kind::OpenRound)
            || self.ahead(1) == Kind::Dot
        {
            return Err(Diagnostic::new(self.here(), "a choice is a new name, and this is a type")
                .help("give it a name, as in `Text -> String`, or join types on one line, `Int | String`"));
        }
        if self.at_old_method() {
            return Err(self.unexpected("a choice").help(METHODS_PLACE));
        }
        let name = self.expect(Kind::TypeName, "a choice, which starts with a capital")?;
        let name = self.ident_of(name);
        let holds = match self.ahead(0) {
            Kind::Holds | Kind::OneOf | Kind::Colon => Some(self.declared(&name)?),
            _ => None,
        };
        Ok(Variant { name, holds })
    }

    fn method(&mut self) -> Result<Method> {
        let start = self.here();
        let private = self.eat(Kind::Private);
        let at = self.here();
        let owner = self.owner()?;
        let owner_span = at.to(Span::new(at.start, self.tokens[self.last].span.start));
        let first = self.ident("the name of a method")?;
        let name = if self.eat(Kind::Dot) {
            Path { module: Some(first), name: self.ident("the name of a trait")? }
        } else {
            Path { module: None, name: first }
        };
        self.expect(Kind::Is, "`=` after the name of the method")?;
        let value = self.expression()?;
        Ok(Method { span: self.since(start), private, owner, owner_span, name, value })
    }

    fn signature(&mut self) -> Result<Signature> {
        let start = self.here();
        let takes = self.bracketed(Kind::CloseRound, Self::ty)?;
        if let [only] = &takes[..]
            && !matches!(&only.kind, TypeKind::Function(_))
            && !matches!(&only.kind, TypeKind::Product(rows) if rows.is_empty())
        {
            return Err(Diagnostic::new(self.since(start), "one parameter needs no brackets")
                .help("write it as `This => Number`"));
        }
        self.gives(start, takes)
    }

    /// What stands after the types that a function takes.
    fn gives(&mut self, start: Span, takes: Vec<Type>) -> Result<Signature> {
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
        self.deeper(|p| match p.ahead(0) {
            Kind::If => p.condition(),
            _ if p.at_long() => p.made(true),
            _ => p.plain(),
        })
    }

    /// Whether this is `Shelf -> for ..` or `Cash -> if ..`. Those take the rest of the line.
    fn at_long(&self) -> bool {
        let mut at = 0;
        while let Some(length) = self.at_made(at) {
            at += length;
        }
        at > 0 && matches!(self.ahead(at), Kind::For | Kind::If)
    }

    /// The number of pieces in `Cash ->` or `stock.Item ->`, if one of those stands there.
    fn at_made(&self, at: usize) -> Option<usize> {
        let path = if self.ahead(at) == Kind::Name && self.ahead(at + 1) == Kind::Dot { 2 } else { 0 };
        let found = self.ahead(at + path) == Kind::TypeName && self.ahead(at + path + 1) == Kind::Holds;
        found.then_some(path + 2)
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
            _ => self.all(),
        }
    }

    fn at_function(&mut self) -> bool {
        match self.ahead(0) {
            Kind::Indent => true,
            Kind::OpenRound => self.after_partner() == Kind::Arrow,
            _ => self.after_pattern() == Some(Kind::Arrow),
        }
    }

    /// Steps with `and` between them.
    fn all(&mut self) -> Result<Expr> {
        let mut left = self.attempt()?;
        while !self.after_lines() && self.eat(Kind::And) {
            let right = self.attempt()?;
            left = self.joined(left, right, ExprKind::And);
        }
        Ok(left)
    }

    /// One step: a value with what stands in for it after `or`, and then either `?` or `|>`.
    fn attempt(&mut self) -> Result<Expr> {
        let start = self.here();
        let mut whole = self.maybe()?;
        if self.is(Kind::Question) {
            return Ok(self.question(whole));
        }
        while self.eat(Kind::Or) {
            if let Some(function) = self.reasons()? {
                return Ok(self.expr(start, ExprKind::OrReason { value: Box::new(whole), function }));
            }
            let next = self.maybe()?;
            // After an `or`, the `?` covers only the last attempt.
            if self.is(Kind::Question) {
                let next = self.question(next);
                return Ok(self.joined(whole, next, ExprKind::Or));
            }
            whole = self.joined(whole, next, ExprKind::Or);
        }
        while self.eat(Kind::PipeInto) {
            let in_lines = self.is(Kind::Indent);
            if !self.at_function() {
                return Err(self
                    .unexpected("arms on the next lines, or a function such as `x => ..`")
                    .help("each arm has a line of its own, four spaces further in"));
            }
            let function = self.function()?;
            whole = self.expr(start, ExprKind::Pipe { value: Box::new(whole), function });
            if in_lines {
                break;
            }
        }
        Ok(whole)
    }

    /// The arms after an `or`, which take the reason: on lines of their own, or one on the same line.
    fn reasons(&mut self) -> Result<Option<Function>> {
        let mut function = if self.is(Kind::Indent) {
            self.function()?
        } else if self.at_arm() {
            self.not_in_head()?;
            let arm = self.arm()?;
            Function { span: arm.span, arms: vec![arm] }
        } else {
            return Ok(None);
        };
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
        Ok(Some(function))
    }

    /// Whether an arm comes next, as in `or why => ..`. A function gives no reason for a failure.
    fn at_arm(&mut self) -> bool {
        if self.is(Kind::Else) {
            return true;
        }
        matches!(self.after_pattern(), Some(Kind::Arrow | Kind::Bar))
    }

    /// What follows the pattern that starts here, if there is one.
    fn after_pattern(&mut self) -> Option<Kind> {
        let begin = (self.at, self.last, self.depth);
        // Otherwise it couldn't be told apart from no pattern at the deepest place.
        self.depth = 0;
        let after = self.pattern().is_ok().then(|| self.ahead(0));
        (self.at, self.last, self.depth) = begin;
        after
    }

    /// Arms and functions on several lines would hide the `then`.
    fn not_in_head(&self) -> Result<()> {
        if !self.context.in_head {
            return Ok(());
        }
        Err(Diagnostic::new(
            self.tokens[self.last].span,
            "arms can't stand between an `if` or a `for` and its `then`",
        )
        .help("give the value a name on a line before, or in a `for` after the `then`"))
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
        let left = self.side()?;
        let Some(operator) = self.comparison() else { return Ok(left) };
        self.advance();
        let right = self.side()?;
        if self.comparison().is_some() {
            return Err(
                Diagnostic::new(self.here(), "a comparison has two sides").help(
                    "write `a < b and b < c`; an `or` right after a call or a lookup belongs to that, so put the call in `( )`",
                )
            );
        }
        Ok(self.binary(start, operator, left, right))
    }

    fn binary(&mut self, start: Span, operator: Operator, left: Expr, right: Expr) -> Expr {
        self.expr(start, ExprKind::Binary { operator, left: Box::new(left), right: Box::new(right) })
    }

    /// One side of a comparison.
    fn side(&mut self) -> Result<Expr> {
        if self.at_made(0).is_some() { self.made(false) } else { self.range() }
    }

    /// `Cash -> 5`, or a type or a choice with fields and keys. It takes a whole calculation, and when it
    /// is `long`, also an `if` or a `for`.
    fn made(&mut self, long: bool) -> Result<Expr> {
        let start = self.here();
        let function = self.constructor()?;
        let opener = self.expect(Kind::Holds, "`->`")?.token;
        let arguments = if self.is(Kind::Indent) {
            self.held_in_lines()?
        } else {
            let value = self.deeper(|p| match p.ahead(0) {
                _ if p.at_made(0).is_some() => p.made(long),
                Kind::For | Kind::If if long => p.expression(),
                _ => p.sum(),
            })?;
            vec![Part::Value(value)]
        };
        self.body_mark(opener, BodyKind::Held);
        let arguments = arguments.into_iter().flat_map(|part| match part {
            Part::Value(Expr { kind: ExprKind::Record(parts), .. }) => parts,
            Part::Value(value) if matches!(value.kind, ExprKind::For { .. }) => vec![Part::Rows(value)],
            part => vec![part],
        });
        let arguments = arguments.collect();
        Ok(self.expr(start, ExprKind::Call { function: Box::new(function), effect: false, arguments }))
    }

    /// `Cash` or `stock.Item`
    fn constructor(&mut self) -> Result<Expr> {
        let start = self.here();
        let Path { module, name } = self.path("a type")?;
        let Some(module) = module else { return Ok(self.expr(start, ExprKind::Constructor(name.name))) };
        let value = Expr { span: module.span, ..self.expr(start, ExprKind::Name(module.name)) };
        Ok(self.expr(start, ExprKind::Access { value: Box::new(value), name }))
    }

    /// What stands on the lines under a `->`: fields and keys, or one value.
    fn held_in_lines(&mut self) -> Result<Vec<Part>> {
        if self.at_part(1) {
            return self.lines(Self::part);
        }
        let mut values = self.lines(Self::expression)?;
        if let [_, second, ..] = &values[..] {
            return Err(Diagnostic::new(second.span, "a `->` has one value, or fields and keys")
                .help("a field is written `name -> ..`, and a key `[name] -> ..`"));
        }
        Ok(values.drain(..).map(Part::Value).collect())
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
            let value = self.call_or()?;
            return Ok(self.expr(start, ExprKind::Negate(Box::new(value))));
        }
        self.call_or()
    }

    /// A call or a lookup takes the `or` right after it. After anything else, an `or` belongs to the
    /// whole comparison before it.
    fn call_or(&mut self) -> Result<Expr> {
        let start = self.here();
        let (mut whole, can_fail) = self.call()?;
        while can_fail && self.eat(Kind::Or) {
            if let Some(function) = self.reasons()? {
                return Ok(self.expr(start, ExprKind::OrReason { value: Box::new(whole), function }));
            }
            let next = if self.at_made(0).is_some() {
                self.made(false)?
            } else if self.is(Kind::Minus) {
                let from = self.here();
                let minus = self.advance();
                self.marks.tight_after[minus.token] = true;
                let (value, _) = self.call()?;
                self.expr(from, ExprKind::Negate(Box::new(value)))
            } else if self.is(Kind::Not) {
                return Err(self.unexpected("a value").help("put it in `( )`, as in `or (not ..)`"));
            } else {
                self.call()?.0
            };
            // After an `or`, the `?` covers only the last attempt.
            let passed_on = self.is(Kind::Question);
            let next = if passed_on { self.question(next) } else { next };
            whole = self.joined(whole, next, ExprKind::Or);
            if passed_on {
                if self.goes_on() {
                    return Err(self.unexpected("the end of the expression"));
                }
                break;
            }
        }
        Ok(whole)
    }

    /// Whether something comes next that would go on with a calculation or an attempt.
    fn goes_on(&self) -> bool {
        self.comparison().is_some()
            || matches!(
                self.ahead(0),
                Kind::Plus
                    | Kind::Minus
                    | Kind::Star
                    | Kind::Slash
                    | Kind::Percent
                    | Kind::DotDot
                    | Kind::Or
                    | Kind::Question
                    | Kind::PipeInto
            )
    }

    /// A value with the calls, lookups and names after it, and whether it ends in a call or a lookup.
    fn call(&mut self) -> Result<(Expr, bool)> {
        let start = self.here();
        let mut value = self.value()?;
        let mut can_fail = false;
        loop {
            let piece = self.piece();
            let made = match &value.kind {
                ExprKind::Constructor(name) => Some(name),
                ExprKind::Access { name, .. } if name.name.starts_with(char::is_uppercase) => {
                    Some(&name.name)
                }
                _ => None,
            };
            if let Some(name) = made {
                let error = Diagnostic::new(piece.span, format!("`{name}` is no function"));
                match piece.kind {
                    Kind::OpenRound => {
                        return Err(error.help(format!("write `{name} -> ..` to make a value")));
                    }
                    Kind::Holds => {
                        return Err(Diagnostic::new(value.span, format!("`{name} -> ..` can't stand here"))
                            .help("put all of it in `( )`"));
                    }
                    _ => {}
                }
            }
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
                    let arguments = self.bracketed(Kind::CloseRound, Self::argument)?;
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
                _ => return Ok((value, can_fail)),
            };
            can_fail = !matches!(kind, ExprKind::Access { .. });
            value = self.expr(start, kind);
        }
    }

    fn argument(&mut self) -> Result<Part> {
        if self.at_part(0) && !matches!(self.ahead(0), Kind::For | Kind::Ellipsis) {
            return Err(Diagnostic::new(self.here(), "a function takes its values in order, without names")
                .help("a map stands in `( )` of its own, as in `total((\"tea\" -> 5))`"));
        }
        if self.is(Kind::Ellipsis) {
            return Err(self.unexpected("a value"));
        }
        Ok(Part::Value(self.expression()?))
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
            Kind::OpenSquare => ExprKind::List(self.bracketed(Kind::CloseSquare, Self::list_item)?),
            Kind::OpenRound => return self.round(),
            Kind::If | Kind::For => {
                return Err(self.unexpected("a value").help("put it in `( )`, or give it a name first"));
            }
            _ => return Err(self.unexpected("a value")),
        };
        Ok(self.expr(start, kind))
    }

    /// `(a + b)`, or a record such as `(name -> "nut", count -> 3)`.
    fn round(&mut self) -> Result<Expr> {
        let start = self.here();
        let mut parts = self.bracketed(Kind::CloseRound, Self::part)?;
        let whole = self.since(start);
        if let [Part::Value(_) | Part::Rows(_)] = &parts[..]
            && let Some(Part::Value(mut value) | Part::Rows(mut value)) = parts.pop()
        {
            // With the brackets, so that an error about it shows all of it.
            value.span = whole;
            return Ok(value);
        }
        for part in &parts {
            if let Part::Value(value) = part {
                return Err(Diagnostic::new(value.span, "every part in `( )` needs a name or a key")
                    .help("write `(x -> 1, y -> 2)`, or `[1, 2]` for a list"));
            }
        }
        Ok(self.expr(start, ExprKind::Record(parts)))
    }

    fn list_item(&mut self) -> Result<Part> {
        if self.at_part(0) && !matches!(self.ahead(0), Kind::For | Kind::Ellipsis) {
            return Err(Diagnostic::new(self.here(), "an item in `[ ]` has no name or key of its own")
                .help("use `( )` for fields and keys"));
        }
        self.part()
    }

    /// Whether a field, a key, `...` or a loop starts here, after some other pieces.
    fn at_part(&self, at: usize) -> bool {
        match self.ahead(at) {
            Kind::Ellipsis | Kind::For => true,
            Kind::Text | Kind::RawText | Kind::Number => self.ahead(at + 1) == Kind::Holds,
            Kind::Minus => self.ahead(at + 1) == Kind::Number && self.ahead(at + 2) == Kind::Holds,
            Kind::OpenSquare => {
                let close = self.piece_of[self.partner[self.pieces[self.at + at].token]];
                self.pieces.get(close + 1).is_some_and(|piece| piece.kind == Kind::Holds)
            }
            Kind::Name => {
                let mut at = at;
                while self.ahead(at + 1) == Kind::Dot && self.ahead(at + 2) == Kind::Name {
                    at += 2;
                }
                self.ahead(at + 1) == Kind::Holds
            }
            _ => false,
        }
    }

    fn part(&mut self) -> Result<Part> {
        match self.ahead(0) {
            Kind::Ellipsis => {
                self.advance();
                Ok(Part::Spread(self.expression()?))
            }
            Kind::For => Ok(Part::Rows(self.expression()?)),
            Kind::Name if self.at_part(0) && self.text(self.piece()) != "_" => {
                let mut path = vec![self.ident("a name")?];
                while self.eat(Kind::Dot) {
                    path.push(self.ident("a name")?);
                }
                Ok(Part::Named { path, value: self.held()? })
            }
            _ if self.at_part(0) => {
                let (key, value) = self.keyed()?;
                Ok(Part::Keyed { key, value })
            }
            _ => {
                let value = self.expression()?;
                if self.is(Kind::Is) {
                    return Err(self.unexpected("`->`").help("a field is written `count -> 3`"));
                }
                Ok(Part::Value(value))
            }
        }
    }

    /// `->`, and the value of a field or a key.
    fn held(&mut self) -> Result<Expr> {
        let opener = self.expect(Kind::Holds, "`->`")?.token;
        let mut kind = BodyKind::Held;
        let value = if self.is(Kind::Indent) {
            let start = self.pieces[self.at + 1].span;
            let mut parts = self.held_in_lines()?;
            if let [Part::Value(_)] = &parts[..] {
                kind = BodyKind::Steps;
            }
            match &parts[..] {
                [Part::Value(_) | Part::Rows(_)] => match parts.pop() {
                    Some(Part::Value(value) | Part::Rows(value)) => value,
                    _ => return Err(Diagnostic::new(start, "expected a value")),
                },
                _ => self.expr(start, ExprKind::Record(parts)),
            }
        } else {
            self.expression()?
        };
        self.body_mark(opener, kind);
        Ok(value)
    }

    /// `"tea" -> 3`, or `[name] -> 3` for a key that comes from a value.
    fn keyed(&mut self) -> Result<(Expr, Expr)> {
        if self.is(Kind::Name) {
            let name = self.text(self.piece());
            let (message, help) = if name == "_" {
                (
                    "the key is always written out here",
                    "give it a name in the loop, and write that, `[name] -> ..`".to_string(),
                )
            } else {
                ("a key that comes from a value stands in `[ ]`", format!("write `[{name}] -> ..`"))
            };
            return Err(Diagnostic::new(self.here(), message).help(help));
        }
        let key = if self.is(Kind::OpenSquare) {
            self.advance();
            self.afresh(|p| {
                let key = p.expression()?;
                if p.is(Kind::Next) {
                    return Err(p.unexpected("`]`").help("a list as a key has two pairs, `[[a, b]] -> ..`"));
                }
                p.expect(Kind::CloseSquare, "`]`")?;
                Ok(key)
            })?
        } else {
            self.prefix()?
        };
        Ok((key, self.held()?))
    }

    // --- if and for

    /// The `if` or `for`, its steps with `and` between them, and its `then`.
    fn head<T>(&mut self, mut step: impl FnMut(&mut Self, bool) -> Result<T>) -> Result<(Head, Vec<T>)> {
        let start = self.advance().token;
        let mut ands = Vec::new();
        let context = Context { in_head: true, ..self.context };
        let steps = self.within(context, |p| {
            let mut steps = vec![step(p, true)?];
            while p.is(Kind::And) {
                ands.push(p.advance().token);
                steps.push(step(p, false)?);
            }
            Ok(steps)
        })?;
        if self.at_new_line() && self.ahead(1) == Kind::Then {
            self.advance();
        }
        // A `for` without `then` gives the rows that pass.
        let then = if self.kind_at(start) == Kind::For && !self.goes_on() && !self.at_misplaced() {
            self.is(Kind::Then).then(|| self.advance().token)
        } else {
            Some(self.expect(Kind::Then, "`and` or `then`")?.token)
        };
        Ok((Head { start, ands, then, ends_in_lines: false, otherwise: None, end: 0 }, steps))
    }

    fn kind_at(&self, token: usize) -> Kind {
        self.tokens[token].kind
    }

    /// Whether something comes next that can't follow a `for` without `then`.
    fn at_misplaced(&self) -> bool {
        matches!(self.ahead(0), Kind::Holds | Kind::Arrow | Kind::Is | Kind::In | Kind::OneOf | Kind::Indent)
            || self.at_new_line() && self.ahead(1) == Kind::And
    }

    fn condition(&mut self) -> Result<Expr> {
        let start = self.here();
        if self.context.after_then {
            return Err(Diagnostic::new(start, "an `if` can't stand after a `then` on the same line")
                .help("start a new line further in, or put it in `( )`"));
        }
        let (mut head, tests) = self.head(Self::test)?;
        let then = self.branch(Self::expression)?;
        head.ends_in_lines = self.after_lines();
        if self.at_new_line() && self.ahead(1) == Kind::Else && !self.context.on_arm_line {
            self.advance();
        }
        let mut otherwise = None;
        if self.is(Kind::Else) {
            head.otherwise = Some(self.advance().token);
            otherwise = Some(Box::new(self.otherwise()?));
        }
        head.end = self.last + 1;
        self.marks.heads.push(head);
        Ok(self.expr(start, ExprKind::If { tests, then: Box::new(then), otherwise }))
    }

    /// What stands after the `else` of an `if`, on the same line or further in on the next.
    fn otherwise(&mut self) -> Result<Expr> {
        if self.is(Kind::If) {
            return Err(Diagnostic::new(self.here(), "there is no `else if`")
                .help("an `if` has two outcomes; for more, use arms under `value |>`"));
        }
        let opener = self.last;
        let in_lines = self.is(Kind::Indent);
        let in_brackets = self.ahead(usize::from(in_lines)) == Kind::OpenRound;
        let value = if in_lines { self.indented(Self::expression)? } else { self.plain()? };
        self.marks.bodies.push(BodyMark { opener, end: self.last + 1, kind: BodyKind::Steps });
        // `else why => ..` looks like it takes the reason, so a function here needs brackets.
        let looks_like_arm = matches!(value.kind, ExprKind::Function(_)) && !in_brackets;
        if looks_like_arm || matches!(self.ahead(0), Kind::Then | Kind::Arrow) {
            return Err(Diagnostic::new(value.span, "the `else` of an `if` takes no reason").help(TAKE_APART));
        }
        Ok(value)
    }

    /// One test of an `if`.
    fn test(&mut self, _first: bool) -> Result<Expr> {
        let begin = (self.at, self.last);
        let names = self.pattern().is_ok() && self.is(Kind::Is);
        let span = self.since(self.pieces[begin.0].span);
        (self.at, self.last) = begin;
        if names {
            let message = "an `if` only asks something, so it gives nothing a name";
            return Err(Diagnostic::new(span, message).help(TAKE_APART));
        }
        self.attempt()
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
        self.marks.bodies.push(BodyMark { opener, end: self.last + 1, kind: BodyKind::Steps });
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
        let (mut head, steps) = self.head(Self::loop_step)?;
        let gives = if head.then.is_some() {
            let gives = self.branch(Self::outcome)?;
            let on_next = self.at_new_line() && self.ahead(1) == Kind::Else && !self.context.on_arm_line;
            // After a `then` on the same line, an `else` belongs to what that `then` is part of.
            if !self.context.after_then && (on_next || self.is(Kind::Else)) {
                let token = self.pieces[self.at + usize::from(on_next)].span;
                return Err(Diagnostic::new(token, "a `for` has no `else`").help(
                    "what a test leaves out gives nothing; to give something else, put an `if` after the `then`",
                ));
            }
            gives
        } else {
            if steps.iter().filter(|step| matches!(step, HeadStep::Loop { .. })).count() > 1 {
                return Err(self
                    .unexpected("`then`")
                    .help("two loops together give a key of their own, `then [[a, b]] -> ..`"));
            }
            Outcome::Same(self.since(start))
        };
        head.end = self.last + 1;
        self.marks.heads.push(head);
        Ok(self.expr(start, ExprKind::For { steps, gives: Box::new(gives) }))
    }

    /// `[key] -> value`, or something to do.
    fn outcome(&mut self) -> Result<Outcome> {
        if self.at_row() {
            let (key, value) = self.keyed()?;
            return Ok(Outcome::Keyed { key, value });
        }
        Ok(Outcome::Value(self.expression()?))
    }

    /// Whether a key and a value start here, as after the `then` of a loop.
    fn at_row(&self) -> bool {
        self.at_part(0) && !matches!(self.ahead(0), Kind::For | Kind::Ellipsis)
    }

    /// `[key] -> item in items`, `pattern = value` or a test. The first is always a loop.
    fn loop_step(&mut self, first: bool) -> Result<HeadStep> {
        if !first && self.is(Kind::For) {
            return Err(Diagnostic::new(self.here(), "one `for` is enough")
                .help("write `and [key] -> item in items` for another loop"));
        }
        if self.at_row() {
            let key = self.loop_key()?;
            self.expect(Kind::Holds, "`->`")?;
            let pattern = self.pattern()?;
            self.expect(Kind::In, "`in` and what the loop goes through")?;
            return Ok(HeadStep::Loop { key, pattern, source: self.attempt()? });
        }

        let begin = (self.at, self.last);
        let pattern = self.pattern();
        if let Ok(pattern) = &pattern
            && self.is(Kind::In)
        {
            let shown = &self.source[pattern.span.start..pattern.span.end];
            return Err(Diagnostic::new(pattern.span, "a loop names a key and a value").help(format!(
                "write `[key] -> {shown} in ..`, or `_ -> {shown} in ..` if the key isn't needed"
            )));
        }
        // It was meant as a pattern, so say what is wrong with it.
        let meant = matches!(self.ahead(0), Kind::In | Kind::Is);
        let pattern = match pattern {
            Err(error) if first || meant => return Err(error),
            pattern => pattern,
        };
        if first {
            return Err(self
                .unexpected("`in`")
                .help("a loop starts with what it goes through, `for [key] -> item in items`"));
        }
        if let Ok(pattern) = pattern
            && self.eat(Kind::Is)
        {
            return Ok(HeadStep::Match { pattern, value: self.attempt()? });
        }
        (self.at, self.last) = begin;
        Ok(HeadStep::Test(self.attempt()?))
    }

    /// `[name]`, `_` or a written key.
    fn loop_key(&mut self) -> Result<Pattern> {
        if self.is(Kind::Name) && self.text(self.piece()) != "_" {
            let name = self.text(self.piece());
            return Err(Diagnostic::new(self.here(), "the key of a loop stands in `[ ]`")
                .help(format!("write `[{name}] -> .. in ..`")));
        }
        if !self.is(Kind::OpenSquare) {
            return self.pattern();
        }
        self.advance();
        self.afresh(|p| {
            let key = p.pattern()?;
            if p.is(Kind::Next) {
                return Err(p.unexpected("`]`").help("a list as a key has two pairs, `[[a, b]] -> ..`"));
            }
            p.expect(Kind::CloseSquare, "`]`")?;
            Ok(key)
        })
    }

    // --- functions

    fn function(&mut self) -> Result<Function> {
        let start = self.here();
        if self.is(Kind::Indent) {
            self.not_in_head()?;
            let opener = self.last;
            self.advance();
            let start = self.here();
            let arms = self.afresh(|p| {
                let mut arms = vec![p.arm()?];
                while p.eat(Kind::Next) {
                    arms.push(p.arm()?);
                }
                p.expect(Kind::Outdent, "a new line")?;
                Ok(arms)
            })?;
            self.marks.bodies.push(BodyMark { opener, end: self.last + 1, kind: BodyKind::Arms });
            return Ok(Function { span: self.since(start), arms });
        }
        let takes = if self.is(Kind::OpenRound) {
            let takes = self.bracketed(Kind::CloseRound, Self::pattern)?;
            if takes.len() == 1 {
                let message = "one parameter needs no brackets";
                return Err(Diagnostic::new(self.since(start), message).help("write it as `x => ..`"));
            }
            takes
        } else {
            vec![self.pattern()?]
        };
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
        let context = Context { on_arm_line: true, ..Context::default() };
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
        if self.is(Kind::Indent) {
            self.not_in_head()?;
        }
        let in_lines = self.eat(Kind::Indent);
        let start = self.here();
        let steps = if in_lines {
            self.afresh(|p| {
                let mut steps = vec![p.step(true)?];
                while p.eat(Kind::Next) {
                    p.marks.steps.push(p.piece().token);
                    steps.push(p.step(true)?);
                }
                p.expect(Kind::Outdent, "the end of the line")?;
                Ok(steps)
            })?
        } else {
            vec![self.step(false)?]
        };
        self.marks.bodies.push(BodyMark { opener, end: self.last + 1, kind: BodyKind::Steps });
        Ok(Body { span: self.since(start), steps })
    }

    fn step(&mut self, on_own_line: bool) -> Result<Step> {
        if self.at_row() {
            let (key, value) = self.keyed()?;
            return Ok(Step::Keyed { key, value });
        }
        let begin = (self.at, self.last);
        let pattern = self.pattern();
        if self.is(Kind::Is)
            && let Ok(pattern) = &pattern
        {
            if !on_own_line {
                let message = "a step with a name can't stand on the same line as `=>`";
                return Err(Diagnostic::new(pattern.span, message)
                    .help("start a new line further in, and end with what the function gives"));
            }
            self.advance();
            let value = self.expression()?;
            return Ok(match &pattern.kind {
                PatternKind::Name { name, ty: None } => Step::Name { name: name.clone(), value },
                _ => Step::Match { value: self.fitting(pattern, value, true), pattern: pattern.clone() },
            });
        }
        (self.at, self.last) = begin;
        let value = self.expression()?;
        match pattern {
            // It was meant as a pattern after all, so say what is wrong with it.
            Err(error) if self.is(Kind::Is) => Err(error),
            _ => Ok(Step::Expr(value)),
        }
    }

    /// Makes every attempt in the value of a step fit the pattern, so that a value that doesn't goes on
    /// to the next `or`. In `Short -> n?` after an `or`, the value is a reason and no attempt.
    fn fitting(&mut self, pattern: &Pattern, value: Expr, is_first: bool) -> Expr {
        let Expr { id, span, kind } = value;
        let mut inside = |value: Box<Expr>, is_first| Box::new(self.fitting(pattern, *value, is_first));
        let kind = match kind {
            ExprKind::Or(first, second) => ExprKind::Or(inside(first, true), inside(second, false)),
            ExprKind::OrReason { value, mut function } => {
                for arm in &mut function.arms {
                    if let Some(Step::Expr(last)) =
                        arm.body.steps.pop_if(|step| matches!(step, Step::Expr(_)))
                    {
                        arm.body.steps.push(Step::Expr(*inside(Box::new(last), false)));
                    }
                }
                ExprKind::OrReason { value: inside(value, true), function }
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
                let ty = if self.eat(Kind::Colon) {
                    let context = Context { in_pattern: true, ..self.context };
                    Some(self.within(context, Self::ty)?)
                } else {
                    None
                };
                if name.name == "_" { PatternKind::Any { ty } } else { PatternKind::Name { name, ty } }
            }
            Kind::Name | Kind::TypeName => {
                let name = self.path("a choice")?;
                if self.is(Kind::OpenRound) {
                    let name = &name.name.name;
                    return Err(self
                        .unexpected("`->`")
                        .help(format!("write `{name} -> ..`, with one name for all that it holds")));
                }
                let holds = if self.eat(Kind::Holds) { Some(Box::new(self.pattern()?)) } else { None };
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
