//! Turns line breaks and indentation into tokens.
//!
//! - A new line does what a comma does, if it starts where the one before it started: [`Kind::Next`].
//! - After `=>`, `then`, `else`, `|>` and `:`, a new line further in opens a body: [`Kind::Indent`]
//!   and [`Kind::Outdent`]. After `=` and `or` it does so if it is an arm.
//! - At the top of a file, a line further in that starts with `name =` opens a body as well: the methods
//!   of the type above it.
//! - Any other line further in goes on with the line above, and so does one that starts with a dot.

use crate::diagnostic::{Diagnostic, Span};
use crate::lexer::{Kind, Token};

/// A token as the parser sees it.
#[derive(Clone, Copy, Debug)]
pub struct Piece {
    pub kind: Kind,
    pub span: Span,
    /// The token from the lexer that it is, or that it stands before.
    pub token: usize,
}

#[derive(Clone, Debug)]
pub struct Layout {
    pub pieces: Vec<Piece>,
    /// For each token: it starts a new step, arm, field, item or line of the file, on a line of its own.
    pub starts_item: Vec<bool>,
    /// For each bracket: the one that belongs to it. Other tokens point to themselves.
    pub partner: Vec<usize>,
}

struct Frame {
    /// The bracket that opened it, or nothing for a body and the file itself.
    bracket: Option<usize>,
    /// Where its lines start. A bracket has none if its first item stands right after it.
    column: Option<usize>,
    /// Where the line that opened it starts.
    base: usize,
}

pub fn arrange(source: &str, tokens: &[Token]) -> Result<Layout, Diagnostic> {
    let mut arranger = Arranger {
        source,
        tokens,
        frames: vec![Frame { bracket: None, column: Some(0), base: 0 }],
        line_column: 0,
        in_type: false,
        layout: Layout {
            pieces: Vec::new(),
            starts_item: vec![false; tokens.len()],
            partner: (0..tokens.len()).collect(),
        },
    };
    for index in 0..tokens.len() {
        arranger.token(index)?;
    }
    arranger.end()?;
    Ok(arranger.layout)
}

struct Arranger<'a> {
    source: &'a str,
    tokens: &'a [Token],
    /// Never empty: the first frame is the file.
    frames: Vec<Frame>,
    line_column: usize,
    /// Whether this is in a type at the top of the file, which can have methods.
    in_type: bool,
    layout: Layout,
}

impl Arranger<'_> {
    fn top(&self) -> &Frame {
        self.frames.last().expect("the file frame is never closed")
    }

    fn is_body(&self) -> bool {
        self.frames.len() > 1 && self.top().bracket.is_none()
    }

    fn mark(&mut self, kind: Kind, token: usize) {
        // A body ends where its last token ends, not where the next line starts.
        let at = match (kind, self.layout.pieces.last()) {
            (Kind::Outdent | Kind::Next, Some(last)) => last.span.end,
            _ => self.tokens.get(token).map_or(self.source.len(), |t| t.span.start),
        };
        self.layout.pieces.push(Piece { kind, span: Span::new(at, at), token });
    }

    fn close_body(&mut self, token: usize) {
        self.frames.pop();
        self.mark(Kind::Outdent, token);
    }

    fn token(&mut self, index: usize) -> Result<(), Diagnostic> {
        let token = self.tokens[index];
        if token.first {
            self.line(index)?;
            self.line_column = token.column;
        }
        if token.kind.closes() {
            while self.is_body() {
                self.close_body(index);
            }
            self.close_bracket(index)?;
        }
        if token.kind == Kind::Comma {
            while self.is_body() && self.frames.iter().any(|f| f.bracket.is_some()) {
                self.close_body(index);
            }
            if self.top().bracket.is_none() {
                return Err(Diagnostic::new(token.span, "a comma can only stand inside brackets")
                    .help("start a new line instead"));
            }
        }
        let kind = if token.kind == Kind::Comma { Kind::Next } else { token.kind };
        self.layout.pieces.push(Piece { kind, span: token.span, token: index });
        if token.kind.opens() {
            self.frames.push(Frame { bracket: Some(index), column: None, base: self.line_column });
        }
        Ok(())
    }

    fn line(&mut self, index: usize) -> Result<(), Diagnostic> {
        let token = self.tokens[index];
        let column = token.column;
        if column == 0 && !token.kind.closes() {
            let exported = usize::from(token.kind == Kind::Export);
            self.in_type = self.tokens.get(index + exported).is_some_and(|t| t.kind == Kind::TypeName);
        }
        let Some(previous) = index.checked_sub(1).map(|i| self.tokens[i]) else {
            if column > 0 {
                return Err(Diagnostic::new(token.span, "the first line can't be indented"));
            }
            return Ok(());
        };
        if token.kind.closes() {
            return Ok(());
        }
        let methods =
            self.in_type && self.frames.len() == 1 && column > 0 && starts_method(self.tokens, index);
        if methods || opens_body(self.tokens, index) {
            let top = self.top();
            if column <= top.column.unwrap_or(top.base) {
                let opener = previous.text(self.source);
                return Err(Diagnostic::new(token.span, format!("something is missing after `{opener}`"))
                    .help("what belongs to it stands on the same line, or further in on the next"));
            }
            self.mark(Kind::Indent, index);
            self.frames.push(Frame { bracket: None, column: Some(column), base: column });
            return Ok(());
        }
        if previous.kind.opens() {
            let base = self.top().base;
            if column <= base {
                return Err(self.not_further_in(index - 1, token));
            }
            if let Some(top) = self.frames.last_mut() {
                top.column = Some(column);
            }
            return Ok(());
        }

        let mut closed = false;
        while self.is_body() && self.top().column.is_some_and(|c| column < c) {
            self.close_body(index);
            closed = true;
        }
        let top = self.top();
        let (bracket, start) = (top.bracket, top.column);
        if start == Some(column) && token.kind != Kind::Dot {
            self.layout.starts_item[index] = true;
            if previous.kind != Kind::Comma {
                self.mark(Kind::Next, index);
            }
            return Ok(());
        }
        if let Some(bracket) = bracket {
            if column <= top.base {
                return Err(self.not_further_in(bracket, token));
            }
            if start.is_some_and(|s| column < s) {
                return Err(astray(token));
            }
        }
        // A line that goes on after a body has to say so.
        let goes_on = matches!(token.kind, Kind::Then | Kind::Else | Kind::And | Kind::Dot);
        if closed && !goes_on {
            return Err(astray(token));
        }
        Ok(())
    }

    fn not_further_in(&self, bracket: usize, token: Token) -> Diagnostic {
        let bracket = self.tokens[bracket];
        let mark = bracket.text(self.source);
        let (line, _) = crate::diagnostic::position(self.source, token.span.start);
        Diagnostic::new(bracket.span, format!("this `{mark}` isn't closed before line {line}"))
            .help("close it, or move the lines that belong in it further in")
    }

    fn close_bracket(&mut self, index: usize) -> Result<(), Diagnostic> {
        let token = self.tokens[index];
        let mark = token.text(self.source);
        let Some(open) = self.top().bracket else {
            return Err(Diagnostic::new(token.span, format!("this `{mark}` closes nothing")));
        };
        let wanted = closer(self.tokens[open].kind);
        if wanted.0 != token.kind {
            let (line, _) = crate::diagnostic::position(self.source, self.tokens[open].span.start);
            let opened = self.tokens[open].text(self.source);
            return Err(Diagnostic::new(
                token.span,
                format!("`{mark}` can't close `{opened}` from line {line}"),
            )
            .help(format!("a `{}` is missing before it", wanted.1)));
        }
        self.frames.pop();
        self.layout.partner[open] = index;
        self.layout.partner[index] = open;
        Ok(())
    }

    fn end(&mut self) -> Result<(), Diagnostic> {
        while self.is_body() {
            self.close_body(self.tokens.len());
        }
        if let Some(open) = self.top().bracket {
            let mark = self.tokens[open].text(self.source);
            return Err(Diagnostic::new(self.tokens[open].span, format!("this `{mark}` is never closed")));
        }
        self.mark(Kind::End, self.tokens.len());
        Ok(())
    }
}

/// Whether the line that starts with this token is the first of a body.
pub(crate) fn opens_body(tokens: &[Token], index: usize) -> bool {
    let Some(previous) = index.checked_sub(1).map(|previous| tokens[previous].kind) else { return false };
    match previous {
        Kind::Arrow | Kind::Then | Kind::Else | Kind::PipeInto | Kind::Colon => true,
        Kind::Is | Kind::Or => starts_arm(tokens, index),
        _ => false,
    }
}

/// Whether the line that starts with this token is a method: `name =`, `private name =` or
/// `priced.price =`.
pub(crate) fn starts_method(tokens: &[Token], index: usize) -> bool {
    let kind = |ahead: usize| tokens.get(index + ahead).map(|token| token.kind);
    let name = usize::from(kind(0) == Some(Kind::Private));
    kind(name) == Some(Kind::Name)
        && (kind(name + 1) == Some(Kind::Is)
            || kind(name + 1) == Some(Kind::Dot)
                && kind(name + 2) == Some(Kind::Name)
                && kind(name + 3) == Some(Kind::Is))
}

/// Whether the line that starts with this token is an arm, `pattern => ..`.
fn starts_arm(tokens: &[Token], index: usize) -> bool {
    let mut depth = 0;
    for (at, token) in tokens.iter().enumerate().skip(index) {
        if depth == 0 && at > index && token.first {
            return false;
        }
        match token.kind {
            kind if kind.opens() => depth += 1,
            kind if kind.closes() && depth == 0 => return false,
            kind if kind.closes() => depth -= 1,
            Kind::Arrow if depth == 0 => return true,
            Kind::Or | Kind::PipeInto | Kind::If | Kind::For | Kind::Is if depth == 0 => return false,
            _ => {}
        }
    }
    false
}

fn astray(token: Token) -> Diagnostic {
    Diagnostic::new(token.span, "this line doesn't line up with any line above it")
        .help("start it where the step, arm or item before it starts")
}

fn closer(open: Kind) -> (Kind, &'static str) {
    match open {
        Kind::OpenRound => (Kind::CloseRound, ")"),
        Kind::OpenSquare => (Kind::CloseSquare, "]"),
        _ => (Kind::CloseCurly, "}"),
    }
}
