//! Which colors a program has in the terminal. They follow the VS Code extension for Rostfri.
//!
//! The colors are given as places in the source, so that whoever prints a program can put its own
//! text between the words.

use crate::diagnostic::Span;
use crate::layout::opens_body;
use crate::lexer::{self, Kind, Token};

#[derive(Clone, Copy, Debug, PartialEq, Eq)]
pub enum Color {
    Comment,
    /// Keywords, and the marks that steer a program: `?`, `!` and `|>`.
    Keyword,
    /// Types and variants.
    Type,
    /// A function where it gets its name and where it is called, and what a signature can do.
    Function,
    Text,
    Number,
}

impl Color {
    /// What a terminal needs before the colored piece. [`RESET`] comes after it.
    pub fn code(self) -> &'static str {
        match self {
            Color::Comment | Color::Number => "\x1b[32m",
            Color::Keyword => "\x1b[35m",
            Color::Type => "\x1b[36m",
            Color::Function => "\x1b[33m",
            Color::Text => "\x1b[31m",
        }
    }
}

pub const RESET: &str = "\x1b[39m";

/// Whether to write colors to `output`: only to a terminal, and never if `NO_COLOR` is set.
pub fn wanted(output: &impl std::io::IsTerminal) -> bool {
    output.is_terminal() && std::env::var_os("NO_COLOR").is_none_or(|value| value.is_empty())
}

/// The colored pieces of a whole file, in order and without overlaps. Names and marks without a color
/// are left out. A file that can't be cut into tokens has no colors.
pub fn colors(source: &str) -> Vec<(Span, Color)> {
    let Ok(lexed) = lexer::lex(source) else { return Vec::new() };
    let mut found = Vec::new();
    of_tokens(source, &lexed.tokens, &mut found);
    found.extend(lexed.comments.iter().map(|comment| (comment.span, Color::Comment)));
    found.sort_by_key(|(span, _)| span.start);
    found
}

/// One part of the source, such as a line, with its colors. `colors` are those of the whole file.
pub fn paint(source: &str, part: Span, colors: &[(Span, Color)]) -> String {
    let mut out = String::new();
    let mut at = part.start;
    let first = colors.partition_point(|(span, _)| span.end <= part.start);
    for (span, color) in colors[first..].iter().take_while(|(span, _)| span.start < part.end) {
        let (start, end) = (span.start.max(at), span.end.min(part.end));
        out.push_str(&source[at..start]);
        out.push_str(color.code());
        out.push_str(&source[start..end]);
        out.push_str(RESET);
        at = end;
    }
    out.push_str(&source[at..part.end]);
    out
}

/// A pair of brackets, or the file.
struct Frame {
    /// Its rows start as types, as in `[int]` in a type.
    holds_types: bool,
    /// What is being read now is a type.
    in_type: bool,
}

fn of_tokens(source: &str, tokens: &[Token], found: &mut Vec<(Span, Color)>) {
    let kind = |index: usize| tokens.get(index).map(|token| token.kind);
    let mut frames = vec![Frame { holds_types: false, in_type: false }];
    for (index, token) in tokens.iter().enumerate() {
        let previous = index.checked_sub(1).and_then(kind);
        let depth = frames.len();
        let Some(frame) = frames.last_mut() else { return };
        // At the top of a file a type goes on until a line that isn't indented.
        let new_row =
            token.first && if depth == 1 { token.column == 0 } else { previous != Some(Kind::Colon) };
        if new_row && !matches!(token.kind, Kind::Bar | Kind::Ampersand) {
            frame.in_type = frame.holds_types;
        }
        let in_type = frame.in_type;
        let color = match token.kind {
            Kind::Colon => {
                frame.in_type = true;
                None
            }
            Kind::Comma => {
                frame.in_type = frame.holds_types;
                None
            }
            Kind::Is => {
                frame.in_type = false;
                None
            }
            Kind::Arrow => {
                frame.in_type &= previous == Some(Kind::CloseRound);
                None
            }
            Kind::OpenRound | Kind::OpenSquare | Kind::OpenCurly => {
                let methods = previous == Some(Kind::Ampersand) && !starts_with_field(tokens, index + 1);
                let holds_types = in_type && !methods;
                frames.push(Frame { holds_types, in_type: holds_types });
                None
            }
            Kind::CloseRound | Kind::CloseSquare | Kind::CloseCurly => {
                if depth > 1 {
                    frames.pop();
                }
                None
            }
            Kind::Text => {
                of_text(source, token.span, found);
                None
            }
            Kind::RawText => Some(Color::Text),
            Kind::Number => Some(Color::Number),
            Kind::TypeName => Some(Color::Type),
            Kind::Name => {
                let base = matches!(token.text(source), "int" | "number" | "string");
                if in_type && base && kind(index + 1) != Some(Kind::Colon) {
                    Some(Color::Type)
                } else if is_function(tokens, index, in_type, depth == 1) {
                    Some(Color::Function)
                } else {
                    None
                }
            }
            Kind::In => {
                frame.in_type = false;
                Some(Color::Keyword)
            }
            Kind::Import
            | Kind::Export
            | Kind::Private
            | Kind::If
            | Kind::Then
            | Kind::Else
            | Kind::For
            | Kind::And
            | Kind::Or
            | Kind::Not
            | Kind::Question
            | Kind::Bang
            | Kind::PipeInto => Some(Color::Keyword),
            _ => None,
        };
        found.extend(color.map(|color| (token.span, color)));
    }
}

/// `(salary: number)` or `([string]: int)`, and not the methods of a type.
fn starts_with_field(tokens: &[Token], at: usize) -> bool {
    let kind = |index: usize| tokens.get(index).map(|token| token.kind);
    let at = if kind(at) == Some(Kind::Private) { at + 1 } else { at };
    kind(at) == Some(Kind::OpenSquare) || kind(at) == Some(Kind::Name) && kind(at + 1) == Some(Kind::Colon)
}

fn is_function(tokens: &[Token], index: usize, in_type: bool, at_top: bool) -> bool {
    let kind = |index: usize| tokens.get(index).map(|token| token.kind);
    match (kind(index + 1), kind(index + 2)) {
        // `f(x)` and `f!(x)`
        (Some(Kind::OpenRound), _) | (Some(Kind::Bang), Some(Kind::OpenRound)) => true,
        // `name =` with arms under it
        (Some(Kind::Is), Some(_)) if tokens[index + 2].first && opens_body(tokens, index + 2) => true,
        (Some(Kind::Is), Some(Kind::OpenRound)) => {
            let mut depth = 0;
            let close = (index + 2..tokens.len()).find(|at| {
                depth += i32::from(tokens[*at].kind.opens()) - i32::from(tokens[*at].kind.closes());
                depth == 0
            });
            close.is_some_and(|close| kind(close + 1) == Some(Kind::Arrow))
        }
        // `price: (This) => number`
        (Some(Kind::Colon), Some(Kind::OpenRound)) if at_top => true,
        // `file` and `net` in `! file & net`, but not `list` in `& list.Item`
        (next, _) => {
            let before = index.checked_sub(1).and_then(kind);
            in_type && matches!(before, Some(Kind::Bang | Kind::Ampersand)) && next != Some(Kind::Dot)
        }
    }
}

/// A text is colored as text, and the values in its braces as code.
fn of_text(source: &str, span: Span, found: &mut Vec<(Span, Color)>) {
    let mut start = span.start;
    let mut at = span.start;
    while at < span.end {
        let rest = &source[at..span.end];
        if let Some(escaped) = rest.strip_prefix('\\') {
            at += 1 + escaped.chars().next().map_or(0, char::len_utf8);
        } else if rest.starts_with("{{") {
            at += 2;
        } else if let Some(length) = rest.starts_with('{').then(|| rest.find('}')).flatten() {
            if start < at {
                found.push((Span::new(start, at), Color::Text));
            }
            let inside = rest[1..length].strip_suffix(":?").unwrap_or(&rest[1..length]);
            if let Ok(lexed) = lexer::lex_part(source, Span::new(at + 1, at + 1 + inside.len())) {
                of_tokens(source, &lexed.tokens, found);
            }
            at += length + 1;
            start = at;
        } else {
            at += rest.chars().next().map_or(1, char::len_utf8);
        }
    }
    if start < span.end {
        found.push((Span::new(start, span.end), Color::Text));
    }
}
