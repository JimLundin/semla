//! Cuts source text into tokens and comments.

use crate::diagnostic::{Diagnostic, Span};

#[derive(Clone, Copy, Debug, PartialEq, Eq)]
pub enum Kind {
    /// Starts with a small letter, or is `_`.
    Name,
    /// Starts with a capital: a type or a variant.
    TypeName,
    Number,
    /// `".."`
    Text,
    /// `r".."` or `r#".."#`
    RawText,

    Import,
    Export,
    Private,
    If,
    Then,
    Else,
    For,
    In,
    And,
    Or,
    Not,

    OpenRound,
    CloseRound,
    OpenSquare,
    CloseSquare,
    OpenCurly,
    CloseCurly,
    Comma,
    Colon,
    /// `=`
    Is,
    /// `=>`
    Arrow,
    /// `->`
    Holds,
    /// `<-`
    OneOf,
    /// `|>`
    PipeInto,
    Ampersand,
    Bar,
    Question,
    Bang,
    Dot,
    /// `..`
    DotDot,
    /// `...`
    Ellipsis,
    Plus,
    Minus,
    Star,
    Slash,
    Percent,
    Equal,
    NotEqual,
    Less,
    Greater,
    LessOrEqual,
    GreaterOrEqual,

    // Made by the layout stage, never by the lexer.
    /// A comma, or a new line that does what a comma does.
    Next,
    /// An indented body starts.
    Indent,
    /// An indented body ends.
    Outdent,
    End,
}

impl Kind {
    pub fn opens(self) -> bool {
        matches!(self, Kind::OpenRound | Kind::OpenSquare | Kind::OpenCurly)
    }

    pub fn closes(self) -> bool {
        matches!(self, Kind::CloseRound | Kind::CloseSquare | Kind::CloseCurly)
    }
}

#[derive(Clone, Copy, Debug, PartialEq, Eq)]
pub struct Token {
    pub kind: Kind,
    pub span: Span,
    /// The first token on its line.
    pub first: bool,
    /// Signs before it on its line.
    pub column: usize,
}

impl Token {
    pub fn text(self, source: &str) -> &str {
        &source[self.span.start..self.span.end]
    }
}

#[derive(Clone, Copy, Debug, PartialEq, Eq)]
pub struct Comment {
    pub span: Span,
    /// Stands on a line of its own.
    pub own_line: bool,
    pub column: usize,
    /// The number of tokens before it.
    pub before: usize,
}

#[derive(Clone, Debug)]
pub struct Lexed {
    pub tokens: Vec<Token>,
    pub comments: Vec<Comment>,
}

/// Longest first, so that `...` isn't read as `..` and `.`.
const MARKS: [(&str, Kind); 31] = [
    ("...", Kind::Ellipsis),
    ("..", Kind::DotDot),
    ("=>", Kind::Arrow),
    ("->", Kind::Holds),
    ("<-", Kind::OneOf),
    ("|>", Kind::PipeInto),
    ("==", Kind::Equal),
    ("!=", Kind::NotEqual),
    ("<=", Kind::LessOrEqual),
    (">=", Kind::GreaterOrEqual),
    ("(", Kind::OpenRound),
    (")", Kind::CloseRound),
    ("[", Kind::OpenSquare),
    ("]", Kind::CloseSquare),
    ("{", Kind::OpenCurly),
    ("}", Kind::CloseCurly),
    (",", Kind::Comma),
    (":", Kind::Colon),
    ("=", Kind::Is),
    ("&", Kind::Ampersand),
    ("|", Kind::Bar),
    ("?", Kind::Question),
    ("!", Kind::Bang),
    (".", Kind::Dot),
    ("+", Kind::Plus),
    ("-", Kind::Minus),
    ("*", Kind::Star),
    ("/", Kind::Slash),
    ("%", Kind::Percent),
    ("<", Kind::Less),
    (">", Kind::Greater),
];

fn keyword(word: &str) -> Option<Kind> {
    Some(match word {
        "import" => Kind::Import,
        "export" => Kind::Export,
        "private" => Kind::Private,
        "if" => Kind::If,
        "then" => Kind::Then,
        "else" => Kind::Else,
        "for" => Kind::For,
        "in" => Kind::In,
        "and" => Kind::And,
        "or" => Kind::Or,
        "not" => Kind::Not,
        _ => return None,
    })
}

/// Reads a whole file.
pub fn lex(source: &str) -> Result<Lexed, Diagnostic> {
    lex_part(source, Span::new(0, source.len()))
}

/// Reads one part of a source, such as a value inside a text. Spans count from the start of the source.
pub fn lex_part(source: &str, part: Span) -> Result<Lexed, Diagnostic> {
    let mut lexer = Lexer {
        source: &source[..part.end],
        at: part.start,
        line_start: part.start,
        first: true,
        lexed: Lexed { tokens: Vec::new(), comments: Vec::new() },
    };
    while lexer.step()? {}
    Ok(lexer.lexed)
}

struct Lexer<'a> {
    source: &'a str,
    at: usize,
    line_start: usize,
    first: bool,
    lexed: Lexed,
}

impl<'a> Lexer<'a> {
    fn rest(&self) -> &'a str {
        &self.source[self.at..]
    }

    fn column(&self) -> usize {
        self.source[self.line_start..self.at].chars().count()
    }

    fn step(&mut self) -> Result<bool, Diagnostic> {
        let rest = self.rest();
        let Some(c) = rest.chars().next() else { return Ok(false) };
        let here = Span::new(self.at, self.at + c.len_utf8());
        match c {
            '\n' => {
                self.at += 1;
                self.line_start = self.at;
                self.first = true;
            }
            ' ' => self.at += 1,
            '\r' if rest.starts_with("\r\n") => self.at += 1,
            '\t' => {
                return Err(Diagnostic::new(here, "a tab can't be used here")
                    .help("use four spaces for each step in"));
            }
            '/' if rest.starts_with("//") => {
                let length = rest.find('\n').unwrap_or(rest.len());
                let span = Span::new(self.at, self.at + rest[..length].trim_end().len());
                self.lexed.comments.push(Comment {
                    span,
                    own_line: self.first,
                    column: self.column(),
                    before: self.lexed.tokens.len(),
                });
                self.at += length;
            }
            '"' => {
                let length = text_length(rest).ok_or_else(|| {
                    Diagnostic::new(here, "this text is never closed")
                        .help("end it with `\"` on the same line; a new line inside a text is `\\n`")
                })?;
                self.push(Kind::Text, length);
            }
            'r' if raw_hashes(rest).is_some() => {
                let hashes = raw_hashes(rest).unwrap_or(0);
                let end = format!("\"{}", "#".repeat(hashes));
                let body = hashes + 2;
                let length = rest[body..]
                    .find(&end)
                    .filter(|length| !rest[body..body + length].contains('\n'))
                    .ok_or_else(|| {
                        Diagnostic::new(here, "this text is never closed")
                            .help(format!("end it with `{end}` on the same line"))
                    })?;
                self.push(Kind::RawText, body + length + end.len());
            }
            '0'..='9' => self.number()?,
            c if c.is_alphabetic() || c == '_' => self.word()?,
            _ => {
                let Some((mark, kind)) = MARKS.iter().find(|(mark, kind)| {
                    // `a <-1` compares `a` with -1.
                    let ends = || rest[mark.len()..].chars().next().is_none_or(char::is_whitespace);
                    rest.starts_with(mark) && (*kind != Kind::OneOf || ends())
                }) else {
                    let mut error = Diagnostic::new(here, format!("`{c}` means nothing in Rostfri"));
                    if c == ';' {
                        error = error.help("start a new line instead");
                    }
                    return Err(error);
                };
                self.push(*kind, mark.len());
            }
        }
        Ok(true)
    }

    fn push(&mut self, kind: Kind, length: usize) {
        self.lexed.tokens.push(Token {
            kind,
            span: Span::new(self.at, self.at + length),
            first: self.first,
            column: self.column(),
        });
        self.first = false;
        self.at += length;
    }

    fn number(&mut self) -> Result<(), Diagnostic> {
        let rest = self.rest();
        let digits = |text: &str| text.bytes().take_while(u8::is_ascii_digit).count();
        let mut length = digits(rest);
        if rest[length..].starts_with('.') {
            let decimals = digits(&rest[length + 1..]);
            if decimals > 0 {
                length += 1 + decimals;
            }
        }
        let tail = word_length(&rest[length..]);
        if tail > 0 {
            let span = Span::new(self.at, self.at + length + tail);
            return Err(Diagnostic::new(span, "a number can't run into a word")
                .help("numbers are written `12` or `27.5`, and names start with a letter"));
        }
        self.push(Kind::Number, length);
        Ok(())
    }

    fn word(&mut self) -> Result<(), Diagnostic> {
        let rest = self.rest();
        let length = word_length(rest);
        let word = &rest[..length];
        let kind = match keyword(word) {
            Some(kind) => kind,
            None if word == "_" => Kind::Name,
            None if word.starts_with('_') => {
                let span = Span::new(self.at, self.at + length);
                return Err(Diagnostic::new(span, "a name starts with a letter")
                    .help("`_` alone takes any value without naming it"));
            }
            None if word.starts_with(char::is_uppercase) => Kind::TypeName,
            None => Kind::Name,
        };
        self.push(kind, length);
        Ok(())
    }
}

fn word_length(text: &str) -> usize {
    text.find(|c: char| !(c.is_alphanumeric() || c == '_')).unwrap_or(text.len())
}

/// The length of a text with both quotes, or nothing if it doesn't end on its line.
fn text_length(rest: &str) -> Option<usize> {
    let mut signs = rest.char_indices().skip(1);
    while let Some((at, c)) = signs.next() {
        match c {
            '"' => return Some(at + 1),
            '\n' => return None,
            '\\' => {
                signs.next().filter(|(_, escaped)| *escaped != '\n')?;
            }
            _ => {}
        }
    }
    None
}

/// The number of `#` if a raw text starts here.
fn raw_hashes(rest: &str) -> Option<usize> {
    let after = rest.strip_prefix('r')?;
    let hashes = after.bytes().take_while(|b| *b == b'#').count();
    after[hashes..].starts_with('"').then_some(hashes)
}
