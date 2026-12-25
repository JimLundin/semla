//! Places in the source, and what is wrong there.

/// A piece of the source, in bytes, up to but not including `end`.
#[derive(Clone, Copy, Debug, PartialEq, Eq, Hash)]
pub struct Span {
    pub start: usize,
    pub end: usize,
}

impl Span {
    pub fn new(start: usize, end: usize) -> Span {
        Span { start, end }
    }

    /// From the start of this span to the end of the other.
    pub fn to(self, other: Span) -> Span {
        Span::new(self.start, other.end.max(self.start))
    }
}

/// An error, with a hint on how to fix it when there is one.
#[derive(Clone, Debug, PartialEq, Eq)]
pub struct Diagnostic {
    pub span: Span,
    pub message: String,
    pub help: Option<String>,
}

impl Diagnostic {
    pub fn new(span: Span, message: impl Into<String>) -> Diagnostic {
        Diagnostic { span, message: message.into(), help: None }
    }

    pub fn help(mut self, help: impl Into<String>) -> Diagnostic {
        self.help = Some(help.into());
        self
    }

    /// The error as shown in a terminal, with the line it is about.
    pub fn render(&self, file: &str, source: &str) -> String {
        let (line, column) = position(source, self.span.start);
        let text = source.lines().nth(line - 1).unwrap_or("");
        let left = text.chars().count().saturating_sub(column - 1);
        let covered = source.get(self.span.start..self.span.end).unwrap_or("");
        let width = covered.chars().take_while(|c| *c != '\n').count().clamp(1, left.max(1));
        let number = line.to_string();
        let margin = " ".repeat(number.len());
        let mut out = format!(
            "error: {}\n{margin}--> {file}:{line}:{column}\n{margin} |\n{number} | {text}\n{margin} | {}{}\n",
            self.message,
            " ".repeat(column - 1),
            "^".repeat(width),
        );
        if let Some(help) = &self.help {
            out.push_str(&format!("{margin} = help: {help}\n"));
        }
        out
    }
}

/// The line and the column of a place in the source, both counted from 1.
pub fn position(source: &str, offset: usize) -> (usize, usize) {
    let before = &source[..offset.min(source.len())];
    let line_start = before.rfind('\n').map_or(0, |i| i + 1);
    let line = before.matches('\n').count() + 1;
    (line, before[line_start..].chars().count() + 1)
}
