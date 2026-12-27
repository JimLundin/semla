//! Writes a program in the standard layout.
//!
//! Spaces, indentation, the columns of arms and of the parts of a value, and the lines of every `for` and `if` follow from the
//! program, and so does the empty line after a value that is written on several lines.
//! Other line breaks, comments and single empty lines stay where they were written.

use crate::diagnostic::{Diagnostic, Span};
use crate::lexer::{Comment, Kind, Token};
use crate::parser::{BodyKind, BodyMark, Head, Parsed, parse_with_marks};

/// The longest line a `for` or an `if` may make.
pub const WIDTH: usize = 100;
/// The most spaces that lining up in columns may add to a line.
const MOST_PADDING: usize = 16;
const STEP: usize = 4;

/// The program in the standard layout, or what is wrong with it if it can't be read.
pub fn format(source: &str) -> Result<String, Vec<Diagnostic>> {
    let parsed = parse_with_marks(source)?;
    let mut formatter = Formatter::new(source, &parsed);
    // Each round puts right at least one `for` or `if`, and one can need a few steps.
    for _ in 0..=parsed.marks.heads.len() * 8 {
        let page = formatter.write();
        if !formatter.improve(&page) {
            return Ok(page.text);
        }
    }
    Ok(formatter.write().text)
}

/// Every `for` and `if` that isn't laid out as the language asks for.
pub fn check_layout(source: &str) -> Result<Vec<Diagnostic>, Vec<Diagnostic>> {
    let parsed = parse_with_marks(source)?;
    let formatter = Formatter::new(source, &parsed);
    let page = Page {
        text: source.to_string(),
        spans: parsed.lexed.tokens.iter().map(|token| token.span).collect(),
    };
    let mut errors = Vec::new();
    for head in &formatter.heads {
        let token = parsed.lexed.tokens[head.start];
        let word = token.text(source);
        if let Some(problem) = formatter.problem(&page, head) {
            errors.push(
                Diagnostic::new(token.span, format!("this `{word}` {}", problem.describe()))
                    .help("`rostfri format` puts it right"),
            );
        }
    }
    Ok(errors)
}

/// What is wrong with the layout of an `if` or a `for`.
#[derive(Clone, Copy, Debug, PartialEq, Eq)]
enum Problem {
    /// It has several lines, so it should start one.
    Start,
    /// Each of its steps should have a line.
    Stack,
    /// Its steps are in the wrong column.
    Column,
    /// It should be on one line.
    Join,
    /// It should stand right after the `=`.
    Pull,
    /// What it gives should stand on the next line.
    Below,
}

impl Problem {
    fn describe(self) -> &'static str {
        match self {
            Problem::Start => "takes several lines, so it starts a line of its own",
            Problem::Stack => "has several steps, so each `and`, `then` and `else` starts a line",
            Problem::Column => {
                "has a step in the wrong column: `and` stands four spaces in, and `then` and `else` stand level with it"
            }
            Problem::Join => "fits on one line, so it stands on one line",
            Problem::Pull => "fits after the `=`, so it stands there",
            Problem::Below => "needs what follows `then` and `else` on lines of its own",
        }
    }
}

/// A text, and where each token stands in it.
struct Page {
    text: String,
    spans: Vec<Span>,
}

impl Page {
    fn line_start(&self, token: usize) -> usize {
        self.text[..self.spans[token].start].rfind('\n').map_or(0, |i| i + 1)
    }

    fn column(&self, token: usize) -> usize {
        self.text[self.line_start(token)..self.spans[token].start].chars().count()
    }

    fn same_line(&self, first: usize, last: usize) -> bool {
        !self.text[self.spans[first].start..self.spans[last].start].contains('\n')
    }
}

/// A body, or what stands between two brackets.
struct Frame {
    /// The first token that isn't in it.
    end: usize,
    /// Where its lines start, if it has lines of its own.
    column: Option<usize>,
    /// Where they started in the source.
    written: usize,
    /// Where the line that opened it starts.
    base: usize,
}

struct Word<'a> {
    /// Nothing for a comment.
    token: Option<usize>,
    /// Spaces before it.
    gap: usize,
    text: &'a str,
}

struct Line<'a> {
    empty_before: bool,
    indent: usize,
    words: Vec<Word<'a>>,
}

struct Formatter<'a> {
    source: &'a str,
    parsed: &'a Parsed,
    tokens: &'a [Token],
    /// In the order they start.
    heads: Vec<Head>,
    /// Which tokens start a line.
    first: Vec<bool>,
    /// Which tokens have a comment right before them. They always start a line.
    after_comment: Vec<bool>,
    /// For each token with a body after it, such as `=>` or `then`, the first token after that body.
    body_end: Vec<Option<usize>>,
    /// For each `and`, `then` and `else` of an `if` or `for`: where that starts, and the extra indent.
    step_of: Vec<Option<(usize, usize)>>,
    /// For each token that starts a statement right after a value, the `->` that the parts of the value
    /// stand after.
    after_value: Vec<Vec<usize>>,
}

impl<'a> Formatter<'a> {
    fn new(source: &'a str, parsed: &'a Parsed) -> Self {
        let tokens = &parsed.lexed.tokens;
        let mut after_comment = vec![false; tokens.len()];
        for comment in &parsed.lexed.comments {
            if let Some(after) = after_comment.get_mut(comment.before) {
                *after = true;
            }
        }
        let mut body_end = vec![None; tokens.len()];
        for body in &parsed.marks.bodies {
            body_end[body.opener] = Some(body.end);
        }
        let mut heads = parsed.marks.heads.clone();
        heads.sort_by_key(|head| head.start);
        let mut step_of = vec![None; tokens.len()];
        for head in &heads {
            for and in &head.ands {
                step_of[*and] = Some((head.start, STEP));
            }
            for step in head.then.into_iter().chain(head.otherwise) {
                step_of[step] = Some((head.start, 0));
            }
        }
        let first = tokens.iter().map(|token| token.first).collect();
        let mut after_value = vec![Vec::new(); tokens.len()];
        for body in &parsed.marks.bodies {
            // An empty line was asked for between statements only, not between the parts of a value.
            if body.kind == BodyKind::Held && parsed.marks.steps.contains(&body.end) {
                after_value[body.end].push(body.opener);
            }
        }
        Formatter { source, parsed, tokens, heads, first, after_comment, body_end, step_of, after_value }
    }

    fn kind(&self, token: usize) -> Kind {
        self.tokens[token].kind
    }

    /// A comma at the end of a line says the same as the new line, so it is left out.
    fn is_spare_comma(&self, token: usize) -> bool {
        self.kind(token) == Kind::Comma && self.parsed.starts_item.get(token + 1) == Some(&true)
    }

    // --- writing

    fn write(&self) -> Page {
        let mut lines = self.lines();
        self.line_up(&mut lines);
        let mut text = String::new();
        let mut spans = vec![Span::new(0, 0); self.tokens.len()];
        for line in &lines {
            if line.empty_before {
                text.push('\n');
            }
            text.push_str(&" ".repeat(line.indent));
            for word in &line.words {
                text.push_str(&" ".repeat(word.gap));
                if let Some(token) = word.token {
                    spans[token] = Span::new(text.len(), text.len() + word.text.len());
                }
                text.push_str(word.text);
            }
            text.push('\n');
        }
        // A comma that was left out counts as standing at the end of the token before it.
        for token in 1..self.tokens.len() {
            if self.is_spare_comma(token) {
                let end = spans[token - 1].end;
                spans[token] = Span::new(end, end);
            }
        }
        Page { text, spans }
    }

    fn lines(&self) -> Vec<Line<'a>> {
        let mut lines: Vec<Line<'a>> = Vec::new();
        let mut frames = vec![Frame { end: usize::MAX, column: Some(0), written: 0, base: 0 }];
        // The indent of the line on which each token stands.
        let mut indents = vec![0; self.tokens.len()];
        let mut comments = self.parsed.lexed.comments.iter().peekable();
        // The end of what was written last, in the source.
        let mut written = 0;
        let mut previous: Option<usize> = None;

        for token in 0..=self.tokens.len() {
            let mut levels = self.levels(token, &frames);
            let indent = if token == self.tokens.len() {
                0
            } else if previous.is_none() || self.first[token] || self.after_comment[token] {
                let current = previous.map_or(0, |previous| indents[previous]);
                self.indent(token, current, &mut frames, &indents)
            } else {
                while frames.last().is_some_and(|frame| frame.end <= token) {
                    frames.pop();
                }
                indents[token.saturating_sub(1)]
            };

            // The first line of a body or a bracket has no empty line before it.
            let opened = previous.is_none_or(|p| self.kind(p).opens() || self.body_end[p].is_some());
            match self.tokens.get(token) {
                Some(next) if next.kind.closes() => {
                    if levels.is_empty() {
                        levels.push((0, indent + STEP));
                    }
                }
                Some(next) => levels.push((next.column, indent)),
                None => levels.push((0, 0)),
            }
            let mut commented = false;
            // Comments at the level of the next statement belong to it, so the empty line comes first.
            let values = self.after_value.get(token);
            let mut needs_empty =
                values.is_some_and(|values| values.iter().any(|value| self.starts_line(value + 1)));
            while let Some(comment) = comments.next_if(|comment| comment.before == token) {
                let text = &self.source[comment.span.start..comment.span.end];
                match lines.last_mut() {
                    Some(line) if !comment.own_line => {
                        // Written by hand to stand in columns, perhaps, so the spaces stay.
                        let gap = (comment.span.start - written).max(1);
                        line.words.push(Word { token: None, gap, text });
                    }
                    _ => {
                        let empty = self.empty_line(written, comment.span.start);
                        let own_indent = Self::comment_indent(comment, &levels);
                        let is_needed = needs_empty && own_indent == indent;
                        needs_empty &= !is_needed;
                        lines.push(Line {
                            empty_before: is_needed || empty && (commented || !opened) && !lines.is_empty(),
                            indent: own_indent,
                            words: vec![Word { token: None, gap: 0, text }],
                        });
                        commented = true;
                    }
                }
                written = comment.span.end;
            }
            if token == self.tokens.len() {
                break;
            }

            indents[token] = indent;
            let here = self.tokens[token];
            if self.is_spare_comma(token) {
                written = here.span.end;
                continue;
            }
            let word = Word { token: Some(token), gap: 0, text: here.text(self.source) };
            if previous.is_none() || self.first[token] || self.after_comment[token] {
                let empty = self.empty_line(written, here.span.start);
                let starts_item = previous.is_none() || self.parsed.starts_item[token];
                lines.push(Line {
                    empty_before: needs_empty || empty && starts_item && !lines.is_empty(),
                    indent,
                    words: vec![word],
                });
            } else if let (Some(line), Some(previous)) = (lines.last_mut(), previous) {
                let gap = usize::from(self.space_between(previous, token));
                line.words.push(Word { gap, ..word });
            }
            if here.kind.opens() {
                frames.push(Frame {
                    end: self.parsed.partner[token] + 1,
                    column: None,
                    written: 0,
                    base: indent,
                });
            }
            written = here.span.end;
            previous = Some(token);
        }
        lines
    }

    fn empty_line(&self, from: usize, to: usize) -> bool {
        self.source[from..to].matches('\n').count() > 1
    }

    /// Where a line that starts with this token starts. `current` is the indent of the line before.
    fn indent(&self, token: usize, current: usize, frames: &mut Vec<Frame>, indents: &[usize]) -> usize {
        while frames.last().is_some_and(|frame| frame.end <= token) {
            frames.pop();
        }
        if self.kind(token).closes() {
            return indents[self.parsed.partner[token]];
        }
        if let Some((head, extra)) = self.step_of[token] {
            return indents[head] + extra;
        }
        let Some(previous) = token.checked_sub(1) else { return 0 };
        if let Some(end) = self.body_end[previous] {
            let column = current + STEP;
            frames.push(Frame {
                end,
                column: Some(column),
                written: self.tokens[token].column,
                base: column,
            });
            return column;
        }
        let Some(frame) = frames.last_mut() else { return 0 };
        if self.kind(previous).opens() {
            frame.column = Some(frame.base + STEP);
            frame.written = self.tokens[token].column;
        }
        let column = frame.column.unwrap_or(frame.base);
        let goes_on = !self.parsed.starts_item[token];
        if self.kind(previous).opens() || !goes_on { column } else { column + STEP }
    }

    /// The levels a comment before this token can stand at: that of the line after it, and those of
    /// everything that ends here. Each is a column in the source and the one that it becomes.
    fn levels(&self, token: usize, frames: &[Frame]) -> Vec<(usize, usize)> {
        let closes = self.tokens.get(token).is_some_and(|t| t.kind.closes());
        let ends = frames.iter().filter(|frame| frame.end <= token + usize::from(closes));
        ends.filter_map(|frame| Some((frame.written, frame.column?))).collect()
    }

    /// Of all the levels it can stand at, a comment takes the deepest one it was written at.
    fn comment_indent(comment: &Comment, levels: &[(usize, usize)]) -> usize {
        let reached = levels.iter().filter(|(written, _)| *written <= comment.column);
        let level = reached.max().or_else(|| levels.iter().min());
        level.map_or(0, |(_, column)| *column)
    }

    fn space_between(&self, left: usize, right: usize) -> bool {
        let marks = &self.parsed.marks;
        if marks.tight_after[left] || marks.tight_before[right] {
            return false;
        }
        let after = matches!(
            self.kind(left),
            Kind::OpenRound | Kind::OpenSquare | Kind::Dot | Kind::DotDot | Kind::Ellipsis
        );
        let before = matches!(
            self.kind(right),
            Kind::CloseRound | Kind::CloseSquare | Kind::Comma | Kind::Colon | Kind::Dot | Kind::DotDot
        );
        !after && !before
    }

    // --- columns

    /// Lines up short arms, and the parts of a value, that stand one per line.
    fn line_up(&self, lines: &mut [Line<'a>]) {
        // For each token, its line and its place among the words there.
        let mut places = vec![(0, 0); self.tokens.len()];
        for (number, line) in lines.iter().enumerate() {
            for (place, word) in line.words.iter().enumerate() {
                if let Some(token) = word.token {
                    places[token] = (number, place);
                }
            }
        }
        for body in &self.parsed.marks.bodies {
            let mark = match body.kind {
                BodyKind::Arms => Kind::Arrow,
                BodyKind::Held => Kind::Holds,
                BodyKind::Steps | BodyKind::Type => continue,
            };
            for (token, padding) in self.padding(body, mark, lines, &places) {
                let (line, place) = places[token];
                lines[line].words[place].gap += padding;
            }
        }
    }

    /// The spaces to add before the first `=>` of each arm, or the first `->` of each part of a value.
    fn padding(
        &self,
        body: &BodyMark,
        mark: Kind,
        lines: &[Line],
        places: &[(usize, usize)],
    ) -> Vec<(usize, usize)> {
        let (open, end) = (body.opener, body.end);
        let starts_line = |token: usize| places[token].1 == 0;
        if open + 1 >= end || !starts_line(open + 1) {
            return Vec::new();
        }
        let from = places[open + 1].0;
        let to = places[end - 1].0;
        if lines[from..=to].iter().any(|line| line.empty_before) {
            return Vec::new();
        }

        let mut members: Vec<Member> = Vec::new();
        let mut token = open + 1;
        while token < end {
            if token == open + 1 || self.parsed.starts_item[token] && starts_line(token) {
                members.push(Member { line: places[token].0, first: token, mark: None });
            }
            let Some(member) = members.last_mut() else { return Vec::new() };
            if !self.is_spare_comma(token) && places[token].0 != member.line {
                return Vec::new();
            }
            // The `->` in a loop or after `...` isn't the one of a field or a key.
            if self.kind(token) == mark && !matches!(self.kind(member.first), Kind::For | Kind::Ellipsis) {
                member.mark.get_or_insert(token);
            }
            if self.kind(token).opens() {
                token = self.parsed.partner[token];
                if places[token].0 != member.line {
                    return Vec::new();
                }
            }
            token += 1;
        }

        let mut marks = Vec::new();
        for member in &members {
            if let Some(mark) = member.mark {
                marks.push((mark, column(&lines[member.line], places[mark].1)));
            }
        }
        let Some(right) = marks.iter().map(|(_, column)| *column).max() else { return Vec::new() };
        let fits = marks.iter().all(|(mark, column)| {
            let padding = right - column;
            padding <= MOST_PADDING && width(&lines[places[*mark].0]) + padding <= WIDTH
        });
        if marks.len() < 2 || !fits {
            return Vec::new();
        }
        marks.into_iter().map(|(mark, column)| (mark, right - column)).collect()
    }

    // --- if and for

    /// Puts right what is wrong with the outermost loops and conditions. Gives false if nothing was.
    fn improve(&mut self, page: &Page) -> bool {
        let mut improved = false;
        let mut done = 0;
        for index in 0..self.heads.len() {
            let head = self.heads[index].clone();
            if head.start < done {
                continue;
            }
            if let Some(problem) = self.problem(page, &head) {
                self.solve(problem, &head);
                improved = true;
                done = head.end;
            }
        }
        improved
    }

    fn starts_line(&self, token: usize) -> bool {
        self.first[token] || self.after_comment[token]
    }

    fn problem(&self, page: &Page, head: &Head) -> Option<Problem> {
        let steps = || head.ands.iter().copied().chain(head.then);
        let below = self.gives_below(head);
        let fits = self.fits(page, head, below);
        let starts = self.starts_line(head.start);
        let comment_inside = (head.start + 1..=self.last_step(head)).any(|token| self.after_comment[token]);

        let stacked = match head.ands.len() {
            0 => false,
            1 => !fits || comment_inside,
            _ => true,
        };
        // A comment before a step puts that step on a line of its own.
        let broken = steps().chain(head.otherwise).any(|token| self.after_comment[token]);
        let on_lines = stacked || broken || below && head.otherwise.is_some();
        if on_lines && !starts {
            return Some(Problem::Start);
        }
        if stacked {
            let otherwise = head.otherwise.is_none_or(|token| self.starts_line(token));
            if !steps().all(|token| self.starts_line(token)) || !otherwise {
                return Some(Problem::Stack);
            }
        } else if steps().any(|token| self.first[token] && !self.after_comment[token]) {
            return Some(Problem::Join);
        }
        if let Some(otherwise) = head.otherwise {
            if below != self.starts_line(otherwise + 1) || head.ends_in_lines && !below {
                return Some(Problem::Below);
            }
            if below && !self.starts_line(otherwise) {
                return Some(Problem::Stack);
            }
            if !stacked && !below && self.starts_line(otherwise) {
                let comment = self.after_comment[otherwise];
                return Some(if comment { Problem::Below } else { Problem::Join });
            }
        }
        let column = page.column(head.start);
        let misplaced = |token: usize, extra| self.starts_line(token) && page.column(token) != column + extra;
        if starts
            && (head.ands.iter().any(|token| misplaced(*token, STEP))
                || head.then.is_some_and(|token| misplaced(token, 0))
                || head.otherwise.is_some_and(|token| misplaced(token, 0)))
        {
            return Some(Problem::Column);
        }
        if !on_lines && fits && starts && !self.after_comment[head.start] && self.follows_is(head.start) {
            return Some(Problem::Pull);
        }
        if head.ands.is_empty() && !fits && !below && head.then.is_some() {
            return Some(Problem::Below);
        }
        None
    }

    /// Whether what it gives stands on the line after `then`.
    fn gives_below(&self, head: &Head) -> bool {
        head.then.is_some_and(|then| self.starts_line(then + 1))
    }

    /// Its `then`, or without one its last `and`.
    fn last_step(&self, head: &Head) -> usize {
        head.then.or(head.ands.last().copied()).unwrap_or(head.start)
    }

    fn follows_is(&self, token: usize) -> bool {
        token > 0 && self.kind(token - 1) == Kind::Is
    }

    /// Whether it would fit if it stood on one line, or with what it gives on the next line.
    fn fits(&self, page: &Page, head: &Head, below: bool) -> bool {
        let text = |from: usize, to: usize| &page.text[page.spans[from].start..page.spans[to].end];
        let mut start = head.start;
        let mut line = String::new();
        // Measured where it would stand if it didn't start a line.
        if self.starts_line(start) && start > 0 && !self.after_comment[start] {
            let previous = start - 1;
            let in_bracket = self.kind(previous).opens() && self.starts_line(self.parsed.partner[previous]);
            if self.follows_is(start) || in_bracket {
                start = previous;
            }
        }
        line.push_str(&page.text[page.line_start(start)..page.spans[start].start]);
        if start != head.start {
            line.push_str(text(start, start));
            if self.follows_is(head.start) {
                line.push(' ');
            }
        }

        let marks = head.ands.iter().copied().chain(head.then).chain(head.otherwise);
        let mut from = head.start;
        for mark in marks {
            line.push_str(text(from, mark - 1));
            line.push(' ');
            from = mark;
        }
        let mut last = from;
        while last + 1 < self.tokens.len() && page.same_line(from, last + 1) {
            last += 1;
        }
        line.push_str(text(from, last));

        let mut widths = line.lines().map(|line| line.chars().count());
        if below { widths.next().is_none_or(|w| w <= WIDTH) } else { widths.all(|w| w <= WIDTH) }
    }

    fn solve(&mut self, problem: Problem, head: &Head) {
        let steps: Vec<usize> = head.ands.iter().copied().chain(head.then).chain(head.otherwise).collect();
        match problem {
            Problem::Start => {
                self.first[head.start] = true;
                let previous = head.start.checked_sub(1).filter(|p| self.kind(*p).opens());
                if let Some(close) = previous.map(|p| self.parsed.partner[p])
                    && close == head.end
                {
                    self.first[close] = true;
                }
            }
            Problem::Stack if !head.ands.is_empty() => {
                for token in steps {
                    self.first[token] = true;
                }
            }
            Problem::Stack => {
                if let Some(otherwise) = head.otherwise {
                    self.first[otherwise] = true;
                }
            }
            Problem::Join => {
                let below = self.gives_below(head);
                for token in steps {
                    if !(below && Some(token) == head.otherwise) {
                        self.first[token] = false;
                    }
                }
            }
            Problem::Pull => self.first[head.start] = false,
            Problem::Below => {
                if let Some(then) = head.then {
                    self.first[then + 1] = true;
                }
                if let Some(otherwise) = head.otherwise {
                    self.first[otherwise] = true;
                    self.first[otherwise + 1] = true;
                }
            }
            // Writing always gives the right column.
            Problem::Column => {}
        }
    }
}

/// One arm, or one part of a value.
struct Member {
    line: usize,
    first: usize,
    mark: Option<usize>,
}

/// Where a word starts on its line.
fn column(line: &Line, place: usize) -> usize {
    let before: usize = line.words[..place].iter().map(|w| w.gap + w.text.chars().count()).sum();
    line.indent + before + line.words[place].gap
}

fn width(line: &Line) -> usize {
    let words = line.words.iter().filter(|word| word.token.is_some());
    line.indent + words.map(|w| w.gap + w.text.chars().count()).sum::<usize>()
}
