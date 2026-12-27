//! How types are written for people: in errors, and between the lines of a program.

use std::collections::{BTreeMap, HashMap, HashSet};
use std::rc::Rc;

use super::types::{Ask, Callee, Code, Effect, Effects, Failures, Outcome, Reason, Type, Unknown};
use super::{Checker, Key};
use crate::ast::{Expr, ExprKind, Ident, Operator};
use crate::diagnostic::Span;
use crate::program::Meaning;

/// The names of the unknown types in one piece of text: `A`, `B` and so on, `K` for keys and `E` for
/// failures.
#[derive(Default)]
pub(super) struct Letters {
    types: HashMap<Rc<Unknown>, String>,
    failures: HashMap<Rc<Unknown>, String>,
    /// In the order in which they were first shown.
    shown: Vec<Rc<Unknown>>,
    /// Those that are being written now, from the outside in.
    inside: Vec<Rc<Unknown>>,
    /// Lists, maps and functions that have themselves as a part, so they need a letter as well.
    round: HashSet<Rc<Unknown>>,
    values: usize,
    keys: usize,
}

impl Letters {
    fn letter(&mut self, unknown: &Rc<Unknown>, is_key: bool) -> String {
        if let Some(letter) = self.types.get(unknown) {
            return letter.clone();
        }
        let numbered = |letter: &str, count: usize| match count {
            0 => letter.to_string(),
            _ => format!("{letter}{}", count + 1),
        };
        let letter = if is_key {
            self.keys += 1;
            numbered("K", self.keys - 1)
        } else {
            const LETTERS: [&str; 23] = [
                "A", "B", "C", "D", "F", "G", "H", "I", "J", "L", "M", "N", "O", "P", "Q", "R", "S", "T",
                "U", "V", "W", "X", "Y",
            ];
            self.values += 1;
            numbered(LETTERS[(self.values - 1) % LETTERS.len()], (self.values - 1) / LETTERS.len())
        };
        self.types.insert(unknown.clone(), letter.clone());
        letter
    }

    fn failure(&mut self, unknown: &Rc<Unknown>) -> String {
        let next = match self.failures.len() {
            0 => "E".to_string(),
            count => format!("E{}", count + 1),
        };
        self.failures.entry(unknown.clone()).or_insert(next).clone()
    }

    fn show(&mut self, unknown: &Rc<Unknown>) {
        if !self.shown.contains(unknown) {
            self.shown.push(unknown.clone());
        }
    }
}

/// Something that is shown after a place in the program.
#[derive(Clone, Debug, Default)]
pub(super) struct Hint {
    types: Vec<Type>,
    fails: Failures,
    outside: Effects,
    /// The name in front of it says the same already.
    known: bool,
}

pub(super) type Hints = BTreeMap<usize, Hint>;

/// Text that goes into a program at one place.
#[derive(Clone, Debug, PartialEq, Eq)]
pub struct Insert {
    pub at: usize,
    pub text: String,
    /// Where the function starts that it belongs to.
    pub from: usize,
    /// It stands on lines of its own, under the function.
    pub own_line: bool,
}

impl<'p> Checker<'p> {
    // --- collecting

    pub(super) fn hint_name(&mut self, name: &Ident, ty: &Type) {
        self.hint(name.span.end, ty, &Failures::new(), &Effects::new());
    }

    pub(super) fn hint_value(&mut self, span: Span, ty: &Type) {
        self.hint(span.end, ty, &Failures::new(), &Effects::new());
    }

    pub(super) fn hint_result(&mut self, span: Span, ty: &Type, fails: &Failures, outside: &Effects) {
        self.hint(span.end, ty, fails, outside);
    }

    /// The value that a branch, a loop or a function ends with, unless it is plain to see.
    pub(super) fn hint_end(&mut self, expr: &'p Expr, ty: &Type) {
        use Operator::*;
        let shown = match &expr.kind {
            ExprKind::List(parts) | ExprKind::Record(parts) => !parts.is_empty(),
            ExprKind::Constructor(_) => true,
            ExprKind::Call { function, .. } => matches!(self.meaning(function), Some(Meaning::Variant(_))),
            ExprKind::Binary { operator, .. } => {
                matches!(operator, Add | Subtract | Multiply | Divide | Remainder)
            }
            _ => false,
        };
        if shown {
            self.hint_value(expr.span, ty);
        }
    }

    fn hint(&mut self, at: usize, ty: &Type, fails: &Failures, outside: &Effects) {
        let ty = ty.clone();
        self.frame_mut().work.hints.entry(at).or_insert_with(|| Hint {
            types: vec![ty],
            fails: fails.clone(),
            outside: outside.clone(),
            known: false,
        });
    }

    /// The value here got a name, so its type is shown there.
    pub(super) fn same_as_name(&mut self, span: Span) {
        if let Some(hint) = self.frame_mut().work.hints.get_mut(&span.end) {
            hint.known = true;
        }
    }

    // --- types as text

    pub(super) fn quoted(&self, ty: &Type) -> String {
        self.quoted_with(ty, &mut Letters::default())
    }

    pub(super) fn quoted_with(&self, ty: &Type, letters: &mut Letters) -> String {
        match self.settled(ty) {
            Type::Function(_) => "a function".to_string(),
            Type::Never => "nothing".to_string(),
            other => format!("`{}`", self.show(&other, letters)),
        }
    }

    /// As `show`, but only the names of the fields when there isn't room for more inside a line.
    fn show_short(&self, ty: &Type, letters: &mut Letters) -> String {
        const ROOM: usize = 32;
        let text = self.show(ty, letters);
        match self.settled(ty) {
            Type::Record(record) if text.len() > ROOM && record.open.is_none() => {
                let names: Vec<&str> = record.fields.iter().map(|(name, _)| &**name).collect();
                format!("({})", names.join(", "))
            }
            Type::List(item) if text.len() > ROOM => format!("[{}]", self.show_short(&item, letters)),
            _ => text,
        }
    }

    pub(super) fn show(&self, ty: &Type, letters: &mut Letters) -> String {
        match self.settled(ty) {
            Type::Never => "never".to_string(),
            Type::Int => "Int".to_string(),
            Type::Number | Type::SomeNumber => "Number".to_string(),
            Type::Text => "String".to_string(),
            Type::List(item) if *item == Type::Never => "()".to_string(),
            Type::List(item) => format!("[{}]", self.show(&item, letters)),
            Type::Map(both) | Type::Entry(both) => {
                self.show_row(&format!("[{}]", self.show(&both.0, letters)), &both.1, letters)
            }
            Type::Record(record) => {
                let mut rows: Vec<String> =
                    record.fields.iter().map(|(name, ty)| self.show_row(name, ty, letters)).collect();
                if let Some((key, value)) = &record.open {
                    let key = format!("[{}]", self.show(key, letters));
                    rows.push(self.show_row(&key, value, letters));
                }
                format!("({})", rows.join(", "))
            }
            Type::Named(id) | Type::Variants(id) => self.named[id].name.clone(),
            Type::Joined(parts) => {
                let mut shown: Vec<String> = Vec::new();
                for ty in parts.iter() {
                    let text = if *ty == Type::Any {
                        "..".to_string()
                    } else {
                        closed(self.show(ty, letters), &["=>", "->"])
                    };
                    // An unknown type that is used as a list looks like any other list.
                    if !shown.contains(&text) {
                        shown.push(text);
                    }
                }
                shown.join(" | ")
            }
            Type::Function(codes) => {
                if let Some(Code::Signature(place, this)) = codes.first() {
                    let _ = this;
                    let (module, signature) = self.signatures[*place];
                    let span = signature.span;
                    return self.program.modules[module].source.text[span.start..span.end].to_string();
                }
                "a function".to_string()
            }
            Type::Unknown(unknown) => self.show_unknown(&unknown, letters),
            Type::Any => "anything".to_string(),
        }
    }

    /// `name -> String` or `[String] -> Int`
    fn show_row(&self, before: &str, value: &Type, letters: &mut Letters) -> String {
        format!("{before} -> {}", closed(self.show(value, letters), &["=>"]))
    }

    fn show_unknown(&self, unknown: &Rc<Unknown>, letters: &mut Letters) -> String {
        if letters.inside.contains(unknown) {
            letters.round.insert(unknown.clone());
            return letters.letter(unknown, false);
        }
        letters.inside.push(unknown.clone());
        let text = self.show_use(unknown, letters);
        letters.inside.pop();
        text
    }

    fn show_use(&self, unknown: &Rc<Unknown>, letters: &mut Letters) -> String {
        if let Unknown::Reason(from) = &**unknown {
            return letters.failure(from);
        }
        let nothing = std::collections::BTreeSet::new();
        let asks = self.asks.get(unknown).unwrap_or(&nothing);
        letters.show(unknown);
        // How it is used says that it is a list, a map or a function.
        let mut lookups =
            asks.iter().filter_map(|ask| if let Ask::Lookup(key) = ask { Some(key) } else { None });
        let key = lookups.find(|key| self.settled(key) != Type::Int);
        if key.is_some() || asks.contains(&Ask::Keys) {
            let own = Type::Unknown(Rc::new(Unknown::Key(unknown.clone())));
            let key = match key.map_or(self.settled(&own), |key| self.settled(key)) {
                Type::Unknown(key) if !self.asks.contains_key(&key) => letters.letter(&key, true),
                other => self.show(&other, letters),
            };
            let item = Type::Unknown(Rc::new(Unknown::Item(unknown.clone())));
            return self.show_row(&format!("[{key}]"), &item, letters);
        }
        if asks.iter().any(|ask| matches!(ask, Ask::Items | Ask::Lookup(_))) {
            return format!(
                "[{}]",
                self.show(&Type::Unknown(Rc::new(Unknown::Item(unknown.clone()))), letters)
            );
        }
        let mut calls =
            asks.iter().filter_map(|ask| if let Ask::Call(types) = ask { Some(types) } else { None });
        if let (Some(types), None) = (calls.next(), calls.next()) {
            let result = Rc::new(Unknown::Call(unknown.clone(), types.clone()));
            return self.show_call(types, &result, letters);
        }
        letters.letter(unknown, matches!(&**unknown, Unknown::Key(_)) || self.is_key(unknown))
    }

    /// Whether something is looked up with it.
    fn is_key(&self, unknown: &Rc<Unknown>) -> bool {
        let as_key = |ask: &Ask| matches!(ask, Ask::Lookup(Type::Unknown(key)) if key == unknown);
        self.asks.values().any(|asks| asks.iter().any(as_key))
    }

    /// `(A, Int) => B ? E`, for an unknown function.
    fn show_call(&self, takes: &[Type], result: &Rc<Unknown>, letters: &mut Letters) -> String {
        let source = Some(result.clone());
        let outcome = Outcome {
            gives: Type::Unknown(result.clone()),
            fails: Failures::from([Reason::Open(source.clone())]),
            outside: Effects::from([Effect::Open(source)]),
        };
        self.show_function(takes, &outcome, letters)
    }

    fn show_function(&self, takes: &[Type], outcome: &Outcome, letters: &mut Letters) -> String {
        let takes: Vec<String> = takes.iter().map(|ty| self.show(ty, letters)).collect();
        let takes = match &takes[..] {
            [only] if only != "()" => closed(only.clone(), &["=>"]),
            all => format!("({})", all.join(", ")),
        };
        let gives = self.show(&outcome.gives, letters);
        let fails = self.failures(&outcome.fails, letters);
        // Without brackets, a `?` or a `!` would belong to the function that it gives.
        let is_plain = fails.is_none() && self.effects(&outcome.outside).is_none();
        let mut text = format!("{takes} => {}", if is_plain { gives } else { closed(gives, &["=>"]) });
        if let Some(fails) = fails {
            text.push_str(&format!(" ? {fails}"));
        }
        if let Some(outside) = self.effects(&outcome.outside) {
            text.push_str(&format!(" ! {outside}"));
        }
        text
    }

    /// The reasons of failures, as after the `?` in a type.
    pub(super) fn failures(&self, fails: &Failures, letters: &mut Letters) -> Option<String> {
        let mut shown: Vec<String> = Vec::new();
        for reason in fails {
            let text = match reason {
                Reason::Plain => "()".to_string(),
                Reason::Type(ty) => self.show(ty, letters),
                Reason::Open(Some(unknown)) if self.can_fail.contains(unknown) => letters.failure(unknown),
                Reason::Open(_) => continue,
            };
            if !shown.contains(&text) {
                shown.push(text);
            }
        }
        (!shown.is_empty()).then(|| shown.join(" | "))
    }

    /// The effects, as after the `!` in a type.
    pub(super) fn effects(&self, outside: &Effects) -> Option<String> {
        let mut shown: Vec<String> = Vec::new();
        for effect in outside {
            let text = match effect {
                Effect::Known(name) => name.to_string(),
                // Only for a function that was sent in: that a method might do it too is just confusing.
                Effect::Open(Some(unknown))
                    if self.reaches_outside.contains(unknown) && matches!(**unknown, Unknown::Call(..)) =>
                {
                    "..".to_string()
                }
                Effect::Open(_) => continue,
            };
            if !shown.contains(&text) {
                shown.push(text);
            }
        }
        (!shown.is_empty()).then(|| shown.join(" & "))
    }

    // --- a whole function

    /// What the unknown types in a text must have, one line for each.
    fn asked(&self, letters: &mut Letters) -> Vec<String> {
        let mut lines = Vec::new();
        let mut at = 0;
        while at < letters.shown.len() {
            let unknown = letters.shown[at].clone();
            at += 1;
            if !matches!(self.settled(&Type::Unknown(unknown.clone())), Type::Unknown(_)) {
                continue;
            }
            let Some(asks) = self.asks.get(&unknown) else { continue };
            let mut has = Vec::new();
            let mut can = Vec::new();
            let calls = asks.iter().filter(|ask| matches!(ask, Ask::Call(_))).count();
            for ask in asks {
                match ask {
                    Ask::Field(name) => {
                        let ty = Type::Unknown(Rc::new(Unknown::Field(unknown.clone(), name.clone())));
                        has.push(self.show_row(name, &ty, letters));
                    }
                    Ask::Method(name, takes) => {
                        let result = Rc::new(Unknown::Method(unknown.clone(), name.clone(), takes.clone()));
                        has.push(format!("{name}: {}", self.show_call(takes, &result, letters)));
                    }
                    Ask::Call(takes) if calls > 1 => {
                        let result = Rc::new(Unknown::Call(unknown.clone(), takes.clone()));
                        can.push(format!("is a function {}", self.show_call(takes, &result, letters)));
                    }
                    Ask::Trait(name) => can.push(format!("keeps the trait {name}")),
                    Ask::Order => can.push("has an order".to_string()),
                    Ask::Printed => can.push("can stand in a text".to_string()),
                    Ask::Items | Ask::Keys | Ask::Lookup(_) | Ask::Call(_) => {}
                }
            }
            let mut subject = self.show(&Type::Unknown(unknown.clone()), letters);
            if letters.round.contains(&unknown) {
                can.insert(0, format!("is {subject}"));
                subject = letters.letter(&unknown, false);
            }
            if !has.is_empty() {
                can.insert(0, format!("has {}", has.join(" and ")));
            }
            if !can.is_empty() {
                lines.push(format!("{subject} {}", can.join(", and ")));
            }
        }
        lines
    }

    /// `cheap: [A] => [A]`, and under it what `A` must have. It starts with the letters that the
    /// function itself uses, so the hints inside it can use the same ones.
    fn describe(&self, key: &Key, letters: &mut Letters) -> String {
        let Some(outcome) = self.table.get(key) else { return String::new() };
        let name = self.name_of(&key.callee).trim_matches('`').to_string();
        let mut text = if self.function(&key.callee).is_some() {
            format!("{name}: {}", self.show_function(&key.arguments, outcome, letters))
        } else {
            format!("{name}: {}", self.show(&outcome.gives, letters))
        };
        for (at, line) in self.asked(letters).into_iter().enumerate() {
            text.push_str(if at == 0 { "\n  where " } else { "\n        " });
            text.push_str(&line);
        }
        text
    }

    /// Everything that can be shown inside a file.
    pub(super) fn inserts(&self, module: usize) -> Vec<Insert> {
        let mut inserts = Vec::new();
        for (key, Span { start, end }) in self.own_keys(module) {
            let mut letters = Letters::default();
            let text = self.describe(&key, &mut letters);
            for (at, hint) in self.hints_in(&key) {
                if let Some(text) = self.hint_text(&hint, &mut letters) {
                    inserts.push(Insert { at, text, from: start, own_line: false });
                }
            }
            if !text.is_empty() {
                inserts.push(Insert { at: end, text, from: start, own_line: true });
            }
        }
        inserts.sort_by_key(|insert| (insert.at, insert.own_line));
        inserts
    }

    /// The hints of a function, also those in the functions that are written inside it.
    fn hints_in(&self, own: &Key) -> Hints {
        let mut hints = Hints::new();
        let mut seen = std::collections::HashSet::from([own]);
        let mut queue = vec![own];
        while let Some(key) = queue.pop() {
            let Some(work) = self.done.get(key) else { continue };
            let inside = match &key.callee {
                Callee::Closure { module, id, .. } => {
                    self.closures.get(&(*module, *id)).is_some_and(|closure| closure.home == own.callee)
                }
                _ => key == own,
            };
            if inside {
                for (at, hint) in &work.hints {
                    let all =
                        hints.entry(*at).or_insert_with(|| Hint { known: hint.known, ..Hint::default() });
                    all.types.extend(hint.types.iter().cloned());
                    all.fails.extend(hint.fails.iter().cloned());
                    all.outside.extend(hint.outside.iter().cloned());
                }
            }
            for (called, _) in &work.calls {
                if seen.insert(called) {
                    queue.push(called);
                }
            }
        }
        hints
    }

    fn hint_text(&self, hint: &Hint, letters: &mut Letters) -> Option<String> {
        let mut types: Vec<String> = Vec::new();
        let mut known: Vec<Type> = Vec::new();
        for ty in &hint.types {
            let ty = self.settled(ty);
            // A function that is written here says all that there is to say.
            if let Type::Function(codes) = &ty
                && codes.iter().any(|code| !matches!(code, Code::Signature(..)))
            {
                continue;
            }
            if !known.contains(&ty) && ty != Type::Never {
                let text = self.show_short(&ty, letters);
                if !types.contains(&text) {
                    types.push(text);
                }
                known.push(ty);
            }
        }
        if types.len() > 1 {
            types.retain(|ty| ty != "()");
            if types.iter().any(|ty| ty == "Number") {
                types.retain(|ty| ty != "Int");
            }
        }
        let mut text = match types.is_empty() {
            true if hint.types.iter().any(|ty| self.settled(ty) != Type::Never) => String::new(),
            true => "never".to_string(),
            false => types.join(" | "),
        };
        let failures = self.failures(&hint.fails, letters);
        let effects = self.effects(&hint.outside);
        if failures.is_none() && effects.is_none() {
            if hint.known {
                return None;
            }
        } else if text.is_empty() {
            text.push_str("a function");
        }
        // The same as in the type of a function.
        text.extend(failures.map(|reasons| format!(" ? {reasons}")));
        text.extend(effects.map(|outside| format!(" ! {outside}")));
        (!text.is_empty()).then(|| format!(": {text}"))
    }
}

/// A type in brackets, if one of these marks stands in it outside of its own brackets. A function or
/// a map needs that next to a `|`, and a function also before another `=>` or after a `->`.
fn closed(text: String, marks: &[&str]) -> String {
    let mut depth = 0;
    for (at, letter) in text.char_indices() {
        match letter {
            '(' | '[' => depth += 1,
            ')' | ']' => depth -= 1,
            _ if depth == 0 && marks.iter().any(|mark| text[at..].starts_with(mark)) => {
                return format!("({text})");
            }
            _ => {}
        }
    }
    text
}
