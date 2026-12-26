//! Errors: what is wrong, where the mistake is likely made, and which call led there.

use std::collections::{HashMap, HashSet, VecDeque};

use super::origin::Place;
use super::show::Letters;
use super::types::{Effects, Failures, Type};
use super::{Checker, Key};
use crate::diagnostic::{Diagnostic, Span, position};
use crate::program::{Note, Problem};

/// A piece of a message. Types are shown when all of them are known.
#[derive(Clone, Debug, PartialEq, Eq)]
pub(super) enum Piece {
    Text(String),
    Type(Type),
    /// ` with `string``, or ` without a reason`
    Failures(Failures),
    /// `: net`
    Effects(Effects),
}

pub(super) type Message = Vec<Piece>;

impl From<&str> for Piece {
    fn from(text: &str) -> Piece {
        Piece::Text(text.to_string())
    }
}

impl From<String> for Piece {
    fn from(text: String) -> Piece {
        Piece::Text(text)
    }
}

impl From<&Type> for Piece {
    fn from(ty: &Type) -> Piece {
        Piece::Type(ty.clone())
    }
}

impl From<&Failures> for Piece {
    fn from(fails: &Failures) -> Piece {
        Piece::Failures(fails.clone())
    }
}

impl From<&Effects> for Piece {
    fn from(outside: &Effects) -> Piece {
        Piece::Effects(outside.clone())
    }
}

/// Puts a message together from texts and types.
macro_rules! say {
    ($($piece:expr),+ $(,)?) => {
        vec![$($crate::checker::report::Piece::from($piece)),+]
    };
}
pub(super) use say;

/// An error in one function, for the types that it was worked out with.
#[derive(Clone, Debug)]
pub(super) struct Fault {
    pub span: Span,
    pub message: Message,
    pub help: Option<&'static str>,
    /// The expression whose type is wrong, and which part of its type.
    pub about: Option<(Span, Type)>,
}

impl Checker<'_> {
    pub(super) fn fault(&mut self, span: Span, message: Message) {
        self.frame_mut().work.faults.push(Fault { span, message, help: None, about: None });
    }

    pub(super) fn fault_with(&mut self, span: Span, message: Message, help: &'static str) {
        self.frame_mut().work.faults.push(Fault { span, message, help: Some(help), about: None });
    }

    /// Says which value the last error is about, so that the error can show where that was made.
    pub(super) fn about(&mut self, span: Span, ty: &Type) {
        let ty = self.settled(ty);
        if let Some(fault) = self.frame_mut().work.faults.last_mut() {
            fault.about = Some((span, ty));
        }
    }

    /// Something that isn't needed is only an error if no call ever needs it.
    pub(super) fn needless(&mut self, span: Span, needless: bool, message: &'static str) {
        let work = &mut self.frame_mut().work;
        if needless {
            work.needless.push((span, message));
        } else {
            work.needed.push((span, message));
        }
    }

    /// All errors, in the order of the files and their lines. `roots` are the places where the work
    /// started.
    pub(super) fn problems(&self, roots: &[Key]) -> Vec<Problem> {
        let broken = self.broken();
        let mut seen: HashSet<(usize, usize, usize, String)> = HashSet::new();
        let mut found: Vec<((usize, usize), Problem)> = Vec::new();
        for root in roots {
            for chain in self.chains(root) {
                let (last, _) = chain.last().expect("it has at least the root");
                for fault in &self.done[last].faults {
                    let module = self.module_of(&last.callee);
                    let mut letters = Letters::default();
                    let text = self.message(&fault.message, &mut letters);
                    if !seen.insert((module, fault.span.start, fault.span.end, text.clone())) {
                        continue;
                    }
                    let (place, problem) = self.problem(&chain, fault, text, &broken, &mut letters);
                    // Two ways to the same mistake of the caller are one error.
                    let same = |(at, other): &((usize, usize), Problem)| {
                        *at == place && other.diagnostic.span == problem.diagnostic.span
                    };
                    if chain.len() == 1 || !found.iter().any(same) {
                        found.push((place, problem));
                    }
                }
            }
        }

        let mut needed: HashSet<(usize, Span, &str)> = HashSet::new();
        let mut needless: Vec<(usize, Span, &str)> = Vec::new();
        for (key, work) in &self.done {
            let module = self.module_of(&key.callee);
            needed.extend(work.needed.iter().map(|(span, message)| (module, *span, *message)));
            needless.extend(work.needless.iter().map(|(span, message)| (module, *span, *message)));
        }
        // After a mistake it isn't known whether something fails.
        let mut unclear: HashSet<(usize, Span)> = HashSet::new();
        for (key, work) in &self.done {
            let calls = work.calls.iter().filter(|(called, _)| broken.contains(called));
            unclear.extend(calls.map(|(_, span)| (self.module_of(&key.callee), *span)));
        }
        needless.retain(|(module, span, _)| {
            !unclear.iter().any(|(at, call)| at == module && span.start <= call.start && call.end <= span.end)
        });
        needless.sort_by_key(|(module, span, message)| (*module, span.start, span.end, *message));
        needless.dedup();
        for (module, span, message) in needless {
            if !needed.contains(&(module, span, message)) && !self.is_library(module) {
                let problem = self.problem_at(module, Diagnostic::new(span, message), Vec::new());
                found.push(((module, span.start), problem));
            }
        }
        found.sort_by_key(|(place, _)| *place);
        found.into_iter().map(|(_, problem)| problem).collect()
    }

    /// The shortest way from a root to everything it calls, as functions with the place of the call
    /// that led to them.
    fn chains(&self, root: &Key) -> Vec<Vec<(Key, Span)>> {
        let mut chains = Vec::new();
        let mut from: HashMap<&Key, (&Key, Span)> = HashMap::new();
        let mut queue = VecDeque::from([root]);
        let mut seen = HashSet::from([root]);
        while let Some(key) = queue.pop_front() {
            let Some(work) = self.done.get(key) else { continue };
            if !work.faults.is_empty() {
                let mut chain = Vec::new();
                let mut at = key;
                while let Some((caller, span)) = from.get(at) {
                    chain.push((at.clone(), *span));
                    at = caller;
                }
                chain.push((root.clone(), Span::new(0, 0)));
                chain.reverse();
                chains.push(chain);
            }
            for (called, span) in &work.calls {
                if seen.insert(called) {
                    from.insert(called, (key, *span));
                    queue.push_back(called);
                }
            }
        }
        chains
    }

    /// Everything that has an error in it, or calls something that has one.
    fn broken(&self) -> HashSet<&Key> {
        let mut broken: HashSet<&Key> =
            self.done.iter().filter(|(_, work)| !work.faults.is_empty()).map(|(key, _)| key).collect();
        loop {
            let before = broken.len();
            for (key, work) in &self.done {
                if work.calls.iter().any(|(called, _)| broken.contains(called)) {
                    broken.insert(key);
                }
            }
            if broken.len() == before {
                return broken;
            }
        }
    }

    /// Finds out who is likely to blame. If a function works for another call, the mistake is in this
    /// call. Otherwise it is in the function.
    fn problem(
        &self,
        chain: &[(Key, Span)],
        fault: &Fault,
        text: String,
        broken: &HashSet<&Key>,
        letters: &mut Letters,
    ) -> ((usize, usize), Problem) {
        let last = chain.len() - 1;
        let mut level = last;
        while level > 0 {
            let key = &chain[level].0;
            let works = self.done.keys().any(|other| {
                other.callee.same_code(&key.callee)
                    && other != key
                    && !broken.contains(other)
                    && !other.arguments.iter().any(|ty| self.has_unknown(ty))
            });
            if !works && !self.is_library(self.module_of(&key.callee)) {
                break;
            }
            level -= 1;
        }
        let module = |level: usize| self.module_of(&chain[level].0.callee);
        let mut notes = Vec::new();
        let (span, message) = if level == last {
            (fault.span, text)
        } else {
            let (key, span) = &chain[level + 1];
            if !self.is_library(module(last)) {
                notes.push(self.note(module(last), fault.span, "it goes wrong here"));
            }
            let arguments: Vec<String> =
                key.arguments.iter().map(|ty| self.quoted_with(ty, letters)).collect();
            let with =
                if arguments.is_empty() { String::new() } else { format!(" with {}", arguments.join(", ")) };
            (*span, format!("{} doesn't work{with}: {text}", self.name_of(&key.callee)))
        };
        if let Some((place, ty)) = self.made_at(chain, level, fault) {
            let from = self.module_of(&place.key.callee);
            let line = |module: usize, span: Span| {
                (module, position(&self.program.modules[module].source.text, span.start).0)
            };
            let shown = line(module(level), span);
            if line(from, place.expr.span) != shown
                && line(from, place.expr.span) != line(module(last), fault.span)
            {
                let message = format!("the {} is made here", self.quoted_with(&ty, letters));
                notes.push(self.note(from, place.expr.span, &message));
            }
        }
        for at in (1..=level).rev() {
            if !self.is_library(module(at - 1)) {
                notes.push(self.note(module(at - 1), chain[at].1, "because of this call"));
            }
        }
        // A function that calls itself says the same thing again and again.
        let mut shown = HashSet::from([(module(level), span)]);
        notes.retain(|(module, note)| shown.insert((*module, note.span)));
        let mut notes: Vec<Note> = notes.into_iter().map(|(_, note)| note).collect();
        notes.truncate(3);
        let mut diagnostic = Diagnostic::new(span, message);
        if let Some(help) = fault.help
            && level == last
        {
            diagnostic = diagnostic.help(help);
        }
        ((module(level), span.start), self.problem_at(module(level), diagnostic, notes))
    }

    /// Where the value was made that an error is about.
    fn made_at(&self, chain: &[(Key, Span)], level: usize, fault: &Fault) -> Option<(Place<'_>, Type)> {
        let (span, bad) = fault.about.as_ref()?;
        if level + 1 == chain.len() {
            return Some((self.origin(&chain[level].0, *span, bad)?, bad.clone()));
        }
        let (called, call) = &chain[level + 1];
        self.origin_of_sent(&chain[level].0, *call, called, bad)
    }

    pub(super) fn problem_at(&self, module: usize, diagnostic: Diagnostic, notes: Vec<Note>) -> Problem {
        let source = self.program.modules[module].source;
        Problem { path: source.path.as_str().into(), text: source.text.as_str().into(), diagnostic, notes }
    }

    fn note(&self, module: usize, span: Span, message: &str) -> (usize, Note) {
        let source = self.program.modules[module].source;
        let (path, text) = (source.path.clone(), source.text.clone());
        (module, Note { path, text, span, message: message.to_string() })
    }

    pub(super) fn is_library(&self, module: usize) -> bool {
        self.program.modules[module].source.is_library
    }

    fn message(&self, message: &Message, letters: &mut Letters) -> String {
        let mut text = String::new();
        for piece in message {
            match piece {
                Piece::Text(plain) => text.push_str(plain),
                Piece::Type(ty) => text.push_str(&self.quoted_with(ty, letters)),
                Piece::Failures(fails) => text.push_str(&self.failing(fails, letters)),
                Piece::Effects(outside) => {
                    text.push_str(&format!(" ({})", self.effects(outside).unwrap_or_default()));
                }
            }
        }
        text
    }

    /// ` with `string`` or ` without a reason`
    fn failing(&self, fails: &Failures, letters: &mut Letters) -> String {
        match self.failures(fails, letters).as_deref() {
            None => String::new(),
            Some("()") => " without a reason".to_string(),
            Some(reasons) => format!(" with `{reasons}`"),
        }
    }
}
