//! Patterns: what they say about a value, what their names get, and which values are left.

use std::collections::BTreeSet;
use std::rc::Rc;

use super::Checker;
use super::report::say;
use super::types::{Ask, Failures, Reason, Slot, Type, Unknown};
use crate::ast::{Arm, Choice, ListPattern, Pattern, PatternKind};
use crate::diagnostic::Span;
use crate::number::Number;
use crate::program::{Meaning, VariantId};

/// The patterns for one value after another. An arm that is only `else` has none.
type Line<'p> = Vec<Option<&'p Pattern>>;

/// One kind of value that patterns can tell apart.
struct Kind {
    /// The part of the type that it belongs to.
    part: Type,
    test: Test,
    /// The types of what it holds.
    holds: Vec<Type>,
}

#[derive(Clone, PartialEq)]
enum Test {
    Variant(VariantId),
    /// A list with this many items. The last one stands for all longer lists.
    Length(usize, bool),
    /// A map with other keys than 0, 1, 2 and so on, which no `[..]` takes.
    OtherKeys,
    Written(String),
    Whole,
    /// Everything else, and whether something of the type has been written out.
    Other(bool),
}

/// Which values have to fit one of the patterns.
#[derive(Clone, Copy, PartialEq)]
enum Look {
    All,
    /// All, but there is also an arm for what is left.
    AllWithRest,
    /// Some value, because the rest goes somewhere else.
    One,
}

impl<'p> Checker<'p> {
    /// Works out arms for the values that come in. `failing` is there if some arm takes failures.
    pub(super) fn arms(
        &mut self,
        span: Span,
        arms: &'p [Arm],
        types: &[Type],
        failing: Option<&Failures>,
        env: &mut Vec<Slot>,
        whole_function: bool,
    ) -> (Type, Failures) {
        let mut lines: Vec<(&'p Arm, Line<'p>)> = Vec::new();
        for arm in arms {
            if arm.choices.is_empty() {
                lines.push((arm, vec![None; types.len()]));
            }
            for choice in &arm.choices {
                if let Choice::Value(patterns) = choice {
                    lines.push((arm, patterns.iter().map(Some).collect()));
                }
            }
        }
        let rest = lines.iter().any(|(_, line)| line.iter().all(|pattern| takes_all(*pattern)));
        for (at, ty) in types.iter().enumerate() {
            let column: Vec<&'p Pattern> = lines.iter().filter_map(|(_, line)| line[at]).collect();
            self.look_at_patterns(&column, ty, rest);
        }
        if !lines.is_empty() {
            self.values_covered(span, &lines, types);
        }
        let mut leaves = Failures::new();
        if let Some(failing) = failing {
            self.failures_covered(span, arms, failing);
        }

        let names = env.len();
        let mut gives = Vec::new();
        for arm in arms {
            let mut found: Option<Vec<Slot>> = None;
            let mut choices: Vec<Option<&'p Choice>> = arm.choices.iter().map(Some).collect();
            if choices.is_empty() {
                choices.push(None);
            }
            for choice in choices {
                let fits = match choice {
                    None | Some(Choice::AnyFailure(_)) => true,
                    Some(Choice::Value(patterns)) => {
                        let mut fits = true;
                        for (at, pattern) in patterns.iter().enumerate() {
                            let others: Option<Vec<Line<'p>>> =
                                (arm.is_else && types.len() == 1).then(|| {
                                    let others = lines.iter().filter(|(other, _)| !std::ptr::eq(*other, arm));
                                    others.map(|(_, line)| vec![line[at]]).collect()
                                });
                            fits &= self.pattern(pattern, &types[at], env, others.as_deref(), whole_function);
                        }
                        fits
                    }
                    Some(Choice::Failure(patterns)) => {
                        let left =
                            failing.map_or(Failures::new(), |fails| self.failures_left(arm, arms, fails));
                        let reasons: Vec<Type> = left
                            .into_iter()
                            .map(|reason| match reason {
                                Reason::Plain => Type::nothing(),
                                Reason::Type(ty) => ty,
                                Reason::Open(Some(unknown)) => {
                                    Type::Unknown(Rc::new(Unknown::Reason(unknown)))
                                }
                                Reason::Open(None) => Type::Any,
                            })
                            .collect();
                        let reason = self.join(reasons);
                        self.pattern(&patterns[0], &reason, env, None, false);
                        true
                    }
                };
                let new = env.split_off(names);
                if !fits {
                    continue;
                }
                found = Some(match found {
                    None => new,
                    Some(old) => old
                        .into_iter()
                        .zip(new)
                        .map(|(a, b)| Slot { ty: self.join([a.ty, b.ty]), sent: a.sent })
                        .collect(),
                });
            }
            // No part of the type fits this arm, so it doesn't matter for this call.
            let Some(found) = found else { continue };
            env.extend(found);
            let (ty, fails) = self.body(&arm.body, env);
            env.truncate(names);
            gives.push(ty);
            if whole_function {
                self.answered(arm.body.steps.last().map_or(arm.span, super::expressions::step_span), &fails);
            }
            leaves.extend(fails);
        }
        (self.join(gives), leaves)
    }

    fn values_covered(&mut self, span: Span, lines: &[(&'p Arm, Line<'p>)], types: &[Type]) {
        let all: Vec<Line<'p>> = lines.iter().map(|(_, line)| line.clone()).collect();
        if let Some(missing) = self.missing(&all, types) {
            self.fault(span, say!("no arm takes ", missing.join(" and ")));
        }
        if types.iter().any(|ty| self.has_any(ty)) {
            return;
        }
        let first: Vec<Line<'p>> =
            lines.iter().filter(|(arm, _)| !arm.is_else).map(|(_, line)| line.clone()).collect();
        for (at, (arm, line)) in lines.iter().enumerate() {
            if arm.is_else {
                let nothing_left = !first.is_empty() && self.missing(&first, types).is_none();
                self.needless(arm.span, nothing_left, "the other arms leave nothing for this `else`");
                if nothing_left {
                    continue;
                }
            }
            // Arms with `else` only get what the arms without it leave.
            let taken = if arm.is_else { &first[..] } else { &[] };
            for (other, before) in &lines[..at] {
                if other.is_else == arm.is_else
                    && self.both_take([before.clone(), line.clone()], taken, types)
                {
                    self.fault(arm.span, say!("this arm takes a value that another arm takes too"));
                    break;
                }
            }
        }
    }

    // --- failures

    fn failure_patterns(arms: &'p [Arm]) -> impl Iterator<Item = (&'p Arm, &'p Pattern)> {
        arms.iter().flat_map(|arm| {
            arm.choices.iter().filter_map(move |choice| match choice {
                Choice::Failure(patterns) => Some((arm, &patterns[0])),
                _ => None,
            })
        })
    }

    /// The failures that reach an arm: with `else` only those that the others leave.
    fn failures_left(&mut self, arm: &'p Arm, arms: &'p [Arm], fails: &Failures) -> Failures {
        if !arm.is_else {
            return fails.clone();
        }
        let others: Vec<&'p Pattern> =
            Self::failure_patterns(arms).filter(|(a, _)| !std::ptr::eq(*a, arm)).map(|(_, p)| p).collect();
        self.not_taken(&others, fails)
    }

    /// The failures that these patterns don't take completely.
    fn not_taken(&mut self, patterns: &[&'p Pattern], fails: &Failures) -> Failures {
        if patterns.iter().any(|pattern| takes_all(Some(pattern))) {
            return Failures::new();
        }
        let mut left = Failures::new();
        for reason in fails {
            let stays = match reason {
                Reason::Type(ty) => {
                    let lines = self.lines_for(patterns, ty);
                    self.has_any(ty) || self.missing(&lines, std::slice::from_ref(ty)).is_some()
                }
                _ => true,
            };
            if stays {
                left.insert(reason.clone());
            }
        }
        left
    }

    fn lines_for(&mut self, patterns: &[&'p Pattern], reason: &Type) -> Vec<Line<'p>> {
        let mut lines = Vec::new();
        for pattern in patterns {
            if self.may_take(pattern, reason) {
                lines.push(vec![Some(*pattern)]);
            }
        }
        lines
    }

    fn may_take(&mut self, pattern: &'p Pattern, reason: &Type) -> bool {
        self.type_of_pattern(pattern).is_none_or(|ty| self.meets(&ty, reason))
    }

    fn failures_covered(&mut self, span: Span, arms: &'p [Arm], fails: &Failures) {
        let patterns: Vec<(&'p Arm, &'p Pattern)> = Self::failure_patterns(arms).collect();
        let reasons: Vec<Type> = fails
            .iter()
            .filter_map(|reason| if let Reason::Type(ty) = reason { Some(ty.clone()) } else { None })
            .collect();
        let open = fails.iter().any(|reason| matches!(reason, Reason::Open(_)));
        for (_, pattern) in &patterns {
            if !takes_all(Some(pattern)) {
                let comes = open || reasons.iter().any(|ty| self.may_take(pattern, ty));
                self.needless(pattern.span, !comes, "this failure never comes");
            }
        }
        self.failures_shared(arms, fails);
        let all: Vec<&'p Pattern> = patterns.iter().map(|(_, pattern)| *pattern).collect();
        for arm in arms.iter().filter(|arm| arm.is_else && takes_failures(arm)) {
            let mut others = patterns.iter().filter(|(other, _)| !std::ptr::eq(*other, arm));
            let nothing_left = others.next().is_some()
                && !fails.is_empty()
                && self.failures_left(arm, arms, fails).is_empty();
            self.needless(arm.span, nothing_left, "the other arms leave nothing for this `else`");
        }
        for arm in arms {
            if arm.choices.iter().any(|choice| matches!(choice, Choice::AnyFailure(_))) {
                return;
            }
        }
        // In `x or Down => ..`, nobody would look for more arms.
        let who = if matches!(arms, [arm] if arm.span == span) { "nothing" } else { "no arm" };
        if fails.contains(&Reason::Plain) && !all.iter().any(|pattern| takes_all(Some(pattern))) {
            self.fault(span, say!(who, " takes `? ()`"));
        }
        for ty in &reasons {
            let lines = self.lines_for(&all, ty);
            if let Some(missing) = self.missing(&lines, std::slice::from_ref(ty)) {
                self.fault(span, say!(who, " takes the failure ", missing.join(", ")));
            }
        }
    }

    /// Finds arms that take the same failure.
    fn failures_shared(&mut self, arms: &'p [Arm], fails: &Failures) {
        // `?` has no pattern.
        let choices: Vec<(&'p Arm, Option<&'p Pattern>)> = arms
            .iter()
            .flat_map(|arm| {
                arm.choices.iter().filter_map(move |choice| match choice {
                    Choice::Failure(patterns) => Some((arm, Some(&patterns[0]))),
                    Choice::AnyFailure(_) => Some((arm, None)),
                    Choice::Value(_) => None,
                })
            })
            .collect();
        let first: Vec<Option<&'p Pattern>> =
            choices.iter().filter(|(arm, _)| !arm.is_else).map(|(_, pattern)| *pattern).collect();
        for (at, (arm, pattern)) in choices.iter().enumerate() {
            // Arms with `else` only get what the arms without it leave.
            let taken = if arm.is_else { &first[..] } else { &[] };
            for (other, before) in &choices[..at] {
                if other.is_else == arm.is_else && self.failure_shared([*before, *pattern], taken, fails) {
                    self.fault(arm.span, say!("this arm takes a failure that another arm takes too"));
                }
            }
        }
    }

    /// Whether one of these failures fits both patterns, and none of those in `taken`.
    fn failure_shared(
        &mut self,
        both: [Option<&'p Pattern>; 2],
        taken: &[Option<&'p Pattern>],
        fails: &Failures,
    ) -> bool {
        if taken.iter().any(|pattern| takes_all(*pattern)) {
            return false;
        }
        if both.iter().all(|pattern| takes_all(*pattern)) {
            return true;
        }
        fails.iter().any(|reason| {
            let Reason::Type(ty) = reason else { return false };
            if both.iter().flatten().any(|pattern| !self.may_take(pattern, ty)) {
                return false;
            }
            let taken: Vec<Line<'p>> = taken
                .iter()
                .filter(|pattern| pattern.is_none_or(|pattern| self.may_take(pattern, ty)))
                .map(|pattern| vec![*pattern])
                .collect();
            self.both_take(both.map(|pattern| vec![pattern]), &taken, std::slice::from_ref(ty))
        })
    }

    // --- one pattern

    /// The type that a pattern asks for, if it isn't just a name.
    fn type_of_pattern(&mut self, pattern: &'p Pattern) -> Option<Type> {
        let module = self.frame().module;
        match &pattern.kind {
            PatternKind::Any { ty } | PatternKind::Name { ty, .. } => {
                ty.as_ref().map(|ty| self.written(module, ty, None))
            }
            PatternKind::Number(_) => Some(Type::Number),
            PatternKind::Text(_) => Some(Type::Text),
            PatternKind::Variant { .. } => {
                Some(self.variant_of(pattern).map_or(Type::Never, |id| Type::Named(self.owner[id.0])))
            }
            PatternKind::List(_) => Some(Type::list(Type::Any)),
        }
    }

    fn variant_of(&self, pattern: &Pattern) -> Option<VariantId> {
        let PatternKind::Variant { name, .. } = &pattern.kind else { return None };
        match self.program.constructor(self.frame().module, name) {
            Some(Meaning::Variant(id)) => Some(id),
            _ => None,
        }
    }

    /// What a pattern says about a value that doesn't have to fit it.
    pub(super) fn look_at_pattern(&mut self, pattern: &'p Pattern, ty: &Type) {
        self.look_at(&[pattern], ty, Look::One);
    }

    /// What the patterns in one place say about the value there. `rest` is whether an arm takes
    /// everything that is left.
    fn look_at_patterns(&mut self, patterns: &[&'p Pattern], ty: &Type, rest: bool) {
        self.look_at(patterns, ty, if rest { Look::AllWithRest } else { Look::All });
    }

    fn look_at(&mut self, patterns: &[&'p Pattern], ty: &Type, look: Look) {
        let mut wanted = Vec::new();
        let mut names_type = false;
        for pattern in patterns {
            if let Some(ty) = self.type_of_pattern(pattern) {
                names_type |= matches!(pattern.kind, PatternKind::Any { .. } | PatternKind::Name { .. });
                wanted.push(ty);
            }
        }
        if wanted.is_empty() || names_type && look == Look::AllWithRest {
            return;
        }
        // With `n: Int`, the value can be anything else too.
        let settles = !(names_type && look == Look::One);
        let whole = self.join(wanted.clone());
        for part in self.parts(ty) {
            if let Type::Unknown(unknown) = &part
                && settles
            {
                if matches!(whole, Type::List(_)) {
                    self.ask(unknown, Ask::Items);
                } else {
                    self.settle(unknown, &whole);
                }
            }
        }
        let mut others = Vec::new();
        for part in self.parts(ty) {
            if part == Type::Never {
                continue;
            }
            let fits = part.is_open()
                || wanted.iter().any(|ty| {
                    if *ty == Type::list(Type::Any) {
                        return self.is_listed(&part);
                    }
                    self.fits(&part, ty, false)
                        || self.parts(ty).contains(&part)
                        || part == Type::Number && *ty == Type::Int
                });
            if !fits {
                others.push(part);
            } else if look == Look::One {
                return;
            }
        }
        for part in others {
            self.fault(patterns[0].span, say!("no pattern here is for ", &part));
        }
    }

    /// Whether `[..]` can take values of this type.
    fn is_listed(&mut self, ty: &Type) -> bool {
        match self.base(ty) {
            Type::List(_) | Type::Map(_) => true,
            other => {
                self.record(&other).is_some_and(|record| record.fields.is_empty() && record.open.is_some())
            }
        }
    }

    /// Adds the names of a pattern, from left to right. Gives whether some value of the type fits.
    /// `others` are the arms next to an `else`, whose values never get here.
    pub(super) fn pattern(
        &mut self,
        pattern: &'p Pattern,
        ty: &Type,
        env: &mut Vec<Slot>,
        others: Option<&[Line<'p>]>,
        sent: bool,
    ) -> bool {
        match &pattern.kind {
            PatternKind::Any { ty: None } => true,
            PatternKind::Any { ty: Some(_) } | PatternKind::Name { .. } => {
                let mut ty = self.settled(ty);
                let mut fits = true;
                if let Some(wanted) = self.type_of_pattern(pattern) {
                    if ty.is_open() {
                        ty = wanted;
                    } else if !self.fits(&ty, &wanted, false) {
                        let mut taken = Vec::new();
                        let wanted_parts = self.parts(&wanted);
                        for part in self.parts(&ty) {
                            if part == Type::Any {
                                taken.push(wanted.clone());
                            } else if self.fits(&part, &wanted, false) {
                                taken.push(part);
                            } else if part == Type::Number && wanted_parts.contains(&Type::Int) {
                                taken.push(Type::Int);
                            }
                        }
                        fits = !taken.is_empty();
                        ty = self.join(taken);
                    }
                } else if let Some(others) = others {
                    let parts = self.parts(&ty);
                    let mut left = Vec::new();
                    for part in &parts {
                        if self.has_any(part) || self.missing(others, std::slice::from_ref(part)).is_some() {
                            left.push(part.clone());
                        }
                    }
                    if !left.is_empty() && left.len() < parts.len() {
                        ty = self.join(left);
                    }
                }
                if let PatternKind::Name { name, .. } = &pattern.kind {
                    if fits {
                        self.hint_name(name, &ty);
                    }
                    env.push(Slot { ty, sent });
                }
                fits
            }
            PatternKind::Number(_) | PatternKind::Text(_) => {
                let ty = self.settled(ty);
                let wanted = self.type_of_pattern(pattern).expect("it is written out");
                ty.is_open() || self.meets(&ty, &wanted)
            }
            PatternKind::Variant { name, holds } => {
                let ty = self.settled(ty);
                let Some(id) = self.variant_of(pattern) else { return true };
                let info = &self.program.variants[id.0];
                let fits = ty.is_open() || self.meets(&ty, &Type::Named(self.owner[id.0]));
                match (holds, info.holds) {
                    (Some(inside), Some(held)) => {
                        let held = self.written(info.module, held, None);
                        self.look_at_pattern(inside, &held);
                        self.pattern(inside, &held, env, None, false);
                    }
                    (Some(_), None) => {
                        self.fault(pattern.span, say!("`", name.name.name.as_str(), "` holds nothing"));
                    }
                    (None, Some(_)) => {
                        let name = name.name.name.as_str();
                        let message = say!("`", name, "` holds a value, so write `", name, " -> _`");
                        self.fault(pattern.span, message);
                    }
                    (None, None) => {}
                }
                fits
            }
            PatternKind::List(parts) => {
                let mut items = Vec::new();
                let mut fits = self.settled(ty) == Type::Never;
                for part in self.parts(ty) {
                    if part.is_open() || self.is_listed(&part) {
                        fits = true;
                        items.push(self.items(pattern.span, &part).1);
                    }
                }
                let item = self.join(items);
                for part in parts {
                    match part {
                        ListPattern::One(inside) => {
                            if fits {
                                self.look_at_pattern(inside, &item);
                            }
                            self.pattern(inside, &item, env, None, false);
                        }
                        ListPattern::Rest(_, Some(name)) => {
                            let rest = Type::list(item.clone());
                            self.hint_name(name, &rest);
                            env.push(Slot { ty: rest, sent: false });
                        }
                        ListPattern::Rest(_, None) => {}
                    }
                }
                fits
            }
        }
    }

    /// Whether every value of the type fits the pattern.
    pub(super) fn always_fits(&mut self, pattern: &'p Pattern, ty: &Type) -> bool {
        self.missing(&[vec![Some(pattern)]], std::slice::from_ref(ty)).is_none()
    }

    // --- which values are left

    /// The kinds of value of a type, as far as these patterns can tell them apart.
    fn kinds(&mut self, patterns: &[Option<&'p Pattern>], ty: &Type) -> Vec<Kind> {
        let written = |number: bool| -> BTreeSet<String> {
            let one = |pattern: &Option<&'p Pattern>| match &pattern.as_ref()?.kind {
                PatternKind::Number(written) if number => Some(as_number(written)),
                PatternKind::Text(written) if !number => Some(written.clone()),
                _ => None,
            };
            patterns.iter().filter_map(one).collect()
        };
        let longest = patterns
            .iter()
            .filter_map(|pattern| match &pattern.as_ref()?.kind {
                PatternKind::List(parts) => Some(single(parts)),
                _ => None,
            })
            .max();
        let mut kinds = Vec::new();
        for part in self.parts(ty) {
            let kind = |test, holds| Kind { part: part.clone(), test, holds };
            if let Type::Variants(id) = part {
                for at in 0..self.program.variants.len() {
                    if self.owner[at] == id {
                        let info = &self.program.variants[at];
                        let holds = info.holds.map(|held| self.written(info.module, held, None));
                        kinds.push(kind(Test::Variant(VariantId(at)), holds.into_iter().collect()));
                    }
                }
                continue;
            }
            if let Some(longest) = longest
                && self.is_listed(&part)
            {
                let (key, item) = self.items(Span::new(0, 0), &part);
                let is_list = matches!(self.base(&part), Type::List(_));
                // A map is only a list if its keys are 0, 1, 2 and so on. An empty one always is.
                let lengths = if is_list || self.meets(&key, &Type::Int) { longest + 2 } else { 1 };
                for length in 0..lengths {
                    kinds.push(kind(Test::Length(length, length > longest), vec![item.clone(); length]));
                }
                // Keys that aren't known yet are known in every call.
                if !is_list && !matches!(self.settled(&key), Type::Unknown(_)) {
                    kinds.push(kind(Test::OtherKeys, Vec::new()));
                }
                continue;
            }
            match self.base(&part) {
                Type::Never => {}
                base @ (Type::Text | Type::Int | Type::Number | Type::SomeNumber) => {
                    let written = written(base != Type::Text);
                    let some = !written.is_empty();
                    kinds.extend(written.into_iter().map(|text| kind(Test::Written(text), Vec::new())));
                    if matches!(base, Type::Number | Type::SomeNumber) {
                        kinds.push(kind(Test::Whole, Vec::new()));
                    }
                    kinds.push(kind(Test::Other(some), Vec::new()));
                }
                _ => kinds.push(kind(Test::Other(false), Vec::new())),
            }
        }
        kinds
    }

    /// The patterns for what is inside, if the pattern takes this kind of value.
    fn inside_pattern(&mut self, pattern: Option<&'p Pattern>, kind: &Kind) -> Option<Line<'p>> {
        let all = || Some(vec![None; kind.holds.len()]);
        if takes_all(pattern) {
            return all();
        }
        let pattern = pattern?;
        match &pattern.kind {
            PatternKind::Any { .. } | PatternKind::Name { .. } => {
                let wanted = self.type_of_pattern(pattern)?;
                let part = if kind.test == Test::Whole { &Type::Int } else { &kind.part };
                // A number that isn't whole doesn't fit `n: Int`, whatever else is known about it.
                let broken = matches!(part, Type::SomeNumber) && kind.test == Test::Other(false);
                let part = if broken { &Type::Number } else { part };
                let whole = matches!(&kind.test, Test::Written(text) if !text.contains(['.', '/']));
                let is_number = matches!(kind.part, Type::Number | Type::SomeNumber);
                let part = if whole && is_number { &Type::Int } else { part };
                if part.is_open() || self.fits(part, &wanted, false) { all() } else { None }
            }
            _ if kind.part.is_open() => None,
            PatternKind::Number(written) => {
                let base = self.base(&kind.part);
                (base != Type::Text && kind.test == Test::Written(as_number(written))).then(Vec::new)
            }
            PatternKind::Text(written) => {
                let base = self.base(&kind.part);
                (base == Type::Text && kind.test == Test::Written(written.clone())).then(Vec::new)
            }
            PatternKind::Variant { holds, .. } => {
                let id = self.variant_of(pattern)?;
                (kind.test == Test::Variant(id)).then(|| vec![holds.as_deref(); kind.holds.len()])
            }
            PatternKind::List(parts) => {
                let Test::Length(length, _) = kind.test else { return None };
                let count = single(parts);
                if length != count && (count == parts.len() || length < count) {
                    return None;
                }
                let mut line = Vec::with_capacity(length);
                for part in parts {
                    match part {
                        ListPattern::One(pattern) => line.push(Some(pattern)),
                        ListPattern::Rest(..) => line.extend(vec![None; length - count]),
                    }
                }
                Some(line)
            }
        }
    }

    /// Values that no line takes, as they are shown in an error.
    fn missing(&mut self, lines: &[Line<'p>], types: &[Type]) -> Option<Vec<String>> {
        let Some((first, rest)) = types.split_first() else {
            return if lines.is_empty() { Some(Vec::new()) } else { None };
        };
        if lines.iter().all(|line| takes_all(line[0])) {
            // Nothing looks at this value. Looking into it may never end, if a type holds itself.
            let kind = self.kinds(&[], first).into_iter().next()?;
            let shown = self.shown_kind(&kind, &vec!["_".to_string(); kind.holds.len()]);
            let lines: Vec<Line<'p>> = lines.iter().map(|line| line[1..].to_vec()).collect();
            let mut missing = self.missing(&lines, rest)?;
            missing.insert(0, shown);
            return Some(missing);
        }
        let column: Vec<Option<&'p Pattern>> = lines.iter().map(|line| line[0]).collect();
        for kind in self.kinds(&column, first) {
            // Which patterns take an unknown value is only known in a call.
            if kind.part.is_open() && column.iter().any(|pattern| !takes_all(*pattern)) {
                continue;
            }
            let mut left = Vec::new();
            for line in lines {
                if let Some(mut inside) = self.inside_pattern(line[0], &kind) {
                    inside.extend(&line[1..]);
                    left.push(inside);
                }
            }
            let types: Vec<Type> = kind.holds.iter().chain(rest).cloned().collect();
            if let Some(mut missing) = self.missing(&left, &types) {
                let after = missing.split_off(kind.holds.len());
                let looked = left.iter().any(|line| line[..missing.len()].iter().any(|p| !takes_all(*p)));
                if !looked {
                    missing.fill("_".to_string());
                }
                let mut shown = vec![self.shown_kind(&kind, &missing)];
                shown.extend(after);
                return Some(shown);
            }
        }
        None
    }

    /// Whether some value fits both lines, and none of those in `taken`.
    fn both_take(&mut self, lines: [Line<'p>; 2], taken: &[Line<'p>], types: &[Type]) -> bool {
        let Some((first, rest)) = types.split_first() else { return taken.is_empty() };
        let column: Vec<Option<&'p Pattern>> = lines.iter().chain(taken).map(|line| line[0]).collect();
        if column.iter().all(|pattern| takes_all(*pattern)) {
            let taken: Vec<Line<'p>> = taken.iter().map(|line| line[1..].to_vec()).collect();
            return !self.kinds(&[], first).is_empty()
                && self.both_take(lines.map(|line| line[1..].to_vec()), &taken, rest);
        }
        for kind in self.kinds(&column, first) {
            // Which patterns take an unknown value is only known in a call.
            if kind.part.is_open() && taken.iter().any(|line| !takes_all(line[0])) {
                continue;
            }
            let inside = [0, 1].map(|at| {
                let mut inside = self.inside_pattern(lines[at][0], &kind)?;
                inside.extend(&lines[at][1..]);
                Some(inside)
            });
            let types: Vec<Type> = kind.holds.iter().chain(rest).cloned().collect();
            let [Some(a), Some(b)] = inside else { continue };
            let mut left = Vec::new();
            for line in taken {
                if let Some(mut inside) = self.inside_pattern(line[0], &kind) {
                    inside.extend(&line[1..]);
                    left.push(inside);
                }
            }
            if self.both_take([a, b], &left, &types) {
                return true;
            }
        }
        false
    }

    fn shown_kind(&mut self, kind: &Kind, inside: &[String]) -> String {
        match &kind.test {
            Test::Variant(id) => {
                let name = self.program.variants[id.0].name;
                match inside {
                    [] => format!("`{name}`"),
                    [inside] if inside != "_" => format!("`{name} -> _` with {inside} in it"),
                    _ => format!("`{name} -> _`"),
                }
            }
            Test::Length(0, _) => "an empty list".to_string(),
            Test::Length(1, false) => "a list with 1 item".to_string(),
            Test::Length(length, false) => format!("a list with {length} items"),
            Test::Length(length, true) => format!("a list with {length} or more items"),
            Test::OtherKeys => format!("{} that is no list", self.quoted(&kind.part)),
            Test::Written(text) if self.base(&kind.part) == Type::Text => format!("`\"{text}\"`"),
            Test::Written(text) => format!("`{text}`"),
            Test::Whole => "an `Int`".to_string(),
            Test::Other(some) => match self.base(&kind.part) {
                Type::Number | Type::SomeNumber => "a number that isn't whole".to_string(),
                _ if *some => format!("any other {}", self.quoted(&kind.part)),
                Type::Unknown(_) | Type::Any => "every value".to_string(),
                _ => self.quoted(&kind.part),
            },
        }
    }
}

/// Whether it fits every value: no pattern at all, `_`, or a name without a type.
pub(super) fn takes_all(pattern: Option<&Pattern>) -> bool {
    pattern.is_none_or(|pattern| {
        matches!(pattern.kind, PatternKind::Any { ty: None } | PatternKind::Name { ty: None, .. })
    })
}

/// How many items a list has to have to fit.
fn single(parts: &[ListPattern]) -> usize {
    parts.iter().filter(|part| matches!(part, ListPattern::One(_))).count()
}

/// `1.0` and `1` are the same number.
fn as_number(written: &str) -> String {
    Number::parse(written).map_or(written.to_string(), |number| number.to_string())
}

/// The name of an effect.
pub(super) fn effect(name: &str) -> super::types::Effect {
    super::types::Effect::Known(Rc::from(name))
}

fn takes_failures(arm: &Arm) -> bool {
    arm.choices.iter().any(|choice| !matches!(choice, Choice::Value(_)))
}
