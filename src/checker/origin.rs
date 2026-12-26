//! Finds where a value was made that turned out to be of the wrong type.
//!
//! A mistake often shows far from where it was made: a function gives a text instead of a number, and
//! the error is in the line that adds it up. From the line with the error, this goes back through
//! names, calls and branches to the expression that made the value.

use super::types::{Callee, Type};
use super::{Checker, Key, takes_values};
use crate::ast::{Body, Expr, ExprKind, Function, Otherwise, Outcome, Part, Step};
use crate::diagnostic::Span;
use crate::program::Meaning;

/// How many steps to go back at most.
const FARTHEST: usize = 40;

/// An expression in a function that was worked out for these types.
#[derive(Clone)]
pub(super) struct Place<'p> {
    pub key: Key,
    pub expr: &'p Expr,
}

impl<'p> Checker<'p> {
    /// Where the value at `span` was made, or the part of it that has the type `bad`.
    pub(super) fn origin(&self, key: &Key, span: Span, bad: &Type) -> Option<Place<'p>> {
        let mut place = Place { key: key.clone(), expr: self.expr_at(&key.callee, span)? };
        let mut bad = bad.clone();
        for _ in 0..FARTHEST {
            match self.step_back(&place, &bad) {
                Some((next, ty)) => (place, bad) = (next, ty),
                None => break,
            }
        }
        Some(place)
    }

    fn step_back(&self, place: &Place<'p>, bad: &Type) -> Option<(Place<'p>, Type)> {
        let here = |expr: &'p Expr| Place { key: place.key.clone(), expr };
        let same = |expr: &'p Expr| Some((here(expr), bad.clone()));
        match &place.expr.kind {
            ExprKind::Name(name) => same(self.value_of(&place.key.callee, name, place.expr.span)?),
            ExprKind::If { then, otherwise: Some(otherwise), .. } => {
                same(self.only_one(&place.key, [&**then].into_iter().chain(alternatives(otherwise)), bad)?)
            }
            ExprKind::Or(first, second) => same(self.only_one(&place.key, [&**first, &**second], bad)?),
            ExprKind::OrReason { value, function, .. } => {
                same(self.only_one(&place.key, [&**value].into_iter().chain(results(function)), bad)?)
            }
            ExprKind::Question(value) | ExprKind::Fits { value, .. } => same(value),
            ExprKind::Pipe { function, .. } => same(self.only_one(&place.key, results(function), bad)?),
            ExprKind::List(parts) => {
                let item = item_of(bad)?;
                let items = parts
                    .iter()
                    .filter_map(|part| if let Part::Value(value) = part { Some(value) } else { None });
                Some((here(self.only_one(&place.key, items, &item)?), item))
            }
            ExprKind::For { gives, otherwise, .. } => {
                let item = item_of(bad)?;
                let Some(otherwise) = otherwise else { return Some((here(given(gives)), item)) };
                let from = [given(gives)].into_iter().chain(alternatives(otherwise));
                Some((here(self.only_one(&place.key, from, &item)?), item))
            }
            ExprKind::Access { value, name } => {
                let record = Place { key: place.key.clone(), expr: value };
                let mut made = record;
                for _ in 0..FARTHEST {
                    let ty = self.done.get(&made.key)?.types.get(&made.expr.span)?.clone();
                    match self.step_back(&made, &ty) {
                        Some((next, _)) => made = next,
                        None => break,
                    }
                }
                let ExprKind::Record(parts) = &made.expr.kind else { return None };
                let field = parts.iter().find_map(|part| match part {
                    Part::Named { path, value } if path.len() == 1 && path[0].name == name.name => {
                        Some(value)
                    }
                    _ => None,
                })?;
                Some((Place { key: made.key, expr: field }, bad.clone()))
            }
            ExprKind::Call { .. } => {
                let work = self.done.get(&place.key)?;
                let mut calls = work.calls.iter().filter(|(key, span)| {
                    *span == place.expr.span
                        && self.table.get(key).is_some_and(|outcome| holds(&outcome.gives, bad))
                });
                let (called, _) = calls.next()?;
                if calls.any(|(other, _)| other != called) || self.is_library(self.module_of(&called.callee))
                {
                    return None;
                }
                let function = self.function(&called.callee)?;
                let expr = self.only_one(called, results(function), bad)?;
                Some((Place { key: called.clone(), expr }, bad.clone()))
            }
            _ => None,
        }
    }

    /// The only one of these that can have made the value.
    fn only_one(&self, key: &Key, from: impl IntoIterator<Item = &'p Expr>, bad: &Type) -> Option<&'p Expr> {
        let types = &self.done.get(key)?.types;
        let mut fitting = from
            .into_iter()
            .filter(|expr| types.get(&expr.span).is_some_and(|ty| holds(&self.settled(ty), bad)));
        let first = fitting.next()?;
        if fitting.next().is_some() { None } else { Some(first) }
    }

    fn expr_at(&self, callee: &Callee, span: Span) -> Option<&'p Expr> {
        let mut found = None;
        self.home_of(callee)?.each(&mut |expr| {
            if expr.span == span {
                found = Some(expr);
            }
        });
        found
    }

    /// The value or the function that this code is written in.
    fn home_of(&self, callee: &Callee) -> Option<&'p Expr> {
        match callee {
            Callee::Global { module, value } => Some(self.program.modules[*module].values[*value].value),
            Callee::Method { ty, method } => Some(self.program.types[*ty].methods[*method].value),
            Callee::Closure { module, id, .. } => self.home_of(&self.closures[&(*module, *id)].home),
            Callee::Promises { .. } => None,
        }
    }

    /// What a name was given in the lines before this place, if it isn't something the function takes.
    fn value_of(&self, callee: &Callee, name: &str, before: Span) -> Option<&'p Expr> {
        let expr = self.expr_at(callee, before)?;
        if !matches!(self.program.modules[self.module_of(callee)].meaning(expr.id), Some(Meaning::Local(_))) {
            return None;
        }
        let mut found: Option<&'p Expr> = None;
        let mut look = |body: &'p Body| {
            for step in &body.steps {
                if let Step::Name { name: given, value } = step
                    && given.name == name
                    && body.span.start <= before.start
                    && before.end <= body.span.end
                    && value.span.end <= before.start
                {
                    found = Some(value);
                }
            }
        };
        self.home_of(callee)?.each(&mut |expr| {
            if let ExprKind::Function(function) | ExprKind::Pipe { function, .. } = &expr.kind {
                function.arms.iter().for_each(|arm| look(&arm.body));
            }
        });
        found
    }

    /// Goes back from what a call was sent to where it was made.
    pub(super) fn origin_of_sent(
        &self,
        caller: &Key,
        call: Span,
        called: &Key,
        bad: &Type,
    ) -> Option<(Place<'p>, Type)> {
        let ExprKind::Call { function, arguments, .. } = &self.expr_at(&caller.callee, call)?.kind else {
            return None;
        };
        let mut sent: Vec<&'p Expr> = Vec::new();
        if called.arguments.len() > arguments.len()
            && let ExprKind::Access { value, .. } = &function.kind
        {
            sent.push(value);
        }
        sent.extend(arguments.iter().filter_map(takes_values));
        let mut fitting = sent.into_iter().zip(&called.arguments).filter(|(_, ty)| contains(ty, bad));
        let (expr, ty) = fitting.next()?;
        if fitting.next().is_some() {
            return None;
        }
        // Only a value that goes in as it is, or as an item, can be followed.
        let ty = if holds(ty, bad) { bad.clone() } else { ty.clone() };
        Some((self.origin(caller, expr.span, &ty)?, ty))
    }
}

/// The last lines of a function.
fn results(function: &Function) -> impl Iterator<Item = &Expr> {
    function.arms.iter().filter_map(|arm| match arm.body.steps.last()? {
        Step::Name { value, .. }
        | Step::Match { value, .. }
        | Step::Expr(value)
        | Step::Keyed { value, .. } => Some(value),
    })
}

/// What each item of a loop is made from.
fn given(gives: &Outcome) -> &Expr {
    let (Outcome::Value(value) | Outcome::Keyed { value, .. }) = gives;
    value
}

/// What an `else` can give.
fn alternatives(otherwise: &Otherwise) -> Vec<&Expr> {
    match otherwise {
        Otherwise::Gives(gives) => vec![given(gives)],
        Otherwise::Takes(function) => results(function).collect(),
    }
}

/// Whether a type is `bad`, or has it as a part.
fn holds(ty: &Type, bad: &Type) -> bool {
    match (ty, bad) {
        (_, Type::Joined(bad)) => bad.iter().any(|bad| holds(ty, bad)),
        (Type::Joined(parts), _) => parts.contains(bad),
        _ => ty == bad,
    }
}

/// Whether `bad` is somewhere inside a type.
fn contains(ty: &Type, bad: &Type) -> bool {
    holds(ty, bad)
        || match ty {
            Type::List(item) => contains(item, bad),
            Type::Map(both) => contains(&both.1, bad),
            _ => false,
        }
}

fn item_of(ty: &Type) -> Option<Type> {
    match ty {
        Type::List(item) => Some((**item).clone()),
        Type::Map(both) => Some(both.1.clone()),
        _ => None,
    }
}
