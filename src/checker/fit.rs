//! Which types fit where, and what several types give together.

use std::rc::Rc;

use super::Checker;
use super::types::{Callee, Code, Effect, NamedId, Outcome, Reason, Record, Slot, Type, Unknown};
use crate::ast::{self, Both, Row, TypeKind};
use crate::program::Meaning;

/// How deep a type can be before the checker stops following it.
const DEEPEST: usize = 40;
/// How many steps an unknown type can be away from a parameter.
const FARTHEST: usize = 6;

impl<'p> Checker<'p> {
    // --- written types

    /// The type that is written here, in this file.
    pub(super) fn written(&mut self, module: usize, ty: &'p ast::Type, this: Option<&Type>) -> Type {
        if let Some(id) = self.hidden.get(&std::ptr::from_ref(ty)) {
            return Type::Named(*id);
        }
        self.inside(module, ty, this)
    }

    /// As `written`, but a type that has a name of its own is taken apart.
    fn inside(&mut self, module: usize, ty: &'p ast::Type, this: Option<&Type>) -> Type {
        match &ty.kind {
            TypeKind::Int => Type::Int,
            TypeKind::Number => Type::Number,
            TypeKind::String => Type::Text,
            TypeKind::Named { name, .. } => {
                if name.module.is_none()
                    && name.name.name == "This"
                    && let Some(this) = this
                {
                    return this.clone();
                }
                match self.program.constructor(module, name) {
                    Some(Meaning::Type(id)) => Type::Named(id.0),
                    // An open type, as `T` in `Pair<T>`, isn't followed.
                    _ => Type::Any,
                }
            }
            TypeKind::List(item) => Type::list(self.written(module, item, this)),
            TypeKind::Product(rows) => {
                let mut fields = Vec::new();
                let mut open = None;
                for row in rows {
                    match row {
                        Row::Field { name, ty, .. } => {
                            fields.push((Rc::from(name.name.as_str()), self.written(module, ty, this)));
                        }
                        Row::Open { key, value } => {
                            open = Some((self.written(module, key, this), self.written(module, value, this)));
                        }
                    }
                }
                match open {
                    None if fields.is_empty() => Type::nothing(),
                    Some((key, value)) if fields.is_empty() => Type::map(key, value),
                    open => {
                        fields.sort();
                        Type::Record(Rc::new(Record { fields, open }))
                    }
                }
            }
            // Only reached if it has no name, which `hidden` gives to all of them.
            TypeKind::Variants(_) => Type::Any,
            TypeKind::Either(types) => {
                let parts: Vec<Type> = types.iter().map(|ty| self.written(module, ty, this)).collect();
                Type::joined(parts)
            }
            TypeKind::Both(parts) => match parts.first() {
                Some(Both::Type(first)) => self.written(module, first, this),
                _ => Type::Any,
            },
            TypeKind::Function(signature) => {
                let place = self.signature(module, signature);
                Type::function(Code::Signature(place, this.cloned()))
            }
        }
    }

    fn signature(&mut self, module: usize, signature: &'p ast::Signature) -> usize {
        let known = self.signatures.iter().position(|(_, other)| std::ptr::eq(*other, signature));
        known.unwrap_or_else(|| {
            self.signatures.push((module, signature));
            self.signatures.len() - 1
        })
    }

    /// What a type with a name is made of. Its own variants stay together.
    pub(super) fn made_of(&mut self, id: NamedId) -> Type {
        let (module, definition) = (self.named[id].module, self.named[id].definition);
        match &definition.kind {
            TypeKind::Variants(_) => Type::Variants(id),
            TypeKind::Either(types) => {
                let mut parts = Vec::new();
                for ty in types {
                    parts.push(match &ty.kind {
                        TypeKind::Variants(_) => Type::Variants(id),
                        _ => self.written(module, ty, None),
                    });
                }
                Type::joined(parts)
            }
            _ => self.inside(module, definition, None),
        }
    }

    /// What a type is made from, if that is a list, a map, a text or a number. Such a type can do what
    /// those can.
    pub(super) fn base(&mut self, ty: &Type) -> Type {
        let mut ty = self.settled(ty);
        for _ in 0..DEEPEST {
            let Type::Named(id) = ty else { break };
            match self.made_of(id) {
                made @ (Type::List(_)
                | Type::Map(_)
                | Type::Int
                | Type::Number
                | Type::Text
                | Type::Named(_)) => ty = made,
                _ => break,
            }
        }
        ty
    }

    /// Everything that a value of this type can be, one by one.
    pub(super) fn parts(&mut self, ty: &Type) -> Vec<Type> {
        match self.settled(ty) {
            Type::Joined(types) => types.iter().flat_map(|ty| self.parts(ty)).collect(),
            Type::Named(id) => match self.made_of(id) {
                made @ Type::Joined(_) if !self.going_round(id) => self.parts(&made),
                made @ Type::Variants(_) => vec![made],
                _ => vec![Type::Named(id)],
            },
            other => vec![other],
        }
    }

    /// `A: A | int` has no end.
    fn going_round(&mut self, id: NamedId) -> bool {
        let mut seen = vec![id];
        let mut at = 0;
        while at < seen.len() {
            if let Type::Joined(parts) = self.made_of(seen[at]) {
                for part in parts.iter() {
                    if let Type::Named(next) = part {
                        if *next == id {
                            return true;
                        }
                        if !seen.contains(next) {
                            seen.push(*next);
                        }
                    }
                }
            }
            at += 1;
        }
        false
    }

    /// The fields of a value, if it has any.
    pub(super) fn record(&mut self, ty: &Type) -> Option<Rc<Record>> {
        let made = match self.settled(ty) {
            Type::Named(id) => self.made_of(id),
            other => other,
        };
        if let Type::Record(record) = made { Some(record) } else { None }
    }

    // --- unknown types

    /// What an unknown type turned out to be.
    pub(super) fn settled(&self, ty: &Type) -> Type {
        let mut ty = ty;
        while let Type::Unknown(unknown) = ty
            && let Some(known) = self.bound.get(unknown)
        {
            ty = known;
        }
        ty.clone()
    }

    /// As `settled`, also inside lists, records and so on.
    pub(super) fn deep(&mut self, ty: &Type) -> Type {
        self.deeper(ty, 0)
    }

    fn deeper(&mut self, ty: &Type, depth: usize) -> Type {
        if depth > DEEPEST {
            return Type::Any;
        }
        let pair = |checker: &mut Self, pair: &(Type, Type)| {
            (checker.deeper(&pair.0, depth + 1), checker.deeper(&pair.1, depth + 1))
        };
        match self.settled(ty) {
            Type::List(item) => Type::list(self.deeper(&item, depth + 1)),
            Type::Map(both) => Type::Map(Rc::new(pair(self, &both))),
            Type::Entry(both) => Type::Entry(Rc::new(pair(self, &both))),
            Type::Record(record) => {
                let fields = record.fields.iter();
                let fields = fields.map(|(name, ty)| (name.clone(), self.deeper(ty, depth + 1))).collect();
                let open = record.open.as_ref().map(|open| pair(self, open));
                Type::Record(Rc::new(Record { fields, open }))
            }
            Type::Joined(parts) => {
                let parts: Vec<Type> = parts.iter().map(|ty| self.deeper(ty, depth + 1)).collect();
                self.join(parts)
            }
            other => other,
        }
    }

    /// Whether something in it is too deep to follow.
    pub(super) fn has_any(&self, ty: &Type) -> bool {
        match self.settled(ty) {
            Type::Any => true,
            Type::List(item) => self.has_any(&item),
            Type::Map(both) | Type::Entry(both) => self.has_any(&both.0) || self.has_any(&both.1),
            Type::Record(record) => record.fields.iter().any(|(_, ty)| self.has_any(ty)),
            Type::Joined(parts) => parts.iter().any(|ty| self.has_any(ty)),
            _ => false,
        }
    }

    pub(super) fn has_unknown(&self, ty: &Type) -> bool {
        let around = |around: &[Slot]| around.iter().any(|slot| self.has_unknown(&slot.ty));
        match self.settled(ty) {
            Type::Unknown(_) | Type::Any => true,
            Type::List(item) => self.has_unknown(&item),
            Type::Map(both) | Type::Entry(both) => self.has_unknown(&both.0) || self.has_unknown(&both.1),
            Type::Record(record) => {
                record.fields.iter().any(|(_, ty)| self.has_unknown(ty))
                    || record.open.iter().any(|(key, value)| self.has_unknown(key) || self.has_unknown(value))
            }
            Type::Joined(parts) => parts.iter().any(|ty| self.has_unknown(ty)),
            Type::Function(codes) => codes.iter().any(
                |code| matches!(code, Code::Written(Callee::Closure { around: names, .. }) if around(names)),
            ),
            _ => false,
        }
    }

    /// A type that is a step away from another unknown one.
    pub(super) fn step_from(&self, unknown: Unknown) -> Type {
        if unknown.depth() > FARTHEST { Type::Any } else { Type::Unknown(Rc::new(unknown)) }
    }

    /// Says what an unknown type is from now on.
    pub(super) fn settle(&mut self, unknown: &Rc<Unknown>, ty: &Type) {
        let ty = match self.deep(ty) {
            Type::Any | Type::Unknown(_) => return,
            Type::Number => Type::SomeNumber,
            other => other,
        };
        if !self.mentions(&ty, unknown) {
            self.bound.insert(unknown.clone(), ty);
            self.changed = true;
        }
    }

    fn mentions(&self, ty: &Type, unknown: &Rc<Unknown>) -> bool {
        match ty {
            Type::Unknown(other) => other == unknown,
            Type::List(item) => self.mentions(item, unknown),
            Type::Map(both) | Type::Entry(both) => {
                self.mentions(&both.0, unknown) || self.mentions(&both.1, unknown)
            }
            Type::Record(record) => record.fields.iter().any(|(_, ty)| self.mentions(ty, unknown)),
            Type::Joined(parts) => parts.iter().any(|ty| self.mentions(ty, unknown)),
            _ => false,
        }
    }

    // --- what fits where

    /// Whether a value of type `a` can go where a `b` is wanted. With `settle`, unknown types in `a`
    /// become what is wanted.
    pub(super) fn fits(&mut self, a: &Type, b: &Type, settle: bool) -> bool {
        self.depth += 1;
        let fits = self.depth > 100 || self.fits_here(a, b, settle);
        self.depth -= 1;
        fits
    }

    fn fits_here(&mut self, given: &Type, b: &Type, settle: bool) -> bool {
        use Type::*;
        let (a, b) = (self.settled(given), self.settled(b));
        if settle && let (SomeNumber, Int, Unknown(unknown)) = (&a, &b, given) {
            self.narrow(unknown);
            return true;
        }
        if a == b || a == Never || a == Any || b == Any {
            return true;
        }
        if let Unknown(unknown) = &a {
            if settle {
                self.settle(unknown, &b);
            }
            return settle;
        }
        if let Joined(parts) = &a {
            let fitting = parts.iter().filter(|part| self.fits(part, &b, settle)).count();
            return fitting == parts.len();
        }
        match (&a, &b) {
            (_, Unknown(_)) => false,
            (Int, Number | SomeNumber) | (SomeNumber, Int | Number) | (Number, SomeNumber) => true,
            (_, Joined(parts)) => {
                parts.iter().any(|part| self.fits(&a, part, false))
                    || settle
                        && !matches!(a, Variants(_))
                        && parts.iter().any(|part| self.fits(&a, part, true))
            }
            (Named(x), Named(y)) => {
                let wanted = self.made_of(*y);
                if matches!(wanted, Joined(_)) && self.fits(&a, &wanted, false) {
                    return true;
                }
                let made = self.made_of(*x);
                matches!(made, Joined(_)) && self.fits(&made, &b, false)
            }
            (Variants(x), Named(y)) => {
                x == y
                    || match self.made_of(*y) {
                        Joined(parts) => parts.iter().any(|part| self.fits(&a, part, false)),
                        _ => false,
                    }
            }
            (_, Named(y)) => {
                let wanted = self.made_of(*y);
                matches!(wanted, Joined(_)) && self.fits(&a, &wanted, settle)
            }
            (Named(x), _) => match self.made_of(*x) {
                Record(_) | Variants(_) | Function(_) => false,
                made => self.fits(&made, &b, settle),
            },
            (List(_), Map(_)) if a.is_nothing() => true,
            (List(x), List(y)) => self.fits(x, y, settle),
            (List(x), Map(y)) => self.fits(&Int, &y.0, false) && self.fits(x, &y.1, settle),
            (Map(x), Map(y)) => self.fits(&x.0, &y.0, settle) && self.fits(&x.1, &y.1, settle),
            (Record(x), Record(y)) => {
                let mut fits = x.same_fields(y);
                if fits {
                    for ((_, x), (_, y)) in x.fields.iter().zip(&y.fields) {
                        fits &= self.fits(x, y, settle);
                    }
                }
                fits && match (&x.open, &y.open) {
                    (None, _) => true,
                    (Some(_), None) => false,
                    (Some(x), Some(y)) => self.fits(&x.0, &y.0, settle) && self.fits(&x.1, &y.1, settle),
                }
            }
            (Function(_), Function(wanted)) => wanted.iter().all(|code| self.function_fits(&a, code, settle)),
            _ => false,
        }
    }

    /// It was a number of any kind, but an `int` is needed.
    fn narrow(&mut self, unknown: &Rc<Unknown>) {
        let mut unknown = unknown.clone();
        while let Some(Type::Unknown(next)) = self.bound.get(&unknown) {
            unknown = next.clone();
        }
        self.bound.insert(unknown, Type::Int);
        self.changed = true;
    }

    /// A function fits a written type if it works for what that type takes.
    fn function_fits(&mut self, function: &Type, wanted: &Code, settle: bool) -> bool {
        let Code::Signature(place, this) = wanted else { return true };
        let (module, signature) = self.signatures[*place];
        let takes: Vec<Type> =
            signature.takes.iter().map(|ty| self.written(module, ty, this.as_ref())).collect();
        let Outcome { gives, fails, outside } = self.apply(function, takes);
        let wanted = self.written(module, &signature.gives, this.as_ref());
        let allowed = signature.fails.as_ref().map(|ty| self.written(module, ty, this.as_ref()));
        self.fits(&gives, &wanted, settle)
            && fails.iter().all(|reason| self.may_fail(reason, allowed.as_ref()))
            && outside.iter().all(|effect| match effect {
                Effect::Known(name) => signature.effects.iter().any(|e| *e.name == **name),
                Effect::Open(_) => true,
            })
    }

    /// Whether a written type allows this failure.
    pub(super) fn may_fail(&mut self, reason: &Reason, allowed: Option<&Type>) -> bool {
        match (reason, allowed) {
            (Reason::Open(_), _) => true,
            (_, None) => false,
            (Reason::Plain, Some(allowed)) => allowed.is_nothing(),
            (Reason::Type(ty), Some(allowed)) => self.fits(ty, allowed, false),
        }
    }

    // --- several types together

    /// The type of something that comes from several places.
    pub(super) fn join(&mut self, types: impl IntoIterator<Item = Type>) -> Type {
        let mut parts = Vec::new();
        // It fits everywhere, but what is known besides it still has to be right.
        let mut any = None;
        for ty in types {
            match self.settled(&ty) {
                Type::Joined(more) => {
                    any = any.or(more.contains(&Type::Any).then_some(Type::Any));
                    parts.extend(more.iter().filter(|part| **part != Type::Any).cloned());
                }
                Type::Never => {}
                Type::Any => any = Some(Type::Any),
                other => parts.push(other),
            }
        }
        loop {
            let before = parts.len();
            let mut out: Vec<Type> = Vec::new();
            for ty in parts {
                let mut left = Some(ty);
                for known in &mut out {
                    if let Some(both) = left.as_ref().and_then(|ty| self.two(known, ty)) {
                        *known = both;
                        left = None;
                        break;
                    }
                }
                out.extend(left);
            }
            parts = Vec::new();
            for ty in out {
                match ty {
                    Type::Joined(more) => parts.extend(more.iter().cloned()),
                    other => parts.push(other),
                }
            }
            if parts.len() >= before || parts.len() < 2 {
                return Type::joined(parts.into_iter().chain(any));
            }
        }
    }

    /// One type for both, unless they have to stay next to each other.
    fn two(&mut self, a: &Type, b: &Type) -> Option<Type> {
        use Type::*;
        if self.fits(a, b, false) {
            return Some(b.clone());
        }
        if self.fits(b, a, false) {
            return Some(a.clone());
        }
        let pair = |checker: &mut Self, a: &(Type, Type), b: &(Type, Type)| {
            let key = checker.join([a.0.clone(), b.0.clone()]);
            (key, checker.join([a.1.clone(), b.1.clone()]))
        };
        match (a, b) {
            (Entry(a), Entry(b)) => Some(Entry(Rc::new(pair(self, a, b)))),
            (List(a), List(b)) => Some(Type::list(self.join([(**a).clone(), (**b).clone()]))),
            (Map(a), Map(b)) => Some(Map(Rc::new(pair(self, a, b)))),
            (Map(map), List(item)) | (List(item), Map(map)) => {
                Some(Map(Rc::new(pair(self, map, &(Int, (**item).clone())))))
            }
            (Record(a), Record(b)) if a.same_fields(b) && a.open.is_some() == b.open.is_some() => {
                let fields = a.fields.iter().zip(&b.fields);
                let fields =
                    fields.map(|((name, a), (_, b))| (name.clone(), self.join([a.clone(), b.clone()])));
                let fields = fields.collect();
                let open = a.open.as_ref().zip(b.open.as_ref()).map(|(a, b)| pair(self, a, b));
                Some(Record(Rc::new(super::types::Record { fields, open })))
            }
            (Function(a), Function(b)) => Some(Function(Rc::new(a.union(b).cloned().collect()))),
            _ => None,
        }
    }

    /// Whether some value could be both.
    pub(super) fn meets(&mut self, a: &Type, b: &Type) -> bool {
        self.depth += 1;
        let meets = self.depth > 100 || self.meets_here(a, b);
        self.depth -= 1;
        meets
    }

    fn meets_here(&mut self, a: &Type, b: &Type) -> bool {
        let (a, b) = (self.settled(a), self.settled(b));
        if a.is_open() || b.is_open() || self.fits(&a, &b, false) || self.fits(&b, &a, false) {
            return true;
        }
        let (x, y) = (self.parts(&a), self.parts(&b));
        if x.len() > 1 || y.len() > 1 {
            return x.iter().any(|x| y.iter().any(|y| self.meets(x, y)));
        }
        let (a, b) = (self.base(&a), self.base(&b));
        match (&a, &b) {
            // Both can be empty.
            (Type::List(_) | Type::Map(_), Type::List(_) | Type::Map(_)) => true,
            (Type::Record(a), Type::Record(b)) => {
                a.same_fields(b) && a.fields.iter().zip(&b.fields).all(|((_, a), (_, b))| self.meets(a, b))
            }
            _ => self.fits(&a, &b, false) || self.fits(&b, &a, false),
        }
    }
}
