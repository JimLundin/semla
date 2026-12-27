//! What every expression gives, how it can fail, and what it does outside.

use std::rc::Rc;

use super::Checker;
use super::arms::effect;
use super::arms::takes_all;
use super::fit::DEEPEST;
use super::report::say;
use super::types::{
    Ask, Callee, Code, Effect, Effects, Failures, Outcome, Reason, Record, Slot, Type, Unknown,
};
use crate::ast::{
    Body, Choice, Expr, ExprKind, Function, HeadStep, Ident, Operator, Outcome as Gives, Part, Pattern,
    PatternKind, Step, TextPart, TypeKind,
};
use crate::diagnostic::Span;
use crate::program::{Candidate, Found, Holder, Meaning, Native, TypeId, VariantId};

type Env = Vec<Slot>;

impl<'p> Checker<'p> {
    /// The type of an expression, and the failures that nothing in it has taken care of.
    pub(super) fn expr(&mut self, expr: &'p Expr, env: &mut Env) -> (Type, Failures) {
        let (ty, fails) = self.expr_or_entry(expr, env);
        (one_entry(ty), fails)
    }

    /// An expression in a place where a failure can't be taken care of any more.
    pub(super) fn sure(&mut self, expr: &'p Expr, env: &mut Env) -> Type {
        let (ty, fails) = self.expr(expr, env);
        self.answered(expr.span, &fails);
        ty
    }

    /// As `sure`, for something that is stored or passed as data.
    fn data(&mut self, expr: &'p Expr, env: &mut Env) -> Type {
        let ty = self.sure(expr, env);
        self.is_data(expr.span, &ty);
        ty
    }

    fn is_data(&mut self, span: Span, ty: &Type) {
        let stored = match self.settled(ty) {
            Type::Joined(parts) => parts.iter().any(|part| matches!(self.settled(part), Type::Function(_))),
            other => matches!(other, Type::Function(_)),
        };
        if stored {
            self.fault(span, say!("a function can't be stored"));
        }
    }

    /// Nothing takes care of these failures any more.
    pub(super) fn answered(&mut self, span: Span, fails: &Failures) {
        let left: Failures =
            fails.iter().filter(|reason| !matches!(reason, Reason::Open(_))).cloned().collect();
        if !left.is_empty() {
            let message = say!("nothing takes care of ", &left);
            self.fault_with(
                span,
                message,
                "pass it on with `?`, give another value with `or`, or take care of it in arms",
            );
        }
    }

    /// Something takes care of all these failures, whatever the reason.
    fn caught(&mut self, fails: &Failures) {
        for reason in fails {
            if let Reason::Open(Some(unknown)) = reason {
                self.can_fail.insert(unknown.clone());
            }
        }
    }

    /// Works out a test, whose failures are taken care of.
    fn test(&mut self, expr: &'p Expr, env: &mut Env) -> Failures {
        let names = env.len();
        let (_, fails) = self.expr(expr, env);
        env.truncate(names);
        self.needless(expr.span, fails.is_empty(), "this always succeeds, so it is no test");
        self.caught(&fails);
        fails
    }

    /// The arms after an `or`, which take the reason. `fails` is all that can bring one here.
    fn reason(&mut self, function: &'p Function, fails: &Failures, env: &mut Env) -> (Type, Failures) {
        let only_empty = !fails.is_empty() && fails.iter().all(|reason| *reason == Reason::Plain);
        // An arm for one reason already has an error of its own.
        let whole = function.arms.iter().find_map(|arm| match &arm.choices[..] {
            [Choice::Failure(patterns)] if takes_all(patterns.first()) => Some(patterns[0].span),
            [Choice::AnyFailure(span)] => Some(*span),
            _ => None,
        });
        if let Some(span) = whole {
            let message = "the reason is always empty here, so there is nothing to take";
            self.needless(span, only_empty, message);
        }
        self.arms(function.span, &function.arms, &[], Some(fails), env, false)
    }

    /// What a loop gives for one row. `row` is what the last of its loops goes through.
    fn outcome(&mut self, gives: &'p Gives, row: &(Type, Type), env: &mut Env) -> (Type, Failures) {
        match gives {
            Gives::Same(_) => {
                self.keys_count(&row.0);
                (Type::Entry(Rc::new(row.clone())), Failures::new())
            }
            Gives::Keyed { key, value } => {
                let key = self.data(key, env);
                let (ty, fails) = self.expr(value, env);
                self.is_data(value.span, &ty);
                self.hint_end(value, &ty);
                (Type::Entry(Rc::new((key, ty))), fails)
            }
            Gives::Value(value) => {
                let (ty, fails) = self.expr_or_entry(value, env);
                self.hint_end(value, &ty);
                (ty, fails)
            }
        }
    }

    /// Whether `ty` fits `wanted`. If it doesn't, that is an error.
    pub(super) fn want(&mut self, span: Span, ty: &Type, wanted: &Type, what: &str) -> bool {
        let fits = self.fits(ty, wanted, true);
        if !fits {
            self.fault(span, say!(what, " has to be ", wanted, ", but this is ", ty));
            let mut wrong = Vec::new();
            if let Type::Joined(parts) = self.settled(ty) {
                for part in parts.iter() {
                    if !self.fits(part, wanted, false) {
                        wrong.push(part.clone());
                    }
                }
            }
            let wrong = if wrong.is_empty() { ty.clone() } else { Type::joined(wrong) };
            self.about(span, &wrong);
        }
        fits
    }

    /// `Int` if all of these are, otherwise `Number`.
    fn number_of(&mut self, types: &[&Type]) -> Type {
        let bases: Vec<Type> = types.iter().map(|ty| self.base(ty)).collect();
        if bases.contains(&Type::Number) {
            Type::Number
        } else if bases.iter().all(|ty| *ty == Type::Int) {
            Type::Int
        } else {
            Type::SomeNumber
        }
    }

    /// As `expr`, but `[key] -> value` in an arm stays as it is, for a loop.
    pub(super) fn expr_or_entry(&mut self, expr: &'p Expr, env: &mut Env) -> (Type, Failures) {
        let (ty, fails) = self.work_out_expr(expr, env);
        self.frame_mut().work.types.insert(expr.span, ty.clone());
        (ty, fails)
    }

    fn work_out_expr(&mut self, expr: &'p Expr, env: &mut Env) -> (Type, Failures) {
        let sure = |ty: Type| (ty, Failures::new());
        let plain = |ty: Type| (ty, Failures::from([Reason::Plain]));
        let names = env.len();
        self.frame_mut().at = expr.span;
        match &expr.kind {
            ExprKind::Number(written) => sure(if written.contains('.') { Type::Number } else { Type::Int }),
            ExprKind::Text(parts) => {
                for part in parts {
                    if let TextPart::Hole { value, as_data } = part {
                        let ty = if *as_data { self.data(value, env) } else { self.sure(value, env) };
                        if !as_data {
                            self.printed(value.span, &ty);
                        }
                    }
                }
                sure(Type::Text)
            }
            ExprKind::Name(_) => sure(self.name(expr, env)),
            ExprKind::Constructor(_) => sure(self.name(expr, env)),
            ExprKind::Record(parts) => sure(self.plain_record(parts, env)),
            ExprKind::List(parts) => {
                let mut items = Vec::new();
                for part in parts {
                    match part {
                        Part::Spread(value) | Part::Rows(value) => {
                            let ty = self.sure(value, env);
                            items.push(self.items(value.span, &ty).1);
                        }
                        Part::Value(value) | Part::Named { value, .. } | Part::Keyed { value, .. } => {
                            items.push(self.data(value, env));
                        }
                    }
                }
                sure(Type::list(self.join(items)))
            }
            ExprKind::Access { value, name } => {
                if self.meaning(expr).is_some() {
                    return sure(self.name(expr, env));
                }
                let ty = self.sure(value, env);
                let field = self.field(name, &ty, value.span);
                self.hint_value(expr.span, &field);
                sure(field)
            }
            ExprKind::Lookup { map, key } => {
                let ty = self.sure(map, env);
                let key_type = self.data(key, env);
                let mut found = Vec::new();
                for part in self.parts(&ty) {
                    match &part {
                        Type::Unknown(unknown) => {
                            let key_type = self.deep(&key_type);
                            self.ask(unknown, Ask::Lookup(key_type));
                            found.push(self.step_from(Unknown::Item(unknown.clone())));
                        }
                        Type::Any | Type::Never => found.push(part),
                        _ => {
                            let (wanted, value) = self.items(map.span, &part);
                            // A key that isn't known yet is known in every call.
                            if wanted != Type::Never && !self.settled(&wanted).is_open() {
                                self.want(key.span, &key_type, &wanted, "the key");
                            }
                            found.push(value);
                        }
                    }
                }
                let result = plain(self.join(found));
                self.hint_result(expr.span, &result.0, &result.1, &Effects::new());
                result
            }
            ExprKind::Negate(value) => {
                let ty = self.sure(value, env);
                self.want(value.span, &ty, &Type::Number, "what stands after `-`");
                sure(self.number_of(&[&ty]))
            }
            ExprKind::Binary { operator, left, right } => self.binary(expr, *operator, left, right, env),
            ExprKind::Not(value) => {
                self.test(value, env);
                plain(Type::nothing())
            }
            ExprKind::And(left, right) => {
                let (_, mut fails) = self.expr(left, env);
                let (ty, more) = self.expr(right, env);
                fails.extend(more);
                (ty, fails)
            }
            ExprKind::Or(first, second) => {
                let (a, fails) = self.expr(first, env);
                self.needless(first.span, fails.is_empty(), "this never fails, so the `or` is never used");
                self.caught(&fails);
                let (b, left) = self.expr(second, env);
                (self.join([a, b]), left)
            }
            ExprKind::OrReason { value, function } => {
                let (a, fails) = self.expr(value, env);
                self.needless(value.span, fails.is_empty(), "this never fails, so the `or` is never used");
                self.caught(&fails);
                let (b, left) = self.reason(function, &fails, env);
                (self.join([a, b]), left)
            }
            ExprKind::Fits { pattern, value } => {
                let (ty, mut fails) = self.expr(value, env);
                self.look_at_pattern(pattern, &ty);
                fails.extend(self.misfits(pattern, &ty));
                (ty, fails)
            }
            ExprKind::Question(value) => sure(self.question(value, env)),
            ExprKind::Pipe { value, function } => {
                let (ty, fails) = self.expr(value, env);
                let catches = function
                    .arms
                    .iter()
                    .flat_map(|arm| &arm.choices)
                    .any(|choice| !matches!(choice, Choice::Value(_)));
                if catches {
                    let message = "this never fails, so the arms for failures are never used";
                    self.needless(value.span, fails.is_empty(), message);
                    self.caught(&fails);
                }
                let types = std::slice::from_ref(&ty);
                let failing = catches.then_some(&fails);
                let (ty, mut left) = self.arms(value.span, &function.arms, types, failing, env, false);
                if !catches {
                    left.extend(fails);
                }
                (ty, left)
            }
            ExprKind::Function(function) => sure(self.closure(expr, function, env)),
            ExprKind::If { tests, then, otherwise } => {
                for test in tests {
                    self.test(test, env);
                }
                let (a, mut fails) = self.expr_or_entry(then, env);
                let Some(otherwise) = otherwise else {
                    if !self.gives_nothing(&a) {
                        let message = say!("this gives ", &a, ", but there is no `else`");
                        self.fault_with(then.span, message, "an `if` that gives a value needs an `else`");
                    }
                    return (Type::nothing(), fails);
                };
                self.hint_end(then, &a);
                let (b, more) = self.expr_or_entry(otherwise, env);
                self.hint_end(otherwise, &b);
                fails.extend(more);
                (self.join([a, b]), fails)
            }
            ExprKind::For { steps, gives } => {
                let (row, is_list) = self.steps(steps, env);
                let (ty, fails) = self.outcome(gives, &row, env);
                env.truncate(names);
                let made = self.collected(gives.span(), &ty);
                match made {
                    Type::Map(row) if is_list && keeps_keys(steps, gives) => {
                        (Type::list(row.1.clone()), fails)
                    }
                    made => (made, fails),
                }
            }
            ExprKind::Call { function, effect, arguments } => {
                self.call(expr, function, *effect, arguments, env)
            }
        }
    }

    /// What a loop gives, if each row gives this.
    fn collected(&mut self, span: Span, ty: &Type) -> Type {
        let ty = self.settled(ty);
        match &ty {
            Type::Entry(entry) => return Type::Map(entry.clone()),
            Type::Joined(parts) if parts.iter().any(|part| matches!(part, Type::Entry(_))) => {
                self.fault(span, say!("this gives a key for some rows, but not for all of them"));
                return Type::Never;
            }
            _ => {}
        }
        // An unknown type is known in every call.
        if !self.gives_nothing(&ty) && !matches!(ty, Type::Unknown(_)) {
            self.fault_with(
                span,
                say!("this gives ", &ty, ", but it has no key"),
                "after `then` stands a key and a value, `[key] -> value`",
            );
        }
        Type::nothing()
    }

    /// Whether this is `()`, a list of nothing, or never comes.
    fn gives_nothing(&mut self, ty: &Type) -> bool {
        match self.settled(ty) {
            Type::Never | Type::Any => true,
            Type::List(item) => self.gives_nothing(&item),
            _ => false,
        }
    }

    fn printed(&mut self, span: Span, ty: &Type) {
        for part in self.parts(ty) {
            match self.base(&part) {
                Type::Text | Type::Int | Type::Number | Type::SomeNumber | Type::Any | Type::Never => {}
                Type::Unknown(unknown) => self.ask(&unknown, Ask::Printed),
                _ => {
                    let message = say!("only text and numbers can stand in a text, and this is ", &part);
                    self.fault_with(span, message, "`\"{x:?}\"` writes any data as text");
                    self.about(span, &part);
                }
            }
        }
    }

    // --- names, fields and items

    pub(super) fn meaning(&self, expr: &Expr) -> Option<Meaning> {
        self.program.modules[self.frame().module].meaning(expr.id)
    }

    fn name(&mut self, expr: &'p Expr, env: &Env) -> Type {
        match self.meaning(expr) {
            Some(Meaning::Local(place)) => env.get(place).map_or(Type::Never, |slot| slot.ty.clone()),
            Some(Meaning::Global { module, value }) => self.global(module, value, expr.span),
            Some(Meaning::Native(native)) => Type::function(Code::Native(native)),
            Some(Meaning::Variant(id)) => Type::Named(self.owner[id.0]),
            _ => Type::Never,
        }
    }

    /// The type of a value at the top of a file.
    fn global(&mut self, module: usize, value: usize, span: Span) -> Type {
        let callee = Callee::Global { module, value };
        if let ExprKind::Function(_) = self.program.modules[module].values[value].value.kind {
            return Type::function(Code::Written(callee));
        }
        self.frame_mut().at = span;
        self.work_out(callee, Vec::new()).gives
    }

    fn field(&mut self, name: &'p Ident, ty: &Type, value: Span) -> Type {
        let mut found = Vec::new();
        for part in self.parts(ty) {
            match &part {
                Type::Any => found.push(Type::Any),
                Type::Never => {}
                Type::Unknown(unknown) => {
                    if !self.fields.contains(name.name.as_str()) {
                        self.fault(
                            name.span,
                            say!("nothing in the program has a field `", name.name.as_str(), "`"),
                        );
                        continue;
                    }
                    let field: Rc<str> = Rc::from(name.name.as_str());
                    self.ask(unknown, Ask::Field(field.clone()));
                    found.push(self.step_from(Unknown::Field(unknown.clone(), field)));
                }
                _ => match self.record(&part).and_then(|record| record.field(&name.name).cloned()) {
                    Some(ty) => {
                        if self.is_private(&part, &name.name) {
                            let message = say!("`", name.name.as_str(), "` is private in ", &part);
                            self.fault(name.span, message);
                        }
                        found.push(ty);
                    }
                    None => {
                        let message = say!(&part, " has no field `", name.name.as_str(), "`");
                        let found = self.find_method(&part, name);
                        if found.is_some() {
                            self.fault_with(name.span, message, "it has a method with this name, so call it");
                        } else {
                            self.fault(name.span, message);
                        }
                        self.about(value, &part);
                    }
                },
            }
        }
        self.join(found)
    }

    fn is_private(&self, ty: &Type, field: &str) -> bool {
        let Type::Named(id) = ty else { return false };
        let info = &self.named[*id];
        let TypeKind::Product(rows) = &info.definition.kind else { return false };
        info.module != self.frame().module
            && rows.iter().any(
                |row| matches!(row, crate::ast::Row::Field { private: true, name, .. } if name.name == field),
            )
    }

    /// The key and the value of what a loop goes through.
    pub(super) fn items(&mut self, span: Span, ty: &Type) -> (Type, Type) {
        let mut keys = Vec::new();
        let mut values = Vec::new();
        for part in self.parts(ty) {
            let base = self.base(&part);
            match &base {
                Type::Never => {}
                Type::Any => {
                    keys.push(Type::Any);
                    values.push(Type::Any);
                }
                Type::Unknown(unknown) => {
                    self.ask(unknown, Ask::Items);
                    keys.push(self.step_from(Unknown::Key(unknown.clone())));
                    values.push(self.step_from(Unknown::Item(unknown.clone())));
                }
                _ if base.is_nothing() => {}
                Type::List(item) => {
                    keys.push(Type::Int);
                    values.push((**item).clone());
                }
                Type::Map(both) => {
                    keys.push(both.0.clone());
                    values.push(both.1.clone());
                }
                _ => match self.record(&base).and_then(|record| record.open.clone()) {
                    Some((key, value)) => {
                        keys.push(key);
                        values.push(value);
                    }
                    None => {
                        self.fault(span, say!("a list or a map is needed here, but this is ", &part));
                        self.about(span, &part);
                    }
                },
            }
        }
        (self.join(keys), self.join(values))
    }

    // --- operators and `?`

    fn binary(
        &mut self,
        expr: &'p Expr,
        operator: Operator,
        left: &'p Expr,
        right: &'p Expr,
        env: &mut Env,
    ) -> (Type, Failures) {
        use Operator::*;
        let a = self.data(left, env);
        let b = self.data(right, env);
        let plain = Failures::from([Reason::Plain]);
        match operator {
            Equal | NotEqual => {
                for (x, y) in [(&a, &b), (&b, &a)] {
                    if let Type::Unknown(unknown) = self.settled(x) {
                        match self.settled(y) {
                            Type::Text => self.settle(&unknown, &Type::Text),
                            Type::Int | Type::Number | Type::SomeNumber => {
                                self.settle(&unknown, &Type::Number)
                            }
                            _ => {}
                        }
                    }
                }
                if !self.meets(&a, &b) {
                    self.fault(expr.span, say!(&a, " and ", &b, " can never be equal"));
                }
                (a, plain)
            }
            Less | Greater | LessOrEqual | GreaterOrEqual => {
                let (x, y) = (self.settled(&a), self.settled(&b));
                let mut is_text = |ty: &Type| *ty != Type::Never && self.fits(ty, &Type::Text, false);
                if is_text(&x) || is_text(&y) {
                    self.compared(expr.span, [(left, &a), (right, &b)], &Type::Text);
                } else if let (Type::Unknown(x), Type::Unknown(y)) = (&x, &y) {
                    self.ask(x, Ask::Order);
                    self.ask(y, Ask::Order);
                } else {
                    self.compared(expr.span, [(left, &a), (right, &b)], &Type::Number);
                }
                (a, plain)
            }
            Range => {
                self.want(left.span, &a, &Type::Int, "the start of a range");
                self.want(right.span, &b, &Type::Int, "the end of a range");
                (Type::list(Type::Int), Failures::new())
            }
            Add | Subtract | Multiply | Divide | Remainder => {
                let what = match operator {
                    Add => "each side of `+`",
                    Subtract => "each side of `-`",
                    Multiply => "each side of `*`",
                    Divide => "each side of `/`",
                    _ => "each side of `%`",
                };
                self.want(left.span, &a, &Type::Number, what);
                self.want(right.span, &b, &Type::Number, what);
                let ty = if operator == Divide { Type::Number } else { self.number_of(&[&a, &b]) };
                (ty, Failures::new())
            }
        }
    }

    fn compared(&mut self, span: Span, sides: [(&'p Expr, &Type); 2], wanted: &Type) {
        let [(left, a), (right, b)] = sides;
        let (x, y) = (self.fits(a, wanted, true), self.fits(b, wanted, true));
        if x && y {
            return;
        }
        let other = if *wanted == Type::Text { Type::Number } else { Type::Text };
        let mixed = (!x && self.fits(a, &other, false)) || (!y && self.fits(b, &other, false));
        if mixed {
            self.fault(span, say!(a, " and ", b, " can't be compared"));
        } else {
            let (side, ty) = if x { (right, b) } else { (left, a) };
            self.fault(side.span, say!("only numbers and texts have an order, and this is ", ty));
        }
    }

    /// `value?` leaves with the value as the reason, and `f()?` passes on how the call fails.
    fn question(&mut self, value: &'p Expr, env: &mut Env) -> Type {
        if matches!(&value.kind, ExprKind::Record(parts) if parts.is_empty()) {
            self.frame_mut().fails.insert(Reason::Plain);
            return Type::Never;
        }
        if value.is_reason() {
            let ty = self.data(value, env);
            for part in match self.settled(&ty) {
                Type::Joined(parts) => parts.iter().cloned().collect(),
                other => vec![other],
            } {
                match part {
                    Type::Never => {}
                    Type::Any => {
                        self.frame_mut().fails.insert(Reason::Open(None));
                    }
                    part => {
                        let reason = match &part {
                            // Passed on as it came.
                            Type::Unknown(unknown) if let Unknown::Reason(from) = &**unknown => {
                                Reason::Open(Some(from.clone()))
                            }
                            _ if part.is_nothing() => Reason::Plain,
                            _ => Reason::Type(part),
                        };
                        self.frame_mut().fails.insert(reason);
                    }
                }
            }
            return Type::Never;
        }
        let (ty, fails) = self.expr(value, env);
        self.needless(value.span, fails.is_empty(), "this never fails, so it needs no `?`");
        self.caught(&fails);
        self.frame_mut().fails.extend(fails);
        ty
    }

    // --- loops, conditions and bodies

    /// The keys of something are used. If its type isn't known, it is shown as a map from now on.
    fn keys_count(&mut self, key: &Type) {
        for part in self.parts(key) {
            if let Type::Unknown(unknown) = part
                && let Unknown::Key(of) = &*unknown
            {
                self.ask(of, Ask::Keys);
            }
        }
    }

    /// The head of a `for`. Its names stay in `env`. Gives the key and the value of the last loop in it,
    /// and whether that loop goes through a list.
    fn steps(&mut self, steps: &'p [HeadStep], env: &mut Env) -> ((Type, Type), bool) {
        let mut last = ((Type::Never, Type::Never), false);
        for step in steps {
            match step {
                HeadStep::Loop { key, pattern, source } => {
                    let ty = self.sure(source, env);
                    let (key_type, item) = self.items(source.span, &ty);
                    let parts = self.parts(&ty);
                    if !matches!(key.kind, PatternKind::Any { ty: None }) {
                        self.keys_count(&key_type);
                    }
                    self.picked_out(key, &key_type, env, false);
                    self.picked_out(pattern, &item, env, false);
                    let is_list = parts.iter().all(|part| matches!(self.base(part), Type::List(_)));
                    last = ((key_type, item), is_list);
                }
                HeadStep::Match { pattern, value } => {
                    let names = env.len();
                    let (ty, fails) = self.expr(value, env);
                    env.truncate(names);
                    self.caught(&fails);
                    self.picked_out(pattern, &ty, env, !fails.is_empty());
                    self.same_as_name(value.span);
                }
                HeadStep::Test(value) => {
                    self.test(value, env);
                }
            }
        }
        last
    }

    /// Adds the names of a pattern in a head.
    fn picked_out(&mut self, pattern: &'p Pattern, ty: &Type, env: &mut Env, can_fail: bool) {
        self.look_at_pattern(pattern, ty);
        self.pattern(pattern, ty, env, None, false);
        if !takes_all(Some(pattern)) {
            let needless = !can_fail && self.misfits(pattern, ty).is_none();
            self.needless(pattern.span, needless, "this pattern always fits, so it picks nothing out");
        }
    }

    /// How it fails if a value doesn't fit a pattern, if there can be such a value.
    fn misfits(&mut self, pattern: &'p Pattern, ty: &Type) -> Option<Reason> {
        if takes_all(Some(pattern)) {
            None
        } else if self.has_any(ty) {
            Some(Reason::Open(None))
        } else {
            let open = self.parts(ty).iter().any(Type::is_open);
            (open || !self.always_fits(pattern, ty)).then_some(Reason::Plain)
        }
    }

    /// Works out the lines of a body. The failures are those of the last line.
    pub(super) fn body(&mut self, body: &'p Body, env: &mut Env) -> (Type, Failures) {
        let (last, steps) = body.steps.split_last().expect("a body is never empty");
        for step in steps {
            match step {
                Step::Name { name, value } => {
                    let ty = self.sure(value, env);
                    self.hint_name(name, &ty);
                    self.same_as_name(value.span);
                    env.push(Slot { ty, sent: false });
                }
                Step::Match { pattern, value } => {
                    let (ty, fails) = self.expr(value, env);
                    if ends_in_fits(value) && fails == Failures::from([Reason::Plain]) {
                        self.fault_with(
                            pattern.span,
                            say!("this pattern may not fit"),
                            "say what happens then, as in `or \"wrong\"?`, or pass it on with `?`",
                        );
                    } else {
                        self.answered(value.span, &fails);
                    }
                    self.pattern(pattern, &ty, env, None, false);
                }
                Step::Keyed { key, value } => {
                    self.sure(key, env);
                    self.sure(value, env);
                    let message = say!("`[key] -> value` can only stand on the last line, for a loop");
                    self.fault(key.span.to(value.span), message);
                }
                Step::Expr(value) => {
                    let ty = self.sure(value, env);
                    let is_attempt = match &value.kind {
                        ExprKind::Question(_) => true,
                        ExprKind::Or(_, second) => matches!(second.kind, ExprKind::Question(_)),
                        ExprKind::OrReason { function, .. } => function.arms.iter().all(|arm| {
                            let Some(Step::Expr(last)) = arm.body.steps.last() else { return false };
                            matches!(last.kind, ExprKind::Question(_))
                        }),
                        _ => false,
                    };
                    if !is_attempt && !self.gives_nothing(&ty) && !self.settled(&ty).is_open() {
                        let message = say!("nothing uses this value, which is ", &ty);
                        self.fault_with(value.span, message, "give it a name, or leave the line out");
                    }
                }
            }
        }
        match last {
            Step::Keyed { key, value } => {
                let key = self.data(key, env);
                let ty = self.data(value, env);
                self.hint_end(value, &ty);
                (Type::Entry(Rc::new((key, ty))), Failures::new())
            }
            Step::Name { value, .. } | Step::Match { value, .. } | Step::Expr(value) => {
                let (ty, fails) = self.expr_or_entry(value, env);
                self.hint_end(value, &ty);
                (ty, fails)
            }
        }
    }

    // --- making values

    /// `( )` without a type in front.
    fn plain_record(&mut self, parts: &'p [Part], env: &mut Env) -> Type {
        let mut fields: Vec<(Rc<str>, Type)> = Vec::new();
        let mut keys = Vec::new();
        let mut values = Vec::new();
        let mut spreads = Vec::new();
        let mut paths = Vec::new();
        for part in parts {
            match part {
                Part::Named { path, value } => {
                    let ty = self.data(value, env);
                    if let [name] = path.as_slice() {
                        fields.push((Rc::from(name.name.as_str()), ty));
                    } else {
                        paths.push((path, value.span, ty));
                    }
                }
                Part::Keyed { key, value } => {
                    keys.push(self.data(key, env));
                    values.push(self.data(value, env));
                }
                Part::Rows(value) => {
                    let ty = self.sure(value, env);
                    let (key, item) = self.items(value.span, &ty);
                    keys.push(key);
                    values.push(item);
                }
                Part::Spread(value) => spreads.push((value.span, self.sure(value, env))),
                Part::Value(value) => {
                    self.sure(value, env);
                    self.fault(value.span, say!("this value needs a name or a key"));
                }
            }
        }
        let has_names = !fields.is_empty() || !paths.is_empty();
        // What is written later wins, and what is written out wins over all.
        for (span, ty) in spreads.into_iter().rev() {
            if let Some(record) = self.record(&ty) {
                for (name, ty) in &record.fields {
                    if !fields.iter().any(|(known, _)| known == name) {
                        fields.push((name.clone(), ty.clone()));
                    }
                }
                if let Some((key, value)) = &record.open {
                    keys.push(key.clone());
                    values.push(value.clone());
                }
            } else if let Type::Unknown(unknown) = self.settled(&ty)
                && has_names
            {
                for (name, _) in &fields {
                    self.ask(&unknown, Ask::Field(name.clone()));
                }
                return ty;
            } else {
                let (key, value) = self.items(span, &ty);
                self.keys_count(&key);
                keys.push(key);
                values.push(value);
            }
        }
        for (path, span, ty) in paths {
            let Some((_, base)) = fields.iter().find(|(name, _)| **name == *path[0].name) else {
                self.fault(path[0].span, say!("there is no `", path[0].name.as_str(), "` to change"));
                continue;
            };
            let base = base.clone();
            self.changed_inside(path, span, &base, &ty);
        }
        let key = self.join(keys);
        let open = (key != Type::Never).then(|| (key, self.join(values)));
        if fields.is_empty() {
            return open.map_or(Type::nothing(), |(key, value)| Type::map(key, value));
        }
        fields.sort();
        Type::Record(Rc::new(Record { fields, open }))
    }

    /// `customer.address.town -> x`, from the type of `customer`.
    fn changed_inside(&mut self, path: &'p [Ident], span: Span, base: &Type, ty: &Type) {
        let mut wanted = base.clone();
        for name in &path[1..] {
            wanted = self.field(name, &wanted, span);
        }
        let last = &path[path.len() - 1].name;
        self.want(span, ty, &wanted, &format!("`{last}`"));
    }

    /// `Item -> ..`, a type by its name.
    fn make(&mut self, expr: &'p Expr, id: TypeId, parts: &'p [Part], env: &mut Env) -> Type {
        let ty = Type::Named(id.0);
        let made = self.made_of(id.0);
        self.made_from(expr, self.program.types[id.0].name, &ty, &made, parts, env);
        ty
    }

    fn make_variant(&mut self, expr: &'p Expr, id: VariantId, parts: &'p [Part], env: &mut Env) -> Type {
        let info = &self.program.variants[id.0];
        if let Some(holds) = info.holds {
            let held = self.written(info.module, holds, None);
            let made = match &held {
                // `Sent -> (name -> ..)` makes the record that it holds.
                Type::Named(id) if !matches!(parts, [Part::Value(_)]) => self.made_of(*id),
                other => other.clone(),
            };
            self.made_from(expr, info.name, &held, &made, parts, env);
        }
        Type::Named(self.owner[id.0])
    }

    /// Checks what stands after the `->`. `ty` is the type with its name, and `made` is what it
    /// is made of.
    fn made_from(
        &mut self,
        expr: &'p Expr,
        name: &str,
        ty: &Type,
        made: &Type,
        parts: &'p [Part],
        env: &mut Env,
    ) {
        let alone = match parts {
            [Part::Value(value)] => Some(value),
            [Part::Rows(value)] if !matches!(made, Type::Record(_)) => Some(value),
            _ => None,
        };
        if let Some(value) = alone {
            let given = self.data(value, env);
            let what = format!("what `{name}` holds");
            if matches!(parts, [Part::Rows(_)])
                && matches!((self.settled(made), self.settled(&given)), (Type::List(_), Type::Map(_)))
            {
                self.fault_with(
                    value.span,
                    say!(what, " has to be ", made, ", but this is ", &given),
                    "a loop in `[ ]` gives a list of its values",
                );
                return;
            }
            self.want(value.span, &given, made, &what);
            return;
        }
        let record = if let Type::Record(record) = made { Some(record.clone()) } else { None };
        let open = match made {
            Type::Record(record) => record.open.clone(),
            Type::Map(both) => Some((**both).clone()),
            Type::List(item) => Some((Type::Int, (**item).clone())),
            _ => {
                self.fault(expr.span, say!("`", name, "` takes one value"));
                return;
            }
        };
        let mut found: Vec<Rc<str>> = Vec::new();
        let mut whole = false;
        for part in parts {
            match part {
                Part::Value(value) => {
                    self.sure(value, env);
                }
                Part::Named { path, value } => {
                    let given = self.data(value, env);
                    let wanted = record.as_ref().and_then(|record| record.field(&path[0].name)).cloned();
                    let Some(wanted) = wanted else {
                        self.fault(
                            path[0].span,
                            say!("`", name, "` has no field `", path[0].name.as_str(), "`"),
                        );
                        continue;
                    };
                    if path.len() == 1 {
                        found.push(Rc::from(path[0].name.as_str()));
                        self.want(value.span, &given, &wanted, &format!("`{}`", path[0].name));
                    } else {
                        self.changed_inside(path, value.span, &wanted, &given);
                    }
                }
                Part::Keyed { key, value } => {
                    let given = (self.data(key, env), self.data(value, env));
                    let Some(wanted) = &open else {
                        self.fault(key.span, say!("`", name, "` has only fields, and no keys"));
                        continue;
                    };
                    self.want(key.span, &given.0, &wanted.0, "the key");
                    self.want(value.span, &given.1, &wanted.1, "the value");
                }
                Part::Rows(value) => {
                    let given = self.sure(value, env);
                    let given = self.items(value.span, &given);
                    let Some(wanted) = &open else {
                        self.fault(value.span, say!("`", name, "` has only fields, and no keys"));
                        continue;
                    };
                    self.want(value.span, &given.0, &wanted.0, "the key");
                    self.want(value.span, &given.1, &wanted.1, "each value");
                }
                Part::Spread(value) => {
                    let given = self.sure(value, env);
                    let given = self.settled(&given);
                    if let Type::Unknown(unknown) = &given {
                        self.settle(unknown, ty);
                        whole = true;
                    } else if given == *ty || given == *made || given == Type::Any || given == Type::Never {
                        whole = true;
                    } else if let Some(record) = record.as_ref()
                        && let Type::Record(more) = &given
                    {
                        for (field, given) in &more.fields {
                            let Some(wanted) = record.field(field) else {
                                self.fault(value.span, say!("`", name, "` has no field `", &**field, "`"));
                                continue;
                            };
                            let replaced = parts.iter().any(|part| {
                                matches!(part, Part::Named { path, .. } if path.len() == 1 && path[0].name == **field)
                            });
                            if !replaced {
                                self.want(value.span, given, wanted, &format!("`{field}`"));
                            }
                            found.push(field.clone());
                        }
                    } else if let Some(wanted) = &open {
                        let (key, item) = self.items(value.span, &given);
                        self.want(value.span, &key, &wanted.0, "the key");
                        self.want(value.span, &item, &wanted.1, "each value");
                    } else {
                        self.fault(value.span, say!("only another ", ty, " fits here, and this is ", &given));
                        whole = true;
                    }
                }
            }
        }
        if let Some(record) = record
            && !whole
        {
            let missing: Vec<String> = record
                .fields
                .iter()
                .filter(|(field, _)| !found.contains(field) && !self.has_default(ty, made, field))
                .map(|(field, _)| format!("`{field}`"))
                .collect();
            if !missing.is_empty() {
                self.fault(expr.span, say!("`", name, "` needs ", missing.join(" and ")));
            }
        }
    }

    fn has_default(&self, ty: &Type, _made: &Type, field: &str) -> bool {
        // A record that is written inside a variant has no name. The names were checked before.
        let Type::Named(id) = ty else { return true };
        let TypeKind::Product(rows) = &self.named[*id].definition.kind else { return true };
        rows.iter().any(
            |row| matches!(row, crate::ast::Row::Field { name, default: Some(_), .. } if name.name == field),
        )
    }

    // --- calls

    fn call(
        &mut self,
        expr: &'p Expr,
        function: &'p Expr,
        marked: bool,
        parts: &'p [Part],
        env: &mut Env,
    ) -> (Type, Failures) {
        let sure = |ty: Type| (ty, Failures::new());
        let mut is_print = false;
        let mut sent = false;
        let mut called = None;
        match self.meaning(function) {
            Some(Meaning::Type(id)) => return sure(self.make(expr, id, parts, env)),
            Some(Meaning::Variant(id)) => return sure(self.make_variant(expr, id, parts, env)),
            Some(Meaning::Native(Native::Assert)) => {
                if let [Part::Value(test)] = parts {
                    self.test(test, env);
                } else {
                    self.fault(expr.span, say!("`assert` takes one test"));
                }
                return sure(Type::nothing());
            }
            Some(Meaning::Local(place)) => {
                sent = env.get(place).is_some_and(|slot| slot.sent);
                called = Some(self.name(function, env));
            }
            Some(meaning) => {
                is_print = matches!(meaning, Meaning::Native(Native::Print));
                called = Some(self.name(function, env));
            }
            None => {}
        }
        let method = match &function.kind {
            ExprKind::Access { value, name } if called.is_none() => {
                Some((self.sure(value, env), name, value.span))
            }
            _ => {
                if called.is_none() {
                    called = Some(self.sure(function, env));
                }
                None
            }
        };
        let mut arguments = Vec::new();
        let mut sent_from: Vec<Span> = method.iter().map(|(.., value)| *value).collect();
        for part in parts {
            let (Part::Value(value)
            | Part::Named { value, .. }
            | Part::Keyed { value, .. }
            | Part::Spread(value)
            | Part::Rows(value)) = part;
            arguments.push(self.sure(value, env));
            sent_from.push(value.span);
        }
        self.frame_mut().at = expr.span;
        self.frame_mut().sent = sent_from;
        let Outcome { gives, fails, outside } = match &method {
            Some((ty, name, value)) => self.method(name, ty, *value, arguments),
            None => self.apply(&called.expect("it is a function if it isn't a method"), arguments),
        };
        let known: Effects = outside.iter().filter(|e| matches!(e, Effect::Known(_))).cloned().collect();
        if !sent {
            if !known.is_empty() && !marked {
                let message = say!("this call has ", &known, ", so it needs a `!`");
                self.fault_with(expr.span, message, "write a `!` before the `(`");
            }
            if marked {
                self.needless(
                    expr.span,
                    outside.is_empty(),
                    "this never reaches outside the program, so it needs no `!`",
                );
            }
        }
        if marked {
            for effect in &outside {
                if let Effect::Open(Some(unknown)) = effect {
                    self.reaches_outside.insert(unknown.clone());
                }
            }
        }
        if !is_print {
            self.hint_result(expr.span, &gives, &fails, &outside);
        }
        self.frame_mut().outside.extend(outside);
        (gives, fails)
    }

    /// Calls something with these types.
    pub(super) fn apply(&mut self, function: &Type, arguments: Vec<Type>) -> Outcome {
        let span = self.frame().at;
        let function = self.settled(function);
        let codes = match &function {
            Type::Function(codes) => codes.clone(),
            Type::Unknown(unknown) => {
                for argument in &arguments {
                    self.try_out(argument);
                }
                let arguments: Vec<Type> = arguments.iter().map(|ty| self.deep(ty)).collect();
                self.ask(unknown, Ask::Call(arguments.clone()));
                return self.open(Unknown::Call(unknown.clone(), arguments));
            }
            Type::Any => return Outcome { gives: Type::Any, ..Outcome::broken() },
            Type::Never => return Outcome::broken(),
            other => {
                self.fault(span, say!("only a function can be called, and this is ", other));
                return Outcome::broken();
            }
        };
        let mut gives = Vec::new();
        let mut fails = Failures::new();
        let mut outside = Effects::new();
        for code in codes.iter() {
            let outcome = match code {
                Code::Native(native) => self.native(*native, &arguments),
                Code::Written(callee) => self.call_written(callee, &arguments),
                Code::Signature(place, this) => self.call_signature(*place, this.as_ref(), &arguments),
            };
            gives.push(outcome.gives);
            fails.extend(outcome.fails);
            outside.extend(outcome.outside);
            self.frame_mut().at = span;
        }
        Outcome { gives: self.join(gives), fails, outside }
    }

    /// What comes of something that isn't known.
    fn open(&mut self, unknown: Unknown) -> Outcome {
        let ty = self.step_from(unknown);
        let source = if let Type::Unknown(unknown) = &ty { Some(unknown.clone()) } else { None };
        Outcome {
            gives: ty,
            fails: Failures::from([Reason::Open(source.clone())]),
            outside: Effects::from([Effect::Open(source)]),
        }
    }

    /// A function that is sent to something unknown is worked out as well.
    fn try_out(&mut self, ty: &Type) {
        let Type::Function(codes) = self.settled(ty) else { return };
        for code in codes.iter() {
            if let Code::Written(callee @ Callee::Closure { .. }) = code {
                let arguments = self.own_arguments(callee);
                self.work_out(callee.clone(), arguments);
            }
        }
    }

    fn call_written(&mut self, callee: &Callee, arguments: &[Type]) -> Outcome {
        let Some(function) = self.function(callee) else {
            // A value that is a function, such as `add = adder(1)`.
            let value = self.work_out(callee.clone(), Vec::new()).gives;
            return self.apply(&value, arguments.to_vec());
        };
        let takes = takes(function);
        if takes != arguments.len() {
            self.wrong_count(takes, arguments.len());
            return Outcome::broken();
        }
        self.work_out(callee.clone(), arguments.to_vec())
    }

    fn wrong_count(&mut self, takes: usize, gets: usize) {
        let values =
            |count: usize| if count == 1 { "1 value".to_string() } else { format!("{count} values") };
        let message = say!(format!("this function takes {}, but gets {}", values(takes), values(gets)));
        self.fault(self.frame().at, message);
    }

    fn call_signature(&mut self, place: usize, this: Option<&Type>, arguments: &[Type]) -> Outcome {
        let span = self.frame().at;
        let (module, signature) = self.signatures[place];
        if signature.takes.len() != arguments.len() {
            self.wrong_count(signature.takes.len(), arguments.len());
            return Outcome::broken();
        }
        for (given, wanted) in arguments.iter().zip(&signature.takes) {
            let wanted = self.written(module, wanted, this);
            self.want(span, given, &wanted, "what this function takes");
        }
        self.promised(module, signature, this)
    }

    /// What a written type of a function says about a call.
    fn promised(
        &mut self,
        module: usize,
        signature: &'p crate::ast::Signature,
        this: Option<&Type>,
    ) -> Outcome {
        let gives = self.written(module, &signature.gives, this);
        let mut fails = Failures::new();
        if let Some(ty) = &signature.fails {
            let ty = self.written(module, ty, this);
            fails.insert(if ty.is_nothing() { Reason::Plain } else { Reason::Type(ty) });
        }
        let outside = signature.effects.iter().map(|name| effect(&name.name)).collect();
        Outcome { gives, fails, outside }
    }

    fn native(&mut self, native: Native, arguments: &[Type]) -> Outcome {
        use Native::*;
        let request = || {
            let fields = ["body", "path", "verb"].map(|name| (Rc::from(name), Type::Text)).to_vec();
            Type::Record(Rc::new(Record { fields, open: None }))
        };
        let span = self.frame().at;
        if arguments.len() != native.takes() {
            self.wrong_count(native.takes(), arguments.len());
            return Outcome::broken();
        }
        let text = || Type::Text;
        let nothing = Type::nothing;
        let reason = |ty: Type| Failures::from([Reason::Type(ty)]);
        let no = Failures::new;
        let (wanted, gives, fails, outside): (Vec<Type>, Type, Failures, Option<&str>) = match native {
            Print => {
                let sent = self.frame().sent.first().copied().unwrap_or(span);
                self.printed(sent, &arguments[0]);
                (vec![], nothing(), no(), Some("terminal"))
            }
            Assert => (vec![], nothing(), no(), None),
            ListLen => {
                let sent = self.frame().sent.first().copied().unwrap_or(span);
                self.items(sent, &arguments[0]);
                (vec![], Type::Int, no(), None)
            }
            // It joins the texts of any map.
            Join => {
                let texts = match self.base(&arguments[0]) {
                    Type::Map(row) => Type::map(row.0.clone(), text()),
                    _ => Type::list(text()),
                };
                (vec![texts, text()], text(), no(), None)
            }
            TextLen => (vec![text()], Type::Int, no(), None),
            Split => (vec![text(), text()], Type::list(text()), no(), None),
            Chars => (vec![text()], Type::list(text()), no(), None),
            TextContains => (vec![text(), text()], nothing(), Failures::from([Reason::Plain]), None),
            ToInt => (vec![text()], Type::Int, reason(text()), None),
            ToNumber => (vec![text()], Type::Number, reason(text()), None),
            Divide => (vec![Type::Number, Type::Number], Type::Number, reason(text()), None),
            Remainder => {
                let ty = self.number_of(&[&arguments[0], &arguments[1]]);
                (vec![Type::Number, Type::Number], ty, reason(text()), None)
            }
            Round => (vec![Type::Number], Type::Int, no(), None),
            Abs => (vec![Type::Number], self.number_of(&[&arguments[0]]), no(), None),
            ReadLine => (vec![], text(), reason(text()), Some("terminal")),
            ReadFile => (vec![text()], text(), reason(text()), Some("file")),
            WriteFile => (vec![text(), text()], nothing(), reason(text()), Some("file")),
            Get => (vec![text()], text(), reason(text()), Some("net")),
            NextRequest => (vec![Type::Int], request(), no(), Some("server")),
            AnswerRequest => (vec![request(), Type::Int, text()], nothing(), no(), Some("server")),
        };
        let sent = self.frame().sent.clone();
        let only = wanted.len() == 1;
        for (at, (given, wanted)) in arguments.iter().zip(&wanted).enumerate() {
            let what = match at {
                _ if only => "what this function takes",
                0 => "the first value",
                1 => "the second value",
                _ => "the third value",
            };
            self.want(sent.get(at).copied().unwrap_or(span), given, wanted, what);
        }
        Outcome { gives, fails, outside: outside.map(effect).into_iter().collect() }
    }

    // --- methods

    fn method(&mut self, name: &'p Ident, ty: &Type, value: Span, arguments: Vec<Type>) -> Outcome {
        let span = self.frame().at;
        let ty = self.settled(ty);
        let with = |first: &Type| {
            let mut all = vec![first.clone()];
            all.extend(arguments.iter().cloned());
            all
        };
        let mut without = Vec::new();
        if let Type::Named(_) = ty
            && let Some((code, first)) = self.find_method(&ty, name)
        {
            return self.apply(&Type::function(code), with(&first));
        }
        let mut gives = Vec::new();
        let mut fails = Failures::new();
        let mut outside = Effects::new();
        for part in self.parts(&ty) {
            self.frame_mut().at = span;
            let outcome = match &part {
                Type::Never => Outcome::broken(),
                Type::Any => {
                    arguments.iter().for_each(|argument| self.try_out(argument));
                    Outcome { gives: Type::Any, ..Outcome::broken() }
                }
                Type::Unknown(unknown) => {
                    if let Some((module, signature)) = self.own_trait(&name.name) {
                        self.ask(unknown, Ask::Trait(Rc::from(name.name.as_str())));
                        self.promised(module, signature, Some(&part))
                    } else if let Some(first) = self.known_by_methods(unknown, &name.name) {
                        let (code, own) =
                            self.find_method(&first, name).expect("it was picked for its methods");
                        // Lists and maps work the same way, so it stays unknown which of them this is.
                        let is_items = matches!(first, Type::List(_)) && matches!(code, Code::Written(_));
                        self.apply(&Type::function(code), with(if is_items { &part } else { &own }))
                    } else if self.methods.contains(name.name.as_str()) {
                        arguments.iter().for_each(|argument| self.try_out(argument));
                        let given: Vec<Type> = arguments.iter().map(|ty| self.deep(ty)).collect();
                        let method: Rc<str> = Rc::from(name.name.as_str());
                        self.ask(unknown, Ask::Method(method.clone(), given.clone()));
                        self.open(Unknown::Method(unknown.clone(), method, given))
                    } else {
                        let message = say!("nothing in the program has a method `", name.name.as_str(), "`");
                        self.fault(name.span, message);
                        Outcome::broken()
                    }
                }
                _ => match self.find_method(&part, name) {
                    Some((code, first)) => self.apply(&Type::function(code), with(&first)),
                    None => {
                        without.push(part.clone());
                        Outcome::broken()
                    }
                },
            };
            gives.push(outcome.gives);
            fails.extend(outcome.fails);
            outside.extend(outcome.outside);
        }
        if !without.is_empty() {
            let without = if without.len() == gives.len() { ty.clone() } else { Type::joined(without) };
            let message = if self.own_trait(&name.name).is_some() {
                say!(&without, " doesn't keep the trait `", name.name.as_str(), "`")
            } else {
                say!(&without, " has no method `", name.name.as_str(), "`")
            };
            self.fault(name.span, message);
            self.about(value, &without);
        }
        if gives.is_empty() {
            return Outcome::broken();
        }
        Outcome { gives: self.join(gives), fails, outside }
    }

    /// What an unknown type is, if only one type in the program has all the methods that are called on
    /// it. For lists and maps together, this is a list of its items.
    fn known_by_methods(&mut self, unknown: &Rc<Unknown>, name: &'p str) -> Option<Type> {
        let uses = self.uses.entry(unknown.clone()).or_default();
        self.changed |= uses.methods.insert(name) && (uses.methods.len() > 1 || uses.items);
        let (called, items) = (uses.methods.clone(), uses.items);
        let mut fitting = Vec::new();
        let has = |of: Holder, name: &str| {
            self.program.from_library(of, name).is_some()
                || self.program.methods.iter().any(|method| method.of == of && method.name == name)
        };
        for (of, ty) in [
            (Holder::List, Type::list(Type::Any)),
            (Holder::Text, Type::Text),
            (Holder::Number, Type::Number),
        ] {
            if called.iter().all(|name| has(of, name)) && (!items || of == Holder::List) {
                fitting.push(ty);
            }
        }
        for id in 0..self.program.types.len() {
            let own = |name: &str| has(Holder::Type(TypeId(id)), name);
            // Without a method of its own, it counts as what it is made from.
            if !called.iter().any(|name| own(name)) {
                continue;
            }
            let base = match self.base(&Type::Named(id)) {
                Type::List(_) | Type::Map(_) => Some(Holder::List),
                Type::Text => Some(Holder::Text),
                Type::Int | Type::Number => Some(Holder::Number),
                _ => None,
            };
            if called.iter().all(|name| own(name) || base.is_some_and(|base| has(base, name))) {
                fitting.push(Type::Named(id));
            }
        }
        let [only] = &fitting[..] else { return None };
        if let Type::List(_) = only {
            self.ask(unknown, Ask::Items);
            return Some(Type::list(self.step_from(Unknown::Item(unknown.clone()))));
        }
        self.settle(unknown, only);
        Some(only.clone())
    }

    /// The trait with this name in the file that is worked on.
    fn own_trait(&self, name: &str) -> Option<(usize, &'p crate::ast::Signature)> {
        let module = self.frame().module;
        self.traits.get(&(module, name)).map(|signature| (module, *signature))
    }

    /// The method of a type, and the type that it gets first: what comes from a list or a map works on
    /// that.
    fn find_method(&mut self, ty: &Type, name: &'p Ident) -> Option<(Code, Type)> {
        let here = self.frame().module;
        let mut ty = self.settled(ty);
        let mut hidden = None;
        // Without a method of its own, a type has those of what it is made from.
        for _ in 0..DEEPEST {
            let of = match &ty {
                Type::Named(id) | Type::Variants(id) if *id < self.program.types.len() => {
                    Some(Holder::Type(TypeId(*id)))
                }
                Type::List(_) | Type::Map(_) => Some(Holder::List),
                Type::Text => Some(Holder::Text),
                Type::Int | Type::Number | Type::SomeNumber => Some(Holder::Number),
                _ => None,
            };
            match of.map_or(Found::Nothing, |of| self.program.find_method(here, of, &name.name)) {
                Found::One(method) => return self.candidate(method, ty, name),
                Found::Several(methods) => {
                    let files: Vec<String> = methods.iter().map(|(_, file)| self.file_name(*file)).collect();
                    let message = say!("`", name.name.as_str(), "` can mean the one in ", files.join(" or "));
                    self.fault(name.span, message);
                    return self.candidate(methods[0].0, ty, name);
                }
                Found::Hidden(method, file) => {
                    hidden.get_or_insert((method, file, ty.clone()));
                }
                Found::Nothing => {}
            }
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
        let (method, file, ty) = hidden?;
        let file = self.file_name(file);
        let message = say!("`", name.name.as_str(), "` is a trait of ", file, ", which isn't imported here");
        self.fault(name.span, message);
        self.candidate(method, ty, name)
    }

    fn file_name(&self, module: usize) -> String {
        format!("`{}`", self.program.modules[module].source.name)
    }

    fn candidate(&mut self, method: Candidate, ty: Type, name: &'p Ident) -> Option<(Code, Type)> {
        let code = match method {
            Candidate::Written(at) => {
                let info = &self.program.methods[at];
                if info.private && info.module != self.frame().module {
                    let holder = self.program.holder_name(info.of);
                    self.fault(name.span, say!("`", name.name.as_str(), "` is private in `", holder, "`"));
                }
                Code::Written(Callee::Method(at))
            }
            Candidate::Library(Meaning::Native(native)) => Code::Native(native),
            Candidate::Library(Meaning::Global { module, value }) => {
                Code::Written(Callee::Global { module, value })
            }
            Candidate::Library(_) => return None,
        };
        // A variant is sent as the whole type.
        let first = if let Type::Variants(id) = ty { Type::Named(id) } else { ty };
        Some((code, first))
    }
}

/// How many values a function takes.
pub(super) fn takes(function: &crate::ast::Function) -> usize {
    let choices = function.arms.iter().flat_map(|arm| &arm.choices);
    choices
        .filter_map(|choice| match choice {
            Choice::Value(patterns) | Choice::Failure(patterns) => Some(patterns.len()),
            Choice::AnyFailure(_) => None,
        })
        .next()
        .unwrap_or(1)
}

/// One `[key] -> value` that no loop collects is a map with one key.
pub(super) fn one_entry(ty: Type) -> Type {
    match ty {
        Type::Entry(entry) => Type::Map(entry),
        Type::Joined(parts) if parts.iter().any(|part| matches!(part, Type::Entry(_))) => {
            Type::joined(parts.iter().cloned().map(one_entry))
        }
        other => other,
    }
}

/// Whether nothing comes after the last attempt to fit a pattern.
fn ends_in_fits(value: &Expr) -> bool {
    match &value.kind {
        ExprKind::Fits { .. } => true,
        ExprKind::Or(_, last) => ends_in_fits(last),
        _ => false,
    }
}

pub(super) fn step_span(step: &Step) -> Span {
    match step {
        Step::Name { value, .. } | Step::Match { value, .. } | Step::Expr(value) => value.span,
        Step::Keyed { key, value } => key.span.to(value.span),
    }
}

/// Whether a loop leaves nothing out and gives each row the key that it had, so a list stays a list.
fn keeps_keys(steps: &[HeadStep], gives: &Gives) -> bool {
    let ([HeadStep::Loop { key, pattern, .. }], Gives::Keyed { key: given, .. }) = (steps, gives) else {
        return false;
    };
    let is_same = matches!(
        (&key.kind, &given.kind),
        (PatternKind::Name { name, ty: None }, ExprKind::Name(given)) if name.name == *given
    );
    is_same && takes_all(Some(pattern))
}
