//! Finds mistakes before a program runs, and works out all types in it.
//!
//! The checker runs the program with types instead of values. Every call works through the function
//! with the types of that call, and the result is kept in a table. When functions call themselves,
//! the table is used as it is, and all of the work is repeated until nothing in it changes.
//!
//! Every function is also worked out by itself, with unknown types for what it takes. What it does
//! with them says what it asks for: “anything that has a `price`”.
//!
//! The rules are in the document “Rostfri, how types are worked out”.

mod arms;
mod expressions;
mod fit;
mod origin;
mod report;
mod show;
mod types;

use std::collections::{BTreeSet, HashMap, HashSet};
use std::rc::Rc;

use crate::ast::{self, Both, Expr, ExprKind, Function, ItemKind, NodeId, Part, Row, Signature, TypeKind};
use crate::color;
use crate::diagnostic::{Diagnostic, Span};
use crate::interpreter::on_own_stack;
use crate::program::{Problem, Program};
use expressions::takes;
use report::{Fault, say};
use show::Hints;
pub use show::Insert;
use types::{Ask, Callee, Code, Effects, Failures, NamedId, Outcome, Reason, Slot, Type, Unknown};

/// How many different types a function may call itself with, one inside the other.
const DIFFERENT_CALLS: usize = 10;
/// The same when the types aren't known. After these, it gives what it gives the first time.
const DIFFERENT_OPEN_CALLS: usize = 4;
/// How many lists, maps and records can be inside each other in what a function gives.
const DEEPEST_RESULT: usize = 10;
/// How often all of the work is repeated at most.
const ROUNDS: usize = 30;

/// What the checker found.
pub struct Checked {
    pub problems: Vec<Problem>,
    /// The types inside the file that was asked for, in the order of their places.
    pub types: Vec<Insert>,
}

/// A file with the types that were worked out written into it.
pub fn show_types(source: &str, types: &[Insert], color: bool) -> String {
    let (start, end) = if color { ("\x1b[2;3m", "\x1b[22;23m") } else { ("«", "»") };
    let colors = if color { color::colors(source) } else { Vec::new() };
    let piece = |from: usize, to: usize| color::paint(source, Span::new(from, to), &colors);
    let mut out = String::new();
    let mut from = 0;
    let mut below: Vec<&Insert> = Vec::new();
    for insert in types {
        if let Some(line) = source[from..insert.at].find('\n') {
            out.push_str(&piece(from, from + line));
            from += line;
            show_below(&mut out, source, from, &mut below, start, end);
        }
        out.push_str(&piece(from, insert.at));
        from = insert.at;
        if insert.own_line {
            below.push(insert);
        } else {
            out.push_str(&format!("{start}{}{end}", insert.text));
        }
    }
    let line = source[from..].find('\n').unwrap_or(source.len() - from);
    out.push_str(&piece(from, from + line));
    from += line;
    show_below(&mut out, source, from, &mut below, start, end);
    out.push_str(&piece(from, source.len()));
    out
}

/// Writes what belongs under the line that ends at `at`.
fn show_below(out: &mut String, source: &str, at: usize, below: &mut Vec<&Insert>, start: &str, end: &str) {
    for insert in below.drain(..) {
        // As far in as the first line of the function.
        let before = &source[..insert.from];
        let line = &source[before.rfind('\n').map_or(0, |at| at + 1)..at];
        let margin = &line[..line.len() - line.trim_start().len()];
        for line in insert.text.lines() {
            out.push_str(&format!("\n{margin}{start}{line}{end}"));
        }
    }
}

/// Works out all types in a program.
pub fn check(program: &Program) -> Checked {
    on_own_stack(|| {
        let mut checker = Checker::new(program);
        let roots = checker.everything();
        let mut problems = checker.problems(&roots);
        problems.extend(checker.main_fails());
        Checked { problems, types: checker.inserts(program.modules.len() - 1) }
    })
}

/// A type with a name. Variants that are written inside another type get a name of their own, such as
/// `Order.delivery`.
struct Named<'p> {
    name: String,
    module: usize,
    definition: &'p ast::Type,
}

/// A function or a value, with the types that it is worked out for.
#[derive(Clone, Debug, PartialEq, Eq, Hash)]
struct Key {
    callee: Callee,
    arguments: Vec<Type>,
}

/// What was found in a function, for one [`Key`].
#[derive(Default)]
struct Work {
    faults: Vec<Fault>,
    needed: Vec<(Span, &'static str)>,
    needless: Vec<(Span, &'static str)>,
    /// What it calls, and where.
    calls: Vec<(Key, Span)>,
    hints: Hints,
    /// The type of every expression.
    types: HashMap<Span, Type>,
    /// The functions that are written inside it.
    closures: Vec<Callee>,
}

/// Something that is being worked out.
struct Frame {
    key: Key,
    module: usize,
    /// The value at the top of a file, or the method, that it is written in.
    home: Callee,
    /// The call that is being worked out.
    at: Span,
    /// The places of what that call sends.
    sent: Vec<Span>,
    fails: Failures,
    outside: Effects,
    work: Work,
}

struct Closure<'p> {
    function: &'p Function,
    home: Callee,
    /// The names from around it that it uses, by their places.
    uses: BTreeSet<usize>,
}

/// The methods of an unknown type that are called, and whether something goes through its items.
#[derive(Default)]
struct Uses<'p> {
    methods: BTreeSet<&'p str>,
    items: bool,
}

struct Checker<'p> {
    program: &'p Program<'p>,
    /// First the types of the program, in the same order, then those that are written inside others.
    named: Vec<Named<'p>>,
    /// The types inside others that got a name.
    hidden: HashMap<*const ast::Type, NamedId>,
    /// The type of each variant.
    owner: Vec<NamedId>,
    traits: HashMap<(usize, &'p str), &'p Signature>,
    /// All written types of functions that were used.
    signatures: Vec<(usize, &'p Signature)>,
    /// The names of all fields and methods in the program, for what is done with unknown types.
    fields: HashSet<&'p str>,
    methods: HashSet<&'p str>,
    closures: HashMap<(usize, NodeId), Closure<'p>>,

    // These stay from one round to the next.
    table: HashMap<Key, Outcome>,
    bound: HashMap<Rc<Unknown>, Type>,
    endless: HashSet<Key>,
    /// What is done with each unknown type anywhere, to find the types that it can be.
    uses: HashMap<Rc<Unknown>, Uses<'p>>,
    changed: bool,

    // These start again in every round.
    done: HashMap<Key, Work>,
    stack: Vec<Frame>,
    asks: HashMap<Rc<Unknown>, BTreeSet<Ask>>,
    /// The unknown functions whose failures are taken care of, and whether only a plain “no” is.
    can_fail: HashMap<Rc<Unknown>, bool>,
    /// The unknown functions that are called with a `!`.
    reaches_outside: HashSet<Rc<Unknown>>,

    /// How deep the comparison of two types is.
    depth: usize,
}

impl<'p> Checker<'p> {
    fn new(program: &'p Program<'p>) -> Self {
        let mut checker = Checker {
            program,
            named: Vec::new(),
            hidden: HashMap::new(),
            owner: Vec::new(),
            traits: HashMap::new(),
            signatures: Vec::new(),
            fields: HashSet::from(["verb", "path", "body"]),
            methods: HashSet::new(),
            closures: HashMap::new(),
            table: HashMap::new(),
            bound: HashMap::new(),
            endless: HashSet::new(),
            uses: HashMap::new(),
            changed: false,
            done: HashMap::new(),
            stack: Vec::new(),
            asks: HashMap::new(),
            can_fail: HashMap::new(),
            reaches_outside: HashSet::new(),
            depth: 0,
        };
        for info in &program.types {
            let mut definition = info.definition;
            if let TypeKind::Both(parts) = &definition.kind
                && let Some(Both::Type(first)) = parts.first()
            {
                definition = first;
            }
            checker.named.push(Named { name: info.name.to_string(), module: info.module, definition });
            checker.methods.extend(info.methods.iter().map(|method| method.name));
        }
        let mut variants = HashMap::new();
        for id in 0..checker.named.len() {
            checker.own_variants(id, &mut variants);
        }
        checker.owner = program
            .variants
            .iter()
            .map(|variant| variants.get(&(variant.module, variant.name)).copied().unwrap_or(0))
            .collect();
        for (place, module) in program.modules.iter().enumerate() {
            for item in &module.source.file.items {
                match &item.kind {
                    ItemKind::Trait { name, signature } => {
                        checker.traits.insert((place, &name.name), signature);
                        checker.methods.insert(&name.name);
                    }
                    ItemKind::Value { name, value } => {
                        if module.source.is_library {
                            checker.methods.insert(&name.name);
                        }
                        checker.names_in(value);
                    }
                    _ => {}
                }
            }
            for name in
                ["len", "join", "split", "chars", "contains", "to_int", "to_number", "divide", "remainder"]
            {
                checker.methods.insert(name);
            }
            checker.methods.extend(["round", "abs"]);
        }
        for info in &program.types {
            info.methods.iter().for_each(|method| checker.names_in(method.value));
        }
        checker
    }

    /// Finds the variants of a type, and gives a name to every type inside it that has some.
    fn own_variants(&mut self, id: NamedId, variants: &mut HashMap<(usize, &'p str), NamedId>) {
        let (module, definition) = (self.named[id].module, self.named[id].definition);
        let parts: Vec<&'p ast::Type> = match &definition.kind {
            TypeKind::Either(parts) => parts.iter().collect(),
            _ => vec![definition],
        };
        for part in parts {
            if let TypeKind::Variants(all) = &part.kind {
                for variant in all {
                    variants.insert((module, variant.name.name.as_str()), id);
                    if let Some(holds) = &variant.holds {
                        self.name_inside(id, &variant.name.name, holds, variants);
                    }
                }
            } else {
                self.names_inside(id, part, variants);
            }
        }
    }

    fn names_inside(
        &mut self,
        id: NamedId,
        ty: &'p ast::Type,
        variants: &mut HashMap<(usize, &'p str), NamedId>,
    ) {
        match &ty.kind {
            TypeKind::Product(rows) => {
                for row in rows {
                    match row {
                        Row::Field { name, ty, default, .. } => {
                            self.fields.insert(&name.name);
                            default.iter().for_each(|value| self.names_in(value));
                            self.name_inside(id, &name.name, ty, variants);
                        }
                        Row::Open { key, value } => {
                            self.name_inside(id, "key", key, variants);
                            self.name_inside(id, "value", value, variants);
                        }
                    }
                }
            }
            TypeKind::List(item) => self.name_inside(id, "item", item, variants),
            TypeKind::Either(parts) => parts.iter().for_each(|part| self.names_inside(id, part, variants)),
            _ => {}
        }
    }

    fn name_inside(
        &mut self,
        outer: NamedId,
        name: &str,
        ty: &'p ast::Type,
        variants: &mut HashMap<(usize, &'p str), NamedId>,
    ) {
        let has_variants = match &ty.kind {
            TypeKind::Variants(_) => true,
            TypeKind::Either(parts) => parts.iter().any(|part| matches!(part.kind, TypeKind::Variants(_))),
            _ => false,
        };
        if !has_variants {
            return self.names_inside(outer, ty, variants);
        }
        let id = self.named.len();
        let name = format!("{}.{name}", self.named[outer].name);
        self.named.push(Named { name, module: self.named[outer].module, definition: ty });
        self.hidden.insert(std::ptr::from_ref(ty), id);
        self.own_variants(id, variants);
    }

    /// Remembers the names of fields in records without a type.
    fn names_in(&mut self, expr: &'p Expr) {
        let mut found = Vec::new();
        expr.each(&mut |expr| {
            if let ExprKind::Record(parts) = &expr.kind {
                for part in parts {
                    if let Part::Named { path, .. } = part {
                        found.push(path[0].name.as_str());
                    }
                }
            }
        });
        self.fields.extend(found);
    }

    // --- all of the work

    /// Works out the whole program. Gives the places where the work starts.
    fn everything(&mut self) -> Vec<Key> {
        let modules = (0..self.program.modules.len()).filter(|module| !self.is_library(*module));
        let mut roots = Vec::new();
        let mut last = Vec::new();
        for module in modules {
            for (key, _) in self.own_keys(module) {
                let name = self.name_of(&key.callee);
                let is_start = name == "`main`" || name.starts_with("`test_");
                if is_start { last.push(key) } else { roots.push(key) }
            }
            roots.push(Key { callee: Callee::Promises { module }, arguments: Vec::new() });
        }
        roots.extend(last);
        for _ in 0..ROUNDS {
            self.changed = false;
            self.done.clear();
            self.asks.clear();
            self.can_fail.clear();
            self.reaches_outside.clear();
            for root in &roots {
                self.work_out(root.callee.clone(), root.arguments.clone());
            }
            self.unused_functions();
            if !self.changed {
                break;
            }
        }
        roots.iter().map(|root| self.settled_key(root)).collect()
    }

    /// The functions, the values and the methods in a file, each with its place. What a
    /// function takes is unknown.
    fn own_keys(&self, module: usize) -> Vec<(Key, Span)> {
        let mut keys = Vec::new();
        let mut add = |callee: Callee, span: Span| {
            let arguments = self.own_arguments(&callee);
            keys.push((self.settled_key(&Key { callee, arguments }), span));
        };
        for (value, info) in self.program.modules[module].values.iter().enumerate() {
            add(Callee::Global { module, value }, info.name.span.to(info.value.span));
        }
        for (ty, info) in self.program.types.iter().enumerate().filter(|(_, info)| info.module == module) {
            for (method, info) in info.methods.iter().enumerate() {
                add(Callee::Method { ty, method }, info.value.span);
            }
        }
        keys
    }

    /// Unknown types that have been settled since stand in the table as what they are.
    fn settled_key(&self, key: &Key) -> Key {
        let arguments = key.arguments.iter().map(|ty| self.settled(ty)).collect();
        Key { callee: key.callee.clone(), arguments }
    }

    fn own_arguments(&self, callee: &Callee) -> Vec<Type> {
        let takes = self.function(callee).map_or(0, takes);
        let mut arguments: Vec<Type> = (0..takes)
            .map(|at| Type::Unknown(Rc::new(Unknown::Parameter { of: callee.clone(), at })))
            .collect();
        if let (Callee::Method { ty, .. }, Some(first)) = (callee, arguments.first_mut()) {
            *first = Type::Named(*ty);
        }
        arguments
    }

    /// A function inside another one that nothing has called is worked out as well.
    fn unused_functions(&mut self) {
        let mut all: Vec<(usize, NodeId)> = self.closures.keys().copied().collect();
        all.sort();
        for place in all {
            let called = self.done.keys().any(
                |key| matches!(&key.callee, Callee::Closure { module, id, .. } if (*module, *id) == place),
            );
            if called || self.is_library(place.0) {
                continue;
            }
            let made = self.done.iter().find_map(|(key, work)| {
                let callee = work.closures.iter().find(
                    |callee| matches!(callee, Callee::Closure { module, id, .. } if (*module, *id) == place),
                )?;
                Some((key.clone(), callee.clone()))
            });
            if let Some((maker, callee)) = made {
                let arguments = self.own_arguments(&callee);
                self.work_out(callee.clone(), arguments.clone());
                let span = self.closures[&place].function.span;
                let key = self.settled_key(&Key { callee, arguments });
                self.done.get_mut(&maker).expect("it was found there").calls.push((key, span));
            }
        }
    }

    /// `main` has nobody to pass a failure on to.
    fn main_fails(&self) -> Option<Problem> {
        let module = self.program.modules.len() - 1;
        let value = self.program.modules[module].values.iter().position(|value| value.name.name == "main")?;
        let callee = Callee::Global { module, value };
        let fails = &self.table.get(&Key { callee, arguments: Vec::new() })?.fails;
        let shown = self.failures(fails, &mut show::Letters::default())?;
        let with = if shown == "()" { "without a reason".to_string() } else { format!("with `{shown}`") };
        let name = self.program.modules[module].values[value].name;
        let error = Diagnostic::new(name.span, format!("`main` can fail {with}"))
            .help("nobody calls `main`, so it has to take care of every failure");
        Some(self.problem_at(module, error, Vec::new()))
    }

    // --- one piece of work

    fn frame(&self) -> &Frame {
        self.stack.last().expect("something is being worked out")
    }

    fn frame_mut(&mut self) -> &mut Frame {
        self.stack.last_mut().expect("something is being worked out")
    }

    fn ask(&mut self, unknown: &Rc<Unknown>, ask: Ask) {
        if matches!(ask, Ask::Items | Ask::Keys | Ask::Lookup(_)) {
            let uses = self.uses.entry(unknown.clone()).or_default();
            // A method that was called before this may be clear now.
            self.changed |= !uses.items && !uses.methods.is_empty();
            uses.items = true;
        }
        self.asks.entry(unknown.clone()).or_default().insert(ask);
    }

    /// The code of a function. Nothing if it is a value.
    fn function(&self, callee: &Callee) -> Option<&'p Function> {
        let value = match callee {
            Callee::Global { module, value } => self.program.modules[*module].values[*value].value,
            Callee::Method { ty, method } => self.program.types[*ty].methods[*method].value,
            Callee::Closure { module, id, .. } => return Some(self.closures[&(*module, *id)].function),
            Callee::Promises { .. } => return None,
        };
        if let ExprKind::Function(function) = &value.kind { Some(function) } else { None }
    }

    fn module_of(&self, callee: &Callee) -> usize {
        match callee {
            Callee::Global { module, .. } | Callee::Closure { module, .. } | Callee::Promises { module } => {
                *module
            }
            Callee::Method { ty, .. } => self.program.types[*ty].module,
        }
    }

    fn name_of(&self, callee: &Callee) -> String {
        match callee {
            Callee::Global { module, value } => {
                format!("`{}`", self.program.modules[*module].values[*value].name.name)
            }
            Callee::Method { ty, method } => {
                let info = &self.program.types[*ty];
                format!("`{}.{}`", info.name, info.methods[*method].name)
            }
            Callee::Closure { .. } => "this function".to_string(),
            Callee::Promises { .. } => "this file".to_string(),
        }
    }

    /// Works out a function for these types, or a value.
    fn work_out(&mut self, callee: Callee, arguments: Vec<Type>) -> Outcome {
        let arguments: Vec<Type> = arguments.iter().map(|ty| self.deep(ty)).collect();
        let key = Key { callee, arguments };
        if let Some(caller) = self.stack.last_mut() {
            let at = caller.at;
            caller.work.calls.push((key.clone(), at));
        }
        let known = self.table.get(&key).cloned();
        if self.done.contains_key(&key) || self.stack.iter().any(|frame| frame.key == key) {
            return known.unwrap_or_else(Outcome::never);
        }
        let mut same: Vec<Key> = Vec::new();
        for frame in &self.stack {
            if frame.key.callee.same_code(&key.callee) && !same.contains(&frame.key) {
                same.push(frame.key.clone());
            }
        }
        let around =
            if let Callee::Closure { around, .. } = &key.callee { around.clone() } else { Rc::from([]) };
        let is_open =
            key.arguments.iter().chain(around.iter().map(|slot| &slot.ty)).any(|ty| self.has_unknown(ty));
        // A few rounds show that what starts as an empty list or as an `int` becomes something else. What
        // an unknown function gives stays unknown, however often it is called.
        let from_unknown =
            |ty: &Type| matches!(ty, Type::Unknown(unknown) if matches!(**unknown, Unknown::Call(..)));
        let enough = if key.arguments.iter().any(from_unknown) { 2 } else { DIFFERENT_OPEN_CALLS };
        if is_open && same.len() >= enough {
            // More could come, and a mistake must not be seen where there is none.
            return Outcome { gives: Type::Any, ..Outcome::broken() };
        }
        if same.len() >= DIFFERENT_CALLS {
            self.fault(
                self.frame().at,
                say!(self.name_of(&key.callee), " calls itself with a new type every time"),
            );
            return Outcome::broken();
        }

        let home = match &key.callee {
            Callee::Closure { module, id, .. } => self.closures[&(*module, *id)].home.clone(),
            other => other.clone(),
        };
        self.stack.push(Frame {
            module: self.module_of(&key.callee),
            key: key.clone(),
            home,
            at: Span::new(0, 0),
            sent: Vec::new(),
            fails: Failures::new(),
            outside: Effects::new(),
            work: Work::default(),
        });
        let gives = self.gives(&key);
        if depth(&gives) > DEEPEST_RESULT {
            self.endless.insert(key.clone());
        }
        let gives = if self.endless.contains(&key) {
            self.fault(self.place_of(&key.callee), say!("the type of what this gives never ends"));
            Type::Never
        } else {
            gives
        };
        let frame = self.stack.pop().expect("it was pushed above");
        let outcome = Outcome { gives, fails: frame.fails, outside: frame.outside };
        self.done.insert(key.clone(), frame.work);
        if known.as_ref() != Some(&outcome) {
            self.table.insert(key, outcome.clone());
            self.changed = true;
        }
        outcome
    }

    /// The place that stands for a whole function in an error.
    fn place_of(&self, callee: &Callee) -> Span {
        match callee {
            Callee::Global { module, value } => self.program.modules[*module].values[*value].name.span,
            Callee::Closure { module, id, .. } => self.closures[&(*module, *id)].function.span,
            Callee::Method { ty, method } => self.program.types[*ty].methods[*method].value.span,
            Callee::Promises { .. } => Span::new(0, 0),
        }
    }

    fn gives(&mut self, key: &Key) -> Type {
        if let Callee::Promises { module } = key.callee {
            self.promises(module);
            return Type::nothing();
        }
        if let Some(function) = self.function(&key.callee) {
            let mut env = match &key.callee {
                Callee::Closure { around, .. } => around.to_vec(),
                _ => Vec::new(),
            };
            let place = self.place_of(&key.callee);
            let (ty, _) = self.arms(place, &function.arms, &key.arguments, None, &mut env, true);
            let ty = self.deep(&ty);
            return expressions::one_entry(ty);
        }
        let value = match &key.callee {
            Callee::Global { module, value } => self.program.modules[*module].values[*value].value,
            Callee::Method { ty, method } => self.program.types[*ty].methods[*method].value,
            _ => return Type::Never,
        };
        let ty = self.sure(value, &mut Vec::new());
        self.deep(&ty)
    }

    /// A function that is written inside another one.
    fn closure(&mut self, expr: &'p Expr, function: &'p Function, env: &[Slot]) -> Type {
        let module = self.frame().module;
        let home = self.frame().home.clone();
        if !self.closures.contains_key(&(module, expr.id)) {
            let mut uses = BTreeSet::new();
            expr.each(&mut |inside| {
                if let Some(crate::program::Meaning::Local(place)) =
                    self.program.modules[module].meaning(inside.id)
                {
                    uses.insert(place);
                }
            });
            self.closures.insert((module, expr.id), Closure { function, home, uses });
        }
        let mut around = Vec::with_capacity(env.len());
        for (place, slot) in env.iter().enumerate() {
            let used = self.closures[&(module, expr.id)].uses.contains(&place);
            around.push(match used {
                true => Slot { ty: self.deep(&slot.ty), sent: slot.sent },
                false => Slot { ty: Type::Never, sent: false },
            });
        }
        let callee = Callee::Closure { module, id: expr.id, around: around.into() };
        self.frame_mut().work.closures.push(callee.clone());
        Type::function(Code::Written(callee))
    }

    /// Default values must fit their fields, and methods must keep what their traits promise.
    fn promises(&mut self, module: usize) {
        for id in 0..self.named.len() {
            if self.named[id].module == module {
                self.defaults(module, self.named[id].definition);
            }
        }
        for (ty, info) in self.program.types.iter().enumerate().filter(|(_, info)| info.module == module) {
            for (at, method) in info.methods.iter().enumerate() {
                let Some(file) = method.keeps else { continue };
                let Some(signature) = self.traits.get(&(file, method.name)).copied() else { continue };
                let this = Type::Named(ty);
                let takes: Vec<Type> =
                    signature.takes.iter().map(|ty| self.written(file, ty, Some(&this))).collect();
                let span = method.value.span;
                self.frame_mut().at = span;
                let code = Type::function(Code::Written(Callee::Method { ty, method: at }));
                let outcome = self.apply(&code, takes);
                let promised = self.written(file, &signature.gives, Some(&this));
                let name = method.name;
                self.want(span, &outcome.gives, &promised, &format!("what the trait `{name}` gives"));
                let allowed = signature.fails.as_ref().map(|ty| self.written(file, ty, Some(&this)));
                let too_much: Failures = outcome
                    .fails
                    .iter()
                    .filter(|reason: &&Reason| !self.may_fail(reason, allowed.as_ref()))
                    .cloned()
                    .collect();
                if !too_much.is_empty() {
                    self.fault(
                        span,
                        say!("this can fail", &too_much, ", and the trait `", name, "` doesn't say so"),
                    );
                }
                let outside: Effects = outcome
                    .outside
                    .iter()
                    .filter(|effect| {
                        matches!(effect, types::Effect::Known(name)
                            if !signature.effects.iter().any(|allowed| *allowed.name == **name))
                    })
                    .cloned()
                    .collect();
                if !outside.is_empty() {
                    let message = say!(
                        "this reaches outside the program",
                        &outside,
                        ", and the trait `",
                        name,
                        "` doesn't say so"
                    );
                    self.fault(span, message);
                }
            }
        }
    }

    fn defaults(&mut self, module: usize, ty: &'p ast::Type) {
        match &ty.kind {
            TypeKind::Product(rows) => {
                for row in rows {
                    let Row::Field { name, ty, default, .. } = row else { continue };
                    if let Some(default) = default {
                        let given = self.sure(default, &mut Vec::new());
                        let wanted = self.written(module, ty, None);
                        self.want(default.span, &given, &wanted, &format!("`{}`", name.name));
                    }
                    if !self.hidden.contains_key(&std::ptr::from_ref(ty)) {
                        self.defaults(module, ty);
                    }
                }
            }
            TypeKind::Variants(variants) => {
                variants
                    .iter()
                    .filter_map(|variant| variant.holds.as_ref())
                    .for_each(|ty| self.defaults(module, ty));
            }
            TypeKind::Either(parts) => parts.iter().for_each(|ty| self.defaults(module, ty)),
            _ => {}
        }
    }
}

/// The expression of something that is sent to a function.
fn takes_values(part: &Part) -> Option<&Expr> {
    if let Part::Value(value) = part { Some(value) } else { None }
}

/// How many lists, maps and records are inside each other.
fn depth(ty: &Type) -> usize {
    match ty {
        Type::List(item) => 1 + depth(item),
        Type::Map(both) | Type::Entry(both) => 1 + depth(&both.0).max(depth(&both.1)),
        Type::Record(record) => 1 + record.fields.iter().map(|(_, ty)| depth(ty)).max().unwrap_or(0),
        Type::Joined(parts) => parts.iter().map(depth).max().unwrap_or(0),
        _ => 0,
    }
}
