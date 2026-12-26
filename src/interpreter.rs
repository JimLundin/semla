//! Runs a program by walking through its syntax tree.
//!
//! A failure in a program is an ordinary thing: it goes outwards until something catches it. A
//! [`Stop::Mistake`] is an error in the program itself, which nothing in it can catch. Most of them
//! are what a type checker would find before the program runs.

use std::collections::BTreeMap;
use std::rc::Rc;

use crate::ast::{
    Arm, Body, Both, Choice, Expr, ExprKind, HeadStep, Ident, ListPattern, Operator, Otherwise, Outcome,
    Part, Pattern, PatternKind, Row, Step, TextPart, Type, TypeKind,
};
use crate::diagnostic::{Diagnostic, Span};
use crate::number::Number;
use crate::program::{Fields, LIST, MATH, Meaning, Native, Problem, Program, Shape, TEXT, TypeId, fields};
use crate::value::{Function, List, Product, Value, Variant, Wrapped};
use crate::world::{Request, World};

/// The stack that a program runs on. Calls inside calls use it up; calls on a last line don't.
const STACK: usize = 1 << 30;
/// How much of it stays free for what happens inside one call.
const STACK_RESERVE: usize = 1 << 20;
/// A list is held in memory as a whole.
const LONGEST_RANGE: i64 = 10_000_000;

/// Why something gave no value.
enum Stop<'p> {
    /// A failure that can still be caught. Without a reason, it is a plain "no".
    Failure {
        reason: Option<Value<'p>>,
        span: Span,
    },
    /// A failure marked with `?`. It leaves the function, and nothing in it can catch it.
    Leave {
        reason: Option<Value<'p>>,
    },
    Mistake(Box<Mistake>),
    /// The world has ended the program.
    End,
}

struct Mistake {
    module: usize,
    diagnostic: Diagnostic,
}

type Result<'p, T> = std::result::Result<T, Stop<'p>>;

/// What a test gave, or the reason why it failed.
type Tested<'p, T> = std::result::Result<T, Value<'p>>;

/// What an expression gave: a value, or a call that is left to do. Such a call is on the last line of
/// a function, so it can take the place of that function and needs no memory of its own.
enum Done<'p> {
    Value(Value<'p>),
    Call(Call<'p>),
}

/// A `for`, or what is left of it after some of its steps.
#[derive(Clone, Copy)]
struct Repeated<'p> {
    steps: &'p [HeadStep],
    gives: &'p Outcome,
    otherwise: Option<&'p Otherwise>,
}

struct Call<'p> {
    function: Function<'p>,
    arguments: Vec<Value<'p>>,
    span: Span,
    /// It has a `?`, so its failure is passed on.
    marked: bool,
}

/// A function that is running.
struct Scope<'p> {
    module: usize,
    /// The values of the names, in the order in which the names were found in the file.
    values: Vec<Value<'p>>,
}

/// The value at the top of a file, which is worked out once.
#[derive(Clone)]
enum Global<'p> {
    Waiting,
    Started,
    Ready(Value<'p>),
}

/// Runs `main`. An error is a mistake in the program, or a failure that `main` didn't take care of.
pub fn run(program: &Program, world: &mut (dyn World + Send)) -> std::result::Result<(), Problem> {
    on_own_stack(|| {
        let mut interpreter = Interpreter::new(program, world);
        interpreter.start()?;
        interpreter.call_top("main")
    })
}

/// Runs every function whose name starts with `test_`, and gives its name and what went wrong.
pub fn test(
    program: &Program,
    world: &mut (dyn World + Send),
) -> std::result::Result<Vec<(String, Option<Problem>)>, Problem> {
    on_own_stack(|| {
        let mut interpreter = Interpreter::new(program, world);
        interpreter.start()?;
        let values = &interpreter.entry().values;
        let tests: Vec<String> =
            values.iter().map(|v| v.name.name.clone()).filter(|name| name.starts_with("test_")).collect();
        Ok(tests.into_iter().map(|name| (name.clone(), interpreter.call_top(&name).err())).collect())
    })
}

/// Deep calls need far more stack than a thread usually has.
pub(crate) fn on_own_stack<T: Send>(run: impl FnOnce() -> T + Send) -> T {
    std::thread::scope(|scope| {
        let thread = std::thread::Builder::new().stack_size(STACK).spawn_scoped(scope, run);
        match thread.expect("there is room for one more thread").join() {
            Ok(result) => result,
            Err(panic) => std::panic::resume_unwind(panic),
        }
    })
}

/// Where the stack is now.
fn stack_position() -> usize {
    let here = 0u8;
    std::ptr::from_ref(&here) as usize
}

struct Interpreter<'a, 'p> {
    program: &'p Program<'p>,
    world: &'a mut (dyn World + Send),
    globals: Vec<Vec<Global<'p>>>,
    stack_start: usize,
}

impl<'a, 'p> Interpreter<'a, 'p> {
    fn new(program: &'p Program<'p>, world: &'a mut (dyn World + Send)) -> Self {
        let globals =
            program.modules.iter().map(|module| vec![Global::Waiting; module.values.len()]).collect();
        Interpreter { program, world, globals, stack_start: stack_position() }
    }

    fn entry(&self) -> &'p crate::program::Module<'p> {
        self.program.modules.last().expect("the library is always there")
    }

    /// Works out the values at the top of all files.
    fn start(&mut self) -> std::result::Result<(), Problem> {
        for module in 0..self.globals.len() {
            for value in 0..self.globals[module].len() {
                let span = self.program.modules[module].values[value].value.span;
                if let Err(stop) = self.global(module, value, module, span) {
                    self.ended(stop, module, "this value")?;
                }
            }
        }
        Ok(())
    }

    /// Calls a function of the file that is run.
    fn call_top(&mut self, name: &str) -> std::result::Result<(), Problem> {
        let module = self.globals.len() - 1;
        let entry = self.entry();
        let Some(value) = entry.values.iter().position(|value| value.name.name == name) else {
            let error = Diagnostic::new(Span::new(0, 0), format!("this file has no `{name}`"))
                .help(format!("a program starts with `export {name} = () => ..`"));
            return Err(self.problem(module, error));
        };
        let span = entry.values[value].name.span;
        let result = match self.global(module, value, module, span) {
            Ok(Value::Function(function)) => self.call(module, function, Vec::new(), span),
            Ok(_) => Err(self.mistake(module, span, format!("`{name}` has to be a function"))),
            Err(stop) => Err(stop),
        };
        match result {
            Ok(_) => Ok(()),
            Err(stop) => self.ended(stop, module, &format!("`{name}`")),
        }
    }

    fn ended(&self, stop: Stop<'p>, module: usize, what: &str) -> std::result::Result<(), Problem> {
        match stop {
            Stop::End => Ok(()),
            Stop::Mistake(mistake) => Err(self.problem(mistake.module, mistake.diagnostic)),
            Stop::Failure { reason, span } => {
                let message = format!("{what} failed{}", self.because(&reason));
                Err(self
                    .problem(module, Diagnostic::new(span, message).help("take care of every failure in it")))
            }
            Stop::Leave { reason } => {
                let message = format!("{what} failed{}", self.because(&reason));
                Err(self.problem(module, Diagnostic::new(Span::new(0, 0), message)))
            }
        }
    }

    fn problem(&self, module: usize, diagnostic: Diagnostic) -> Problem {
        let source = self.program.modules[module].source;
        Problem {
            path: source.path.as_str().into(),
            text: source.text.as_str().into(),
            diagnostic,
            notes: Vec::new(),
        }
    }

    fn because(&self, reason: &Option<Value<'p>>) -> String {
        reason.as_ref().map_or(String::new(), |reason| format!(" with {}", reason.written(self.program)))
    }

    fn mistake(&self, module: usize, span: Span, message: impl Into<String>) -> Stop<'p> {
        wrong(module, Diagnostic::new(span, message))
    }

    fn describe(&self, value: &Value<'p>) -> String {
        value.describe(self.program)
    }

    /// The value at the top of a file. It is worked out when it is first needed.
    fn global(&mut self, module: usize, value: usize, from: usize, span: Span) -> Result<'p, Value<'p>> {
        match &self.globals[module][value] {
            Global::Ready(ready) => return Ok(ready.clone()),
            Global::Started => {
                let name = &self.program.modules[module].values[value].name.name;
                return Err(self.mistake(
                    from,
                    span,
                    format!("`{name}` needs its own value to be worked out"),
                ));
            }
            Global::Waiting => {}
        }
        self.globals[module][value] = Global::Started;
        let mut scope = Scope { module, values: Vec::new() };
        let ready = self.eval(&mut scope, self.program.modules[module].values[value].value)?;
        self.globals[module][value] = Global::Ready(ready.clone());
        Ok(ready)
    }

    // --- calls

    fn call(
        &mut self,
        from: usize,
        function: Function<'p>,
        arguments: Vec<Value<'p>>,
        span: Span,
    ) -> Result<'p, Value<'p>> {
        if self.stack_start.abs_diff(stack_position()) > STACK - STACK_RESERVE {
            return Err(wrong(
                from,
                Diagnostic::new(span, "too many calls are waiting for each other").help(
                    "does this function ever stop calling itself? A call on the last line can go on forever",
                ),
            ));
        }
        let mut next = Call { function, arguments, span, marked: true };
        // Where the function that is running now stands, and the last call without a `?` on the way here.
        let mut module = from;
        let mut unmarked: Option<(usize, Span)> = None;
        loop {
            let (result, inside) = match next.function {
                Function::Native(native) => (self.native(native, next.arguments, next.span, module), module),
                Function::Written { module: inside, function, around } => {
                    let mut scope = Scope { module: inside, values: around.to_vec() };
                    let result = self.enter(&mut scope, function, next.arguments, next.span, module);
                    (result, inside)
                }
            };
            let failed = match result {
                Ok(Done::Value(value)) => return Ok(one_entry(value)),
                Ok(Done::Call(call)) => {
                    if !call.marked {
                        unmarked = Some((inside, call.span));
                    }
                    module = inside;
                    next = call;
                    continue;
                }
                Err(stop) => stop,
            };
            let reason = match failed {
                Stop::Leave { reason } => reason,
                Stop::Failure { reason, span: place } => {
                    return Err(self.at_caller(from, span, self.not_taken(inside, place, &reason)));
                }
                Stop::Mistake(mistake) => return Err(self.at_caller(from, span, Stop::Mistake(mistake))),
                Stop::End => return Err(Stop::End),
            };
            if let Some((module, place)) = unmarked {
                return Err(self.at_caller(from, span, self.not_taken(module, place, &reason)));
            }
            return Err(Stop::Failure { reason, span });
        }
    }

    fn not_taken(&self, module: usize, span: Span, reason: &Option<Value<'p>>) -> Stop<'p> {
        let message = format!("this failed{}, and nothing takes care of it", self.because(reason));
        wrong(
            module,
            Diagnostic::new(span, message)
                .help("pass it on with `?`, give another value with `or`, or take care of it in arms"),
        )
    }

    /// A mistake that shows in the library was made by whoever called it.
    fn at_caller(&self, from: usize, span: Span, stop: Stop<'p>) -> Stop<'p> {
        let library = |module: usize| self.program.modules[module].source.is_library;
        match stop {
            Stop::Mistake(mut mistake) if library(mistake.module) && !library(from) => {
                mistake.module = from;
                mistake.diagnostic.span = span;
                mistake.diagnostic.help = None;
                Stop::Mistake(mistake)
            }
            other => other,
        }
    }

    /// Runs a function up to its last call. `from` is the file with the call.
    fn enter(
        &mut self,
        scope: &mut Scope<'p>,
        function: &'p crate::ast::Function,
        arguments: Vec<Value<'p>>,
        span: Span,
        from: usize,
    ) -> Result<'p, Done<'p>> {
        let takes = function.arms.iter().flat_map(|arm| &arm.choices).find_map(|choice| match choice {
            Choice::Value(patterns) => Some(patterns.len()),
            _ => None,
        });
        if let Some(takes) = takes
            && takes != arguments.len()
        {
            let values =
                |count: usize| if count == 1 { "1 value".to_string() } else { format!("{count} values") };
            let message =
                format!("this function takes {}, but gets {}", values(takes), values(arguments.len()));
            return Err(self.mistake(from, span, message));
        }
        let Some(body) = self.choose(scope, &function.arms, &arguments, false, span, from)? else {
            let shown: Vec<String> = arguments.iter().map(|value| value.written(self.program)).collect();
            return Err(self.mistake(from, span, format!("no arm fits {}", shown.join(", "))));
        };
        self.body(scope, body, true)
    }

    /// Finds the arm that fits, and adds the names of its pattern. An arm with `else` only gets what
    /// the others leave.
    fn choose(
        &mut self,
        scope: &mut Scope<'p>,
        arms: &'p [Arm],
        values: &[Value<'p>],
        failed: bool,
        span: Span,
        from: usize,
    ) -> Result<'p, Option<&'p Body>> {
        let names = scope.values.len();
        for with_else in [false, true] {
            let mut found: Option<(&'p Arm, Vec<Value<'p>>)> = None;
            for arm in arms.iter().filter(|arm| arm.is_else == with_else) {
                let fits = arm.choices.is_empty() && !failed
                    || arm.choices.iter().any(|choice| {
                        scope.values.truncate(names);
                        match choice {
                            Choice::Value(patterns) if !failed => self.all_fit(scope, patterns, values),
                            Choice::Failure(patterns) if failed => self.all_fit(scope, patterns, values),
                            Choice::AnyFailure(_) => failed,
                            _ => false,
                        }
                    });
                let named = scope.values.split_off(names);
                if !fits {
                    continue;
                }
                if found.is_some() {
                    let shown: Vec<String> = values.iter().map(|value| value.written(self.program)).collect();
                    let error = Diagnostic::new(span, format!("two arms fit {}", shown.join(", ")))
                        .help("write `else` before the one that takes what the other leaves");
                    return Err(wrong(from, error));
                }
                found = Some((arm, named));
            }
            if let Some((arm, named)) = found {
                scope.values.extend(named);
                return Ok(Some(&arm.body));
            }
        }
        Ok(None)
    }

    fn body(&mut self, scope: &mut Scope<'p>, body: &'p Body, last: bool) -> Result<'p, Done<'p>> {
        let (end, steps) = body.steps.split_last().expect("a body is never empty");
        for step in steps {
            match step {
                Step::Name { value, .. } => {
                    let value = self.eval(scope, value)?;
                    scope.values.push(value);
                }
                Step::Match { pattern, value } => {
                    let value = self.eval(scope, value)?;
                    if !self.fits(scope, pattern, &value) {
                        let message = "this value doesn't fit the pattern";
                        return Err(self.mistake(scope.module, pattern.span, message));
                    }
                }
                Step::Keyed { key, value } => {
                    self.eval(scope, key)?;
                    self.eval(scope, value)?;
                }
                Step::Expr(value) => {
                    self.eval(scope, value)?;
                }
            }
        }
        match end {
            Step::Name { value, .. } | Step::Match { value, .. } => self.run(scope, value, last),
            Step::Keyed { key, value } => Ok(Done::Value(self.entry_of(scope, key, value)?)),
            Step::Expr(value) => self.run(scope, value, last),
        }
    }

    fn entry_of(&mut self, scope: &mut Scope<'p>, key: &'p Expr, value: &'p Expr) -> Result<'p, Value<'p>> {
        let key = self.data(scope, key)?;
        let value = self.data(scope, value)?;
        Ok(Value::Entry(Rc::new((key, value))))
    }

    // --- expressions

    fn eval(&mut self, scope: &mut Scope<'p>, expr: &'p Expr) -> Result<'p, Value<'p>> {
        self.eval_or_entry(scope, expr).map(one_entry)
    }

    /// As `eval`, but `[key] = value` in an arm stays as it is, for a loop.
    fn eval_or_entry(&mut self, scope: &mut Scope<'p>, expr: &'p Expr) -> Result<'p, Value<'p>> {
        let done = self.run(scope, expr, false)?;
        self.finish(scope.module, done)
    }

    fn finish(&mut self, module: usize, done: Done<'p>) -> Result<'p, Value<'p>> {
        match done {
            Done::Value(value) => Ok(value),
            Done::Call(call) => self.call(module, call.function, call.arguments, call.span),
        }
    }

    /// A value that can stand in a field, a list or a map.
    fn data(&mut self, scope: &mut Scope<'p>, expr: &'p Expr) -> Result<'p, Value<'p>> {
        let value = self.eval(scope, expr)?;
        if value.is_function() {
            let error = Diagnostic::new(expr.span, "a function can't be stored")
                .help("functions can be named and passed on, but they aren't data");
            return Err(wrong(scope.module, error));
        }
        Ok(value)
    }

    fn number(&mut self, scope: &mut Scope<'p>, expr: &'p Expr) -> Result<'p, Number> {
        let value = self.eval(scope, expr)?;
        match value.plain() {
            Value::Number(number) => Ok(number.clone()),
            other => {
                let message = format!("a number is needed here, but this is {}", self.describe(other));
                Err(self.mistake(scope.module, expr.span, message))
            }
        }
    }

    /// Works out an expression. If it is the last thing in a function, a call can be left to do.
    fn run(&mut self, scope: &mut Scope<'p>, expr: &'p Expr, last: bool) -> Result<'p, Done<'p>> {
        let value = match &expr.kind {
            ExprKind::Number(written) => match Number::parse(written) {
                Some(number) => Value::Number(number),
                None => return Err(self.mistake(scope.module, expr.span, "this number is too long")),
            },
            ExprKind::Text(parts) => self.text(scope, parts)?,
            ExprKind::Name(_) | ExprKind::Constructor(_) => self.name(scope, expr)?,
            ExprKind::Record(parts) => {
                let (fields, entries) = self.parts(scope, parts, expr.span)?;
                Value::product(fields, entries)
            }
            ExprKind::List(parts) => self.list(scope, parts)?,
            ExprKind::Access { value, name } => {
                if self.meaning(scope, expr).is_some() {
                    self.name(scope, expr)?
                } else {
                    let value = self.eval(scope, value)?;
                    self.field(scope.module, &value, name)?
                }
            }
            ExprKind::Call { function, effect, arguments } => {
                return self.prepare(scope, expr.span, function, *effect, arguments, last);
            }
            ExprKind::Lookup { map, key } => self.lookup(scope, expr, map, key)?,
            ExprKind::Negate(value) => Value::Number(self.number(scope, value)?.negate()),
            ExprKind::Binary { operator, left, right } => self.binary(scope, expr, *operator, left, right)?,
            ExprKind::Not(value) => match self.test(scope, value)? {
                Ok(_) => return Err(no(expr.span)),
                Err(_) => Value::nothing(),
            },
            ExprKind::And(left, right) => {
                self.eval(scope, left)?;
                self.eval(scope, right)?
            }
            ExprKind::Or(first, second) => match self.test(scope, first)? {
                Ok(value) => value,
                Err(_) => return self.run(scope, second, last),
            },
            ExprKind::OrReason { value, function, passes_rest } => match self.test(scope, value)? {
                Ok(value) => value,
                Err(reason) => match self.reason(scope, function, &reason, value.span, last)? {
                    Some(done) => return Ok(done),
                    None if *passes_rest => {
                        let reason = (!reason.is_nothing()).then_some(reason);
                        return Err(Stop::Failure { reason, span: value.span });
                    }
                    None => return Err(self.no_arm(scope.module, function, &reason)),
                },
            },
            ExprKind::Fits { pattern, value } => {
                let value = self.eval(scope, value)?;
                let names = scope.values.len();
                let fits = self.fits(scope, pattern, &value);
                scope.values.truncate(names);
                if !fits {
                    return Err(no(expr.span));
                }
                value
            }
            ExprKind::Question(value) => return self.question(scope, value, last),
            ExprKind::Pipe { value, function } => return self.pipe(scope, expr, value, function, last),
            ExprKind::Function(function) => Value::Function(Function::Written {
                module: scope.module,
                function,
                around: scope.values.as_slice().into(),
            }),
            ExprKind::If { test, then, otherwise } => {
                let names = scope.values.len();
                let result = match (self.tests(scope, test)?, otherwise) {
                    (Ok(()), _) => self.run(scope, then, last)?,
                    (Err(reason), Some(otherwise)) => {
                        scope.values.truncate(names);
                        self.otherwise(scope, otherwise, &reason, expr.span, last)?
                    }
                    (Err(_), None) => Done::Value(Value::nothing()),
                };
                scope.values.truncate(names);
                return Ok(result);
            }
            ExprKind::For { steps, gives, otherwise } => {
                self.repeat(scope, expr.span, &Repeated { steps, gives, otherwise: otherwise.as_deref() })?
            }
        };
        Ok(Done::Value(value))
    }

    fn meaning(&self, scope: &Scope<'p>, expr: &Expr) -> Option<Meaning> {
        self.program.modules[scope.module].meaning(expr.id)
    }

    /// The value of a name, also of one in another file.
    fn name(&mut self, scope: &Scope<'p>, expr: &'p Expr) -> Result<'p, Value<'p>> {
        match self.meaning(scope, expr) {
            Some(Meaning::Local(place)) => Ok(scope.values[place].clone()),
            Some(Meaning::Global { module, value }) => self.global(module, value, scope.module, expr.span),
            Some(Meaning::Native(native)) => Ok(Value::Function(Function::Native(native))),
            Some(Meaning::Variant(id)) => Ok(Value::Variant(Rc::new(Variant { id, holds: None }))),
            Some(Meaning::Module(_) | Meaning::Type(_)) | None => {
                Err(self.mistake(scope.module, expr.span, "this name has no value"))
            }
        }
    }

    fn text(&mut self, scope: &mut Scope<'p>, parts: &'p [TextPart]) -> Result<'p, Value<'p>> {
        let mut text = String::new();
        for part in parts {
            match part {
                TextPart::Plain(plain) => text.push_str(plain),
                TextPart::Hole { value, as_data: true } => {
                    let value = self.data(scope, value)?;
                    text.push_str(&value.written(self.program));
                }
                TextPart::Hole { value: expr, as_data: false } => {
                    let value = self.eval(scope, expr)?;
                    text.push_str(&self.shown(scope.module, &value, expr.span)?);
                }
            }
        }
        Ok(Value::text(text))
    }

    /// A text or a number as text. Nothing else can stand in a text by itself.
    fn shown(&self, module: usize, value: &Value<'p>, span: Span) -> Result<'p, String> {
        match value.plain() {
            Value::Text(text) => Ok(text.to_string()),
            Value::Number(number) => Ok(number.to_string()),
            other => {
                let message =
                    format!("a text or a number is needed here, but this is {}", self.describe(other));
                Err(wrong(module, Diagnostic::new(span, message).help("`\"{x:?}\"` writes any data as text")))
            }
        }
    }

    fn list(&mut self, scope: &mut Scope<'p>, parts: &'p [Part]) -> Result<'p, Value<'p>> {
        // `[...items]` is the list itself.
        if let [Part::Spread(expr)] = parts {
            let value = self.eval(scope, expr)?;
            return self.items(scope.module, &value, expr.span).map(Value::List);
        }
        let mut items = Vec::new();
        for part in parts {
            match part {
                Part::Value(value) => items.push(self.data(scope, value)?),
                Part::Spread(expr) | Part::Named { value: expr, .. } | Part::Keyed { value: expr, .. } => {
                    let value = self.eval(scope, expr)?;
                    items.extend_from_slice(&self.items(scope.module, &value, expr.span)?);
                }
            }
        }
        Ok(Value::list(items))
    }

    fn items(&self, module: usize, value: &Value<'p>, span: Span) -> Result<'p, List<'p>> {
        value.items().ok_or_else(|| self.not_items(module, value, span))
    }

    fn not_items(&self, module: usize, value: &Value<'p>, span: Span) -> Stop<'p> {
        let message = format!("a list or a map is needed here, but this is {}", self.describe(value));
        self.mistake(module, span, message)
    }

    /// The fields and the keys in `( )`. What is written out wins over `...`, and a later `...` wins
    /// over an earlier one.
    #[allow(clippy::type_complexity)]
    fn parts(
        &mut self,
        scope: &mut Scope<'p>,
        parts: &'p [Part],
        span: Span,
    ) -> Result<'p, (BTreeMap<&'p str, Value<'p>>, BTreeMap<Value<'p>, Value<'p>>)> {
        let mut fields = BTreeMap::new();
        let mut entries = BTreeMap::new();
        let mut named: Vec<(&'p [Ident], Value<'p>)> = Vec::new();
        let mut keyed = BTreeMap::new();
        for part in parts {
            match part {
                Part::Value(value) => {
                    return Err(self.mistake(scope.module, value.span, "this value needs a name or a key"));
                }
                Part::Named { path, value } => named.push((path, self.data(scope, value)?)),
                Part::Keyed { key: written, value } => {
                    let key = self.data(scope, written)?;
                    let value = self.data(scope, value)?;
                    if keyed.contains_key(&key) {
                        return Err(self.twice(scope.module, written.span, &key));
                    }
                    keyed.insert(key, value);
                }
                Part::Spread(expr) => {
                    let value = self.eval(scope, expr)?;
                    if let Value::Product(product) = value.plain() {
                        fields.extend(product.fields.iter().map(|(name, value)| (*name, value.clone())));
                    }
                    let Some(more) = value.entries() else {
                        return Err(self.not_items(scope.module, &value, expr.span));
                    };
                    entries.extend(more);
                }
            }
        }
        for (path, value) in named {
            if !set(&mut fields, path, value) {
                let deep: Vec<&str> = path.iter().map(|name| name.name.as_str()).collect();
                let message = format!("there is no `{}` to change", deep.join("."));
                let error = Diagnostic::new(path[0].span.to(span), message)
                    .help("a path changes something inside a record that comes in with `...`");
                return Err(wrong(scope.module, Diagnostic { span: path[0].span, ..error }));
            }
        }
        entries.extend(keyed);
        Ok((fields, entries))
    }

    fn twice(&self, module: usize, span: Span, key: &Value<'p>) -> Stop<'p> {
        self.mistake(module, span, format!("the key {} is already taken", key.written(self.program)))
    }

    fn field(&self, module: usize, value: &Value<'p>, name: &Ident) -> Result<'p, Value<'p>> {
        if let Value::Product(product) = value.plain()
            && let Some(field) = product.fields.get(name.name.as_str())
        {
            return Ok(field.clone());
        }
        let error =
            Diagnostic::new(name.span, format!("{} has no field `{}`", self.describe(value), name.name));
        let is_method = self.method(module, value, name).is_ok_and(|method| method.is_some());
        Err(wrong(module, if is_method { error.help(format!("call it, `.{}()`", name.name)) } else { error }))
    }

    fn lookup(
        &mut self,
        scope: &mut Scope<'p>,
        expr: &Expr,
        map: &'p Expr,
        key: &'p Expr,
    ) -> Result<'p, Value<'p>> {
        let value = self.eval(scope, map)?;
        let key = self.data(scope, key)?;
        let found = match value.plain() {
            Value::List(items) => match &key {
                Value::Number(n) => {
                    n.to_i64().and_then(|n| usize::try_from(n).ok()).and_then(|n| items.get(n)).cloned()
                }
                _ => None,
            },
            Value::Product(product) => product.entries.get(&key).cloned(),
            _ => return Err(self.not_items(scope.module, &value, map.span)),
        };
        found.ok_or_else(|| no(expr.span))
    }

    fn binary(
        &mut self,
        scope: &mut Scope<'p>,
        expr: &Expr,
        operator: Operator,
        left: &'p Expr,
        right: &'p Expr,
    ) -> Result<'p, Value<'p>> {
        use Operator::*;
        if matches!(operator, Equal | NotEqual) {
            let (a, b) = (self.data(scope, left)?, self.data(scope, right)?);
            return if (a == b) == (operator == Equal) { Ok(a) } else { Err(no(expr.span)) };
        }
        if matches!(operator, Less | Greater | LessOrEqual | GreaterOrEqual) {
            let (a, b) = (self.eval(scope, left)?, self.eval(scope, right)?);
            let ordered = match (a.plain(), b.plain()) {
                (Value::Number(a), Value::Number(b)) => a.cmp(b),
                (Value::Text(a), Value::Text(b)) => a.cmp(b),
                (x, y) => {
                    let message = format!("{} and {} have no order", self.describe(x), self.describe(y));
                    let error = Diagnostic::new(expr.span, message)
                        .help("`<`, `>`, `<=` and `>=` compare two numbers or two texts");
                    return Err(wrong(scope.module, error));
                }
            };
            let fits = match operator {
                Less => ordered.is_lt(),
                Greater => ordered.is_gt(),
                LessOrEqual => ordered.is_le(),
                _ => ordered.is_ge(),
            };
            return if fits { Ok(a) } else { Err(no(expr.span)) };
        }
        let (a, b) = (self.number(scope, left)?, self.number(scope, right)?);
        let number = match operator {
            Add => Some(a.add(&b)),
            Subtract => Some(a.subtract(&b)),
            Multiply => Some(a.multiply(&b)),
            Divide => a.divide(&b),
            Remainder => a.remainder(&b),
            _ => {
                let (Some(from), Some(to)) = (a.to_i64(), b.to_i64()) else {
                    let message = format!("`..` goes between two whole numbers, not from {a} to {b}");
                    return Err(self.mistake(scope.module, expr.span, message));
                };
                if to.saturating_sub(from) > LONGEST_RANGE {
                    let message = format!("a list of {LONGEST_RANGE} numbers is the longest that `..` makes");
                    return Err(self.mistake(scope.module, expr.span, message));
                }
                return Ok(Value::list((from..to).map(|n| Value::Number(Number::Small(n))).collect()));
            }
        };
        number.map(Value::Number).ok_or_else(|| self.mistake(scope.module, expr.span, "this divides by 0"))
    }

    /// `value?` fails with the value, and `f()?` passes on the failure of the call.
    fn question(&mut self, scope: &mut Scope<'p>, expr: &'p Expr, last: bool) -> Result<'p, Done<'p>> {
        if expr.is_reason() {
            let reason = self.data(scope, expr)?;
            return Err(Stop::Leave { reason: (!reason.is_nothing()).then_some(reason) });
        }
        match self.run(scope, expr, last) {
            Ok(Done::Call(call)) => Ok(Done::Call(Call { marked: true, ..call })),
            Err(Stop::Failure { reason, .. }) => Err(Stop::Leave { reason }),
            other => other,
        }
    }

    fn pipe(
        &mut self,
        scope: &mut Scope<'p>,
        expr: &Expr,
        value: &'p Expr,
        function: &'p crate::ast::Function,
        last: bool,
    ) -> Result<'p, Done<'p>> {
        let names = scope.values.len();
        let span = value.span;
        let catches = function
            .arms
            .iter()
            .flat_map(|arm| &arm.choices)
            .any(|choice| !matches!(choice, Choice::Value(_)));
        let (value, failed) = match self.eval(scope, value) {
            Ok(value) => (value, false),
            // Without an arm for failures, a failure goes on outwards.
            Err(Stop::Failure { reason, .. }) if catches => (reason.unwrap_or_else(Value::nothing), true),
            Err(stop) => return Err(stop),
        };
        scope.values.truncate(names);
        let module = scope.module;
        let Some(body) =
            self.choose(scope, &function.arms, std::slice::from_ref(&value), failed, span, module)?
        else {
            let what = if failed { "the failure " } else { "" };
            let message = format!("no arm fits {what}{}", value.written(self.program));
            return Err(self.mistake(module, function.span.to(expr.span), message));
        };
        let result = self.body(scope, body, last)?;
        scope.values.truncate(names);
        Ok(result)
    }

    // --- if and for

    /// What a test gives, or the reason why it fails. An empty reason is `()`.
    fn test(&mut self, scope: &mut Scope<'p>, expr: &'p Expr) -> Result<'p, Tested<'p, Value<'p>>> {
        let names = scope.values.len();
        match self.eval(scope, expr) {
            Ok(value) => Ok(Ok(value)),
            Err(Stop::Failure { reason, .. }) => {
                scope.values.truncate(names);
                Ok(Err(reason.unwrap_or_else(Value::nothing)))
            }
            Err(stop) => Err(stop),
        }
    }

    /// Goes through steps that are no loops, until one fails. Adds their names.
    fn tests(&mut self, scope: &mut Scope<'p>, steps: &'p [HeadStep]) -> Result<'p, Tested<'p, ()>> {
        for step in steps {
            let failed = match step {
                HeadStep::Test(expr) => self.test(scope, expr)?.err(),
                HeadStep::Match { pattern, value } => match self.test(scope, value)? {
                    Ok(value) => (!self.fits(scope, pattern, &value)).then(Value::nothing),
                    Err(reason) => Some(reason),
                },
                HeadStep::Loop { source, .. } => {
                    return Err(self.mistake(scope.module, source.span, "a loop can only stand in a `for`"));
                }
            };
            if let Some(reason) = failed {
                return Ok(Err(reason));
            }
        }
        Ok(Ok(()))
    }

    /// The arms after an `or` or an `else`, which take the reason. Gives nothing if no arm fits.
    fn reason(
        &mut self,
        scope: &mut Scope<'p>,
        function: &'p crate::ast::Function,
        reason: &Value<'p>,
        span: Span,
        last: bool,
    ) -> Result<'p, Option<Done<'p>>> {
        let names = scope.values.len();
        let module = scope.module;
        let reasons = std::slice::from_ref(reason);
        let Some(body) = self.choose(scope, &function.arms, reasons, true, span, module)? else {
            return Ok(None);
        };
        let result = self.body(scope, body, last)?;
        scope.values.truncate(names);
        Ok(Some(result))
    }

    fn no_arm(&self, module: usize, function: &crate::ast::Function, reason: &Value<'p>) -> Stop<'p> {
        let message = format!("no arm fits the failure {}", reason.written(self.program));
        self.mistake(module, function.span, message)
    }

    fn otherwise(
        &mut self,
        scope: &mut Scope<'p>,
        otherwise: &'p Otherwise,
        reason: &Value<'p>,
        span: Span,
        last: bool,
    ) -> Result<'p, Done<'p>> {
        match otherwise {
            Otherwise::Gives(Outcome::Value(expr)) => self.run(scope, expr, last),
            Otherwise::Gives(Outcome::Keyed { key, value }) => {
                self.entry_of(scope, key, value).map(Done::Value)
            }
            Otherwise::Takes(function) => match self.reason(scope, function, reason, span, last)? {
                Some(done) => Ok(done),
                None => Err(self.no_arm(scope.module, function, reason)),
            },
        }
    }

    fn repeat(
        &mut self,
        scope: &mut Scope<'p>,
        span: Span,
        repeated: &Repeated<'p>,
    ) -> Result<'p, Value<'p>> {
        let mut found = Vec::new();
        self.steps(scope, repeated, &mut found)?;
        if !found.iter().any(|item| matches!(item, Value::Entry(_))) {
            return Ok(Value::list(found));
        }
        let mut entries = BTreeMap::new();
        for item in found {
            let Value::Entry(entry) = item else {
                let message = "this loop gives a key for some items, but not for all of them";
                return Err(self.mistake(scope.module, span, message));
            };
            let (key, value) = (entry.0.clone(), entry.1.clone());
            if entries.contains_key(&key) {
                return Err(self.twice(scope.module, span, &key));
            }
            entries.insert(key, value);
        }
        Ok(Value::product(BTreeMap::new(), entries))
    }

    /// Goes through the steps of a `for` from left to right, and adds what it gives for each item.
    fn steps(
        &mut self,
        scope: &mut Scope<'p>,
        repeated: &Repeated<'p>,
        found: &mut Vec<Value<'p>>,
    ) -> Result<'p, ()> {
        let names = scope.values.len();
        let (tests, rest) = repeated.steps.split_at(
            repeated
                .steps
                .iter()
                .position(|step| matches!(step, HeadStep::Loop { .. }))
                .unwrap_or(repeated.steps.len()),
        );
        let done = match (self.tests(scope, tests)?, repeated.otherwise) {
            (Err(_), None) => {
                scope.values.truncate(names);
                return Ok(());
            }
            // Then no loop comes after the tests.
            (Err(reason), Some(otherwise)) => {
                scope.values.truncate(names);
                let span = repeated.steps[0].value().span;
                Some(self.otherwise(scope, otherwise, &reason, span, false)?)
            }
            (Ok(()), _) if rest.is_empty() => Some(match repeated.gives {
                Outcome::Keyed { key, value } => Done::Value(self.entry_of(scope, key, value)?),
                Outcome::Value(expr) => self.run(scope, expr, false)?,
            }),
            (Ok(()), _) => None,
        };
        if let Some(done) = done {
            let item = self.finish(scope.module, done)?;
            scope.values.truncate(names);
            if item.is_function() {
                let span = repeated.gives.span();
                return Err(self.mistake(scope.module, span, "a loop can't give functions"));
            }
            found.push(item);
            return Ok(());
        }
        let Some((HeadStep::Loop { key, pattern, source }, rest)) = rest.split_first() else { return Ok(()) };
        let inside = scope.values.len();
        let value = self.eval(scope, source)?;
        scope.values.truncate(inside);
        let Some(entries) = value.entries() else {
            return Err(self.not_items(scope.module, &value, source.span));
        };
        for (at, item) in entries {
            if key.as_ref().is_none_or(|key| self.fits(scope, key, &at)) && self.fits(scope, pattern, &item) {
                self.steps(scope, &Repeated { steps: rest, ..*repeated }, found)?;
            }
            scope.values.truncate(inside);
        }
        scope.values.truncate(names);
        Ok(())
    }

    // --- patterns

    fn all_fit(&self, scope: &mut Scope<'p>, patterns: &'p [Pattern], values: &[Value<'p>]) -> bool {
        patterns.len() == values.len()
            && patterns.iter().zip(values).all(|(pattern, value)| self.fits(scope, pattern, value))
    }

    /// Whether a value fits a pattern. Adds the names of the pattern from left to right, also if a later
    /// part doesn't fit.
    fn fits(&self, scope: &mut Scope<'p>, pattern: &'p Pattern, value: &Value<'p>) -> bool {
        match &pattern.kind {
            PatternKind::Any { ty } => ty.as_ref().is_none_or(|ty| self.is_a(scope.module, ty, value)),
            PatternKind::Name { ty, .. } => {
                scope.values.push(value.clone());
                ty.as_ref().is_none_or(|ty| self.is_a(scope.module, ty, value))
            }
            PatternKind::Number(written) => {
                matches!(value.plain(), Value::Number(n) if Number::parse(written).as_ref() == Some(n))
            }
            PatternKind::Text(written) => matches!(value.plain(), Value::Text(text) if **text == **written),
            PatternKind::Variant { name, holds } => {
                let Value::Variant(variant) = value else { return false };
                let same = matches!(
                    self.program.constructor(scope.module, name),
                    Some(Meaning::Variant(id)) if id == variant.id
                );
                same && match (holds, &variant.holds) {
                    (Some(pattern), Some(inside)) => self.fits(scope, pattern, inside),
                    (holds, _) => holds.is_none(),
                }
            }
            PatternKind::List(parts) => {
                let Value::List(items) = value.plain() else { return false };
                self.list_fits(scope, parts, items)
            }
        }
    }

    fn list_fits(&self, scope: &mut Scope<'p>, parts: &'p [ListPattern], items: &List<'p>) -> bool {
        let has_rest = parts.iter().any(|part| matches!(part, ListPattern::Rest(..)));
        let single = parts.len() - usize::from(has_rest);
        if items.len() < single || !has_rest && items.len() > single {
            return false;
        }
        let mut at = 0;
        for part in parts {
            match part {
                ListPattern::One(pattern) => {
                    if !self.fits(scope, pattern, &items[at]) {
                        return false;
                    }
                    at += 1;
                }
                ListPattern::Rest(_, name) => {
                    let end = at + items.len() - single;
                    if name.is_some() {
                        scope.values.push(Value::List(items.part(at, end)));
                    }
                    at = end;
                }
            }
        }
        true
    }

    /// Whether a value is of a type, as far as the value itself can tell. The type checker will know
    /// more: a whole number that was worked out with `/` is still a `number` there, and an `int` here.
    fn is_a(&self, module: usize, ty: &'p Type, value: &Value<'p>) -> bool {
        match &ty.kind {
            TypeKind::Int => matches!(value.plain(), Value::Number(number) if number.is_whole()),
            TypeKind::Number => matches!(value.plain(), Value::Number(_)),
            TypeKind::String => matches!(value.plain(), Value::Text(_)),
            TypeKind::List(item) => {
                matches!(value.plain(), Value::List(items) if items.iter().all(|value| self.is_a(module, item, value)))
            }
            TypeKind::Product(rows) => self.has_rows(module, rows, value),
            TypeKind::Variants(variants) => {
                let Value::Variant(variant) = value else { return false };
                let info = &self.program.variants[variant.id.0];
                variants.iter().any(|v| std::ptr::eq(v.name.name.as_str(), info.name))
            }
            TypeKind::Either(types) => types.iter().any(|ty| self.is_a(module, ty, value)),
            TypeKind::Both(parts) => parts.iter().all(|part| match part {
                Both::Type(ty) => self.is_a(module, ty, value),
                Both::Methods(_) => true,
            }),
            TypeKind::Function(_) => value.is_function(),
            TypeKind::Named { name, .. } => {
                let Some(Meaning::Type(id)) = self.program.constructor(module, name) else { return false };
                let info = &self.program.types[id.0];
                match info.shape {
                    Shape::Choice => self.is_a(info.module, info.definition, value),
                    _ => type_of(value) == Some(id),
                }
            }
        }
    }

    fn has_rows(&self, module: usize, rows: &'p [Row], value: &Value<'p>) -> bool {
        let product = match value.plain() {
            Value::Product(product) => Some(product),
            Value::List(_) => None,
            _ => return false,
        };
        let entries = value.entries().unwrap_or_default();
        let open = rows.iter().any(|row| matches!(row, Row::Open { .. }));
        (open || entries.is_empty())
            && rows.iter().all(|row| match row {
                Row::Field { name, ty, .. } => product
                    .and_then(|product| product.fields.get(name.name.as_str()))
                    .is_some_and(|field| self.is_a(module, ty, field)),
                Row::Open { key, value } => {
                    entries.iter().all(|(k, v)| self.is_a(module, key, k) && self.is_a(module, value, v))
                }
            })
    }

    // --- making values and finding functions

    /// Works out what is called and with what, and leaves the call to do.
    fn prepare(
        &mut self,
        scope: &mut Scope<'p>,
        span: Span,
        function: &'p Expr,
        effect: bool,
        arguments: &'p [Part],
        last: bool,
    ) -> Result<'p, Done<'p>> {
        let mut values = Vec::with_capacity(arguments.len() + 1);
        let called = match (self.meaning(scope, function), &function.kind) {
            (Some(Meaning::Variant(id)), _) => {
                return self.make_variant(scope, id, arguments, span).map(Done::Value);
            }
            (Some(Meaning::Type(id)), _) => return self.make(scope, id, arguments, span).map(Done::Value),
            (Some(Meaning::Native(Native::Assert)), _) => {
                let [Part::Value(test)] = arguments else {
                    return Err(self.mistake(scope.module, span, "`assert` takes one test"));
                };
                return match self.eval(scope, test) {
                    Ok(_) => Ok(Done::Value(Value::nothing())),
                    Err(Stop::Failure { reason, .. }) => {
                        let message = format!("this isn't so{}", self.because(&reason));
                        Err(self.mistake(scope.module, test.span, message))
                    }
                    Err(stop) => Err(stop),
                };
            }
            (None, ExprKind::Access { value, name }) => {
                let value = self.eval(scope, value)?;
                let Some(method) = self.method(scope.module, &value, name)? else {
                    let message = format!("{} has no method `{}`", self.describe(&value), name.name);
                    return Err(self.mistake(scope.module, name.span, message));
                };
                let (function, own) = method;
                // What a type gets from its list or its map works on that.
                values.push(if own { value } else { value.plain().clone() });
                match function {
                    Meaning::Global { module, value } => self.global(module, value, scope.module, span)?,
                    Meaning::Native(native) => Value::Function(Function::Native(native)),
                    Meaning::Type(id) => {
                        let info = &self.program.types[id.0];
                        let written = self.own_method(scope.module, id, name)?.expect("it was found before");
                        let mut around = Scope { module: info.module, values: Vec::new() };
                        self.eval(&mut around, written)?
                    }
                    _ => return Err(self.mistake(scope.module, name.span, "this can't be called")),
                }
            }
            _ => self.eval(scope, function)?,
        };
        for argument in arguments {
            let (Part::Value(value)
            | Part::Named { value, .. }
            | Part::Keyed { value, .. }
            | Part::Spread(value)) = argument;
            values.push(self.eval(scope, value)?);
        }
        let Value::Function(called) = called else {
            let message = format!("only a function can be called, and this is {}", self.describe(&called));
            return Err(self.mistake(scope.module, function.span, message));
        };
        if let Function::Native(native) = called
            && native.has_effect() != effect
        {
            let error = if effect {
                Diagnostic::new(span, "this doesn't reach outside the program").help("leave out the `!`")
            } else {
                Diagnostic::new(span, "this reaches outside the program").help("write a `!` before the `(`")
            };
            return Err(wrong(scope.module, error));
        }
        let call = Call { function: called, arguments: values, span, marked: false };
        if last {
            return Ok(Done::Call(call));
        }
        self.call(scope.module, call.function, call.arguments, span).map(Done::Value)
    }

    /// The method with this name, and whether it belongs to the type of the value itself. For those of
    /// a type, the meaning is that type.
    fn method(&self, module: usize, value: &Value<'p>, name: &Ident) -> Result<'p, Option<(Meaning, bool)>> {
        if let Some(id) = type_of(value).or_else(|| self.owner(value))
            && self.own_method(module, id, name)?.is_some()
        {
            return Ok(Some((Meaning::Type(id), true)));
        }
        if self.program.modules[module].has_trait(&name.name) {
            let message = format!("{} doesn't keep the trait `{}`", self.describe(value), name.name);
            return Err(self.mistake(module, name.span, message));
        }
        let library = match value.plain() {
            Value::List(_) => LIST,
            Value::Product(product) if product.ty.is_none() && product.fields.is_empty() => LIST,
            Value::Text(_) => TEXT,
            Value::Number(_) => MATH,
            _ => return Ok(None),
        };
        Ok(self.program.modules[library].function(library, &name.name).map(|meaning| (meaning, false)))
    }

    /// The type that a variant belongs to.
    fn owner(&self, value: &Value<'p>) -> Option<TypeId> {
        match value {
            Value::Variant(variant) => self.program.variants[variant.id.0].owner,
            _ => None,
        }
    }

    fn own_method(&self, module: usize, id: TypeId, name: &Ident) -> Result<'p, Option<&'p Expr>> {
        let info = &self.program.types[id.0];
        let with_name = || info.methods.iter().filter(|method| method.name == name.name);
        // In the file with a trait, its name means the trait. Elsewhere, a method of the type comes first.
        let found = if self.program.modules[module].has_trait(&name.name) {
            with_name().find(|method| {
                method.keeps == Some(module) || method.keeps.is_none() && info.module == module
            })
        } else {
            with_name().find(|method| method.keeps.is_none()).or_else(|| with_name().next())
        };
        match found {
            Some(method) if method.private && info.module != module => {
                Err(self.mistake(module, name.span, format!("`{}` is private in `{}`", name.name, info.name)))
            }
            found => Ok(found.map(|method| method.value)),
        }
    }

    fn make(
        &mut self,
        scope: &mut Scope<'p>,
        id: TypeId,
        parts: &'p [Part],
        span: Span,
    ) -> Result<'p, Value<'p>> {
        let info = &self.program.types[id.0];
        if let Shape::Fields(expected) = &info.shape {
            return self.make_product(scope, Some(id), info.name, info.module, expected, parts, span);
        }
        let value = match parts {
            [Part::Value(value)] => self.data(scope, value)?.plain().clone(),
            _ => {
                let (fields, entries) = self.parts(scope, parts, span)?;
                Value::product(fields, entries)
            }
        };
        Ok(Value::Wrapped(Rc::new(Wrapped { ty: id, value })))
    }

    fn make_variant(
        &mut self,
        scope: &mut Scope<'p>,
        id: crate::program::VariantId,
        parts: &'p [Part],
        span: Span,
    ) -> Result<'p, Value<'p>> {
        let info = &self.program.variants[id.0];
        let holds = match (parts, info.holds) {
            ([Part::Value(value)], _) => self.data(scope, value)?,
            (_, Some(Type { kind: TypeKind::Product(rows), .. })) => {
                let expected = fields(rows);
                self.make_product(scope, None, info.name, info.module, &expected, parts, span)?
            }
            (_, Some(Type { kind: TypeKind::Named { name, .. }, .. }))
                if let Some(Meaning::Type(ty)) = self.program.constructor(info.module, name) =>
            {
                self.make(scope, ty, parts, span)?
            }
            _ => return Err(self.mistake(scope.module, span, format!("`{}` takes one value", info.name))),
        };
        Ok(Value::Variant(Rc::new(Variant { id, holds: Some(holds) })))
    }

    /// Makes a value with the fields of a type. `module` is where the type stands.
    #[allow(clippy::too_many_arguments)]
    fn make_product(
        &mut self,
        scope: &mut Scope<'p>,
        ty: Option<TypeId>,
        name: &str,
        module: usize,
        expected: &Fields<'p>,
        parts: &'p [Part],
        span: Span,
    ) -> Result<'p, Value<'p>> {
        let (mut found, entries) = self.parts(scope, parts, span)?;
        for (field, default) in &expected.named {
            if found.contains_key(field.name.as_str()) {
                continue;
            }
            let Some(default) = default else {
                return Err(self.mistake(scope.module, span, format!("`{name}` needs `{}`", field.name)));
            };
            let mut around = Scope { module, values: Vec::new() };
            found.insert(&field.name, self.data(&mut around, default)?);
        }
        if let Some(extra) =
            found.keys().find(|key| !expected.named.iter().any(|(field, _)| field.name == **key))
        {
            return Err(self.mistake(scope.module, span, format!("`{name}` has no field `{extra}`")));
        }
        if !expected.open && !entries.is_empty() {
            return Err(self.mistake(scope.module, span, format!("`{name}` has only fields, and no keys")));
        }
        match ty {
            None => Ok(Value::product(found, entries)),
            Some(_) => Ok(Value::Product(Rc::new(Product { ty, fields: found, entries }))),
        }
    }

    // --- what is built in

    fn native(
        &mut self,
        native: Native,
        arguments: Vec<Value<'p>>,
        span: Span,
        from: usize,
    ) -> Result<'p, Done<'p>> {
        if arguments.len() != native.takes() {
            let message = format!("this takes {} values, but gets {}", native.takes(), arguments.len());
            return Err(self.mistake(from, span, message));
        }
        let mut gets = Arguments { interpreter: self, values: &arguments, span, from, at: 0 };
        let whole = |number: Number| Value::Number(number);
        let value = match native {
            Native::Print => {
                let text = gets.interpreter.shown(from, &arguments[0], span)?;
                self.world.print(&text);
                Value::nothing()
            }
            Native::Assert => {
                return Err(self.mistake(from, span, "`assert` can only be called with a test"));
            }
            Native::ListLen => whole(gets.items()?.len().into()),
            Native::Join => {
                let items = gets.items()?;
                let between = gets.text()?;
                let mut texts = Vec::with_capacity(items.len());
                for item in items.iter() {
                    let Value::Text(text) = item.plain() else {
                        let message =
                            format!("only texts can be joined, and one item is {}", self.describe(item));
                        return Err(self.mistake(from, span, message));
                    };
                    texts.push(text.clone());
                }
                Value::text(texts.join(&*between))
            }
            Native::TextLen => whole(gets.text()?.chars().count().into()),
            Native::Split => {
                let text = gets.text()?;
                let mark = gets.text()?;
                if mark.is_empty() {
                    let error =
                        Diagnostic::new(span, "a text can't be split at nothing").help("use `chars()`");
                    return Err(wrong(from, error));
                }
                Value::list(text.split(&*mark).map(Value::text).collect())
            }
            Native::Chars => Value::list(gets.text()?.chars().map(|c| Value::text(c.to_string())).collect()),
            Native::TextContains => {
                let text = gets.text()?;
                if !text.contains(&*gets.text()?) {
                    return Err(Stop::Leave { reason: None });
                }
                Value::nothing()
            }
            Native::ToInt => {
                let text = gets.text()?;
                match Number::parse(&text) {
                    Some(number) if !text.contains('.') => Value::Number(number),
                    _ => return Err(leave(format!("\"{text}\" is not a whole number"))),
                }
            }
            Native::ToNumber => {
                let text = gets.text()?;
                let number = Number::parse(&text);
                Value::Number(number.ok_or_else(|| leave(format!("\"{text}\" is not a number")))?)
            }
            Native::Divide | Native::Remainder => {
                let (a, b) = (gets.number()?, gets.number()?);
                let result = if native == Native::Divide { a.divide(&b) } else { a.remainder(&b) };
                Value::Number(result.ok_or_else(|| leave("divided by zero"))?)
            }
            Native::Round => Value::Number(gets.number()?.round()),
            Native::Abs => Value::Number(gets.number()?.abs()),
            Native::ReadLine => Value::text(self.world.read_line().map_err(leave)?),
            Native::ReadFile => {
                let name = gets.text()?;
                Value::text(self.world.read_file(&name).map_err(leave)?)
            }
            Native::WriteFile => {
                let (name, text) = (gets.text()?, gets.text()?);
                self.world.write_file(&name, &text).map_err(leave)?;
                Value::nothing()
            }
            Native::Get => {
                let address = gets.text()?;
                Value::text(self.world.get(&address).map_err(leave)?)
            }
            Native::NextRequest => {
                let port = gets.small("a port")?;
                let request = match self.world.next_request(port) {
                    Ok(request) => request.ok_or(Stop::End)?,
                    Err(reason) => return Err(self.mistake(from, span, reason)),
                };
                let fields = [("verb", request.verb), ("path", request.path), ("body", request.body)];
                let fields = fields.into_iter().map(|(name, text)| (name, Value::text(text))).collect();
                Value::product(fields, BTreeMap::new())
            }
            Native::AnswerRequest => {
                let request = gets.request()?;
                let status = gets.small("a status")?;
                let body = gets.text()?;
                self.world.answer(&request, status, &body);
                Value::nothing()
            }
        };
        Ok(Done::Value(value))
    }
}

/// Takes the values that a built-in function gets, one after another.
struct Arguments<'b, 'a, 'p> {
    interpreter: &'b Interpreter<'a, 'p>,
    values: &'b [Value<'p>],
    span: Span,
    from: usize,
    at: usize,
}

impl<'b, 'p> Arguments<'b, '_, 'p> {
    fn next(&mut self) -> &'b Value<'p> {
        self.at += 1;
        self.values[self.at - 1].plain()
    }

    fn wanted(&self, what: &str, value: &Value<'p>) -> Stop<'p> {
        let message = format!("{what} is needed here, but this gets {}", self.interpreter.describe(value));
        self.interpreter.mistake(self.from, self.span, message)
    }

    fn items(&mut self) -> Result<'p, List<'p>> {
        let value = self.next();
        value.items().ok_or_else(|| self.wanted("a list or a map", value))
    }

    fn text(&mut self) -> Result<'p, Rc<str>> {
        match self.next() {
            Value::Text(text) => Ok(text.clone()),
            other => Err(self.wanted("a text", other)),
        }
    }

    fn number(&mut self) -> Result<'p, Number> {
        match self.next() {
            Value::Number(number) => Ok(number.clone()),
            other => Err(self.wanted("a number", other)),
        }
    }

    fn small(&mut self, what: &str) -> Result<'p, u16> {
        let number = self.number()?;
        number.to_i64().and_then(|n| u16::try_from(n).ok()).ok_or_else(|| {
            self.interpreter.mistake(self.from, self.span, format!("{number} can't be {what}"))
        })
    }

    fn request(&mut self) -> Result<'p, Request> {
        let value = self.next();
        let field = |name: &str| match value {
            Value::Product(product) => match product.fields.get(name) {
                Some(Value::Text(text)) => Some(text.to_string()),
                _ => None,
            },
            _ => None,
        };
        match (field("verb"), field("path"), field("body")) {
            (Some(verb), Some(path), Some(body)) => Ok(Request { verb, path, body }),
            _ => Err(self.wanted("a request", value)),
        }
    }
}

fn wrong<'p>(module: usize, diagnostic: Diagnostic) -> Stop<'p> {
    Stop::Mistake(Box::new(Mistake { module, diagnostic }))
}

/// A plain "no".
fn no<'p>(span: Span) -> Stop<'p> {
    Stop::Failure { reason: None, span }
}

/// The failure of a built-in function.
fn leave<'p>(reason: impl Into<Rc<str>>) -> Stop<'p> {
    Stop::Leave { reason: Some(Value::text(reason)) }
}

/// The type whose name was written to make this value.
fn type_of(value: &Value) -> Option<TypeId> {
    match value {
        Value::Product(product) => product.ty,
        Value::Wrapped(wrapped) => Some(wrapped.ty),
        _ => None,
    }
}

/// Outside a loop, `[key] = value` is a map with one key.
fn one_entry(value: Value) -> Value {
    match value {
        Value::Entry(entry) => {
            Value::product(BTreeMap::new(), BTreeMap::from([(entry.0.clone(), entry.1.clone())]))
        }
        other => other,
    }
}

/// Changes a field, or something deeper. Gives false if there is nothing at that path.
fn set<'p>(fields: &mut BTreeMap<&'p str, Value<'p>>, path: &'p [Ident], value: Value<'p>) -> bool {
    let [name, deeper @ ..] = path else { return false };
    if deeper.is_empty() {
        fields.insert(&name.name, value);
        return true;
    }
    let Some(Value::Product(outer)) = fields.get(name.name.as_str()) else { return false };
    let mut inside = outer.fields.clone();
    if !inside.contains_key(deeper[0].name.as_str()) || !set(&mut inside, deeper, value) {
        return false;
    }
    let changed = Product { ty: outer.ty, fields: inside, entries: outer.entries.clone() };
    fields.insert(&name.name, Value::Product(Rc::new(changed)));
    true
}
