//! The syntax tree. It holds what a program means, not how it is laid out.
//!
//! Brackets that only group a calculation leave no trace, because the shape of the tree already
//! says the same. Every expression has a [`NodeId`], so that later stages can keep what they find
//! out, such as types, in tables next to the tree.

use crate::diagnostic::Span;

/// Unique within one file, and counted from 0.
#[derive(Clone, Copy, Debug, PartialEq, Eq, Hash, PartialOrd, Ord)]
pub struct NodeId(pub u32);

#[derive(Clone, Debug, PartialEq)]
pub struct Ident {
    pub name: String,
    pub span: Span,
}

/// `Drink`, or `stock.Item` for a name from another file.
#[derive(Clone, Debug, PartialEq)]
pub struct Path {
    pub module: Option<Ident>,
    pub name: Ident,
}

#[derive(Clone, Debug, PartialEq)]
pub struct File {
    pub items: Vec<Item>,
}

#[derive(Clone, Debug, PartialEq)]
pub struct Item {
    pub span: Span,
    pub exported: bool,
    pub kind: ItemKind,
}

#[derive(Clone, Debug, PartialEq)]
pub enum ItemKind {
    /// `import list`
    Import(Ident),
    /// `Size: { Small, Large }`, or `Pair<T>: ..` with open types
    Type { name: Ident, open: Vec<Ident>, definition: Type },
    /// `price: (This) => number`
    Trait { name: Ident, signature: Signature },
    /// `total = (things) => ..`
    Value { name: Ident, value: Expr },
}

// --- types

#[derive(Clone, Debug, PartialEq)]
pub struct Type {
    pub span: Span,
    pub kind: TypeKind,
}

#[derive(Clone, Debug, PartialEq)]
pub enum TypeKind {
    Int,
    Number,
    String,
    /// `Item`, `stock.Item` or `Pair<int>`
    Named {
        name: Path,
        open: Vec<Type>,
    },
    /// `[Item]`
    List(Box<Type>),
    /// `(name: string, [string]: int)`; without rows it is `()`, nothing
    Product(Vec<Row>),
    /// `{ Unpaid, Status: int }`
    Variants(Vec<Variant>),
    /// `number | string`
    Either(Vec<Type>),
    /// `Person & (salary: number)`, or methods after `&`
    Both(Vec<Both>),
    Function(Box<Signature>),
}

#[derive(Clone, Debug, PartialEq)]
pub enum Both {
    Type(Type),
    Methods(Vec<Method>),
}

#[derive(Clone, Debug, PartialEq)]
pub enum Row {
    /// `size: Size = Small`
    Field { private: bool, name: Ident, ty: Type, default: Option<Expr> },
    /// `[string]: int`
    Open { key: Type, value: Type },
}

#[derive(Clone, Debug, PartialEq)]
pub struct Variant {
    pub name: Ident,
    pub holds: Option<Type>,
}

/// `sell = ..`, or `priced.price = ..` to keep a trait from another file.
#[derive(Clone, Debug, PartialEq)]
pub struct Method {
    pub span: Span,
    pub private: bool,
    pub name: Path,
    pub value: Expr,
}

/// `(int, int) => int ? Problem ! file & net`
#[derive(Clone, Debug, PartialEq)]
pub struct Signature {
    pub span: Span,
    pub takes: Vec<Type>,
    pub gives: Type,
    pub fails: Option<Type>,
    pub effects: Vec<Ident>,
}

// --- expressions

#[derive(Clone, Debug, PartialEq)]
pub struct Expr {
    pub id: NodeId,
    pub span: Span,
    pub kind: ExprKind,
}

#[derive(Clone, Debug, PartialEq)]
pub enum ExprKind {
    /// As written: `12` or `27.5`. Numbers are exact, so nothing is rounded here.
    Number(String),
    Text(Vec<TextPart>),
    /// `count`, a value or an imported file
    Name(String),
    /// `Small` or `Drink`, a variant or a type
    Constructor(String),
    /// `(name = "nut", ["tea"] = 3, ...rest)`; without parts it is `()`, nothing
    Record(Vec<Part>),
    /// `[1, 2, ...more]`
    List(Vec<Part>),
    /// `value.name`: a field, a method, or a name from a file
    Access {
        value: Box<Expr>,
        name: Ident,
    },
    /// `f(x)`, or `f!(x)` when `effect` is set
    Call {
        function: Box<Expr>,
        effect: bool,
        arguments: Vec<Part>,
    },
    /// `prices["tea"]`
    Lookup {
        map: Box<Expr>,
        key: Box<Expr>,
    },
    Negate(Box<Expr>),
    /// `+ - * / %`, comparisons and `..`
    Binary {
        operator: Operator,
        left: Box<Expr>,
        right: Box<Expr>,
    },
    Not(Box<Expr>),
    And(Box<Expr>, Box<Expr>),
    Or(Box<Expr>, Box<Expr>),
    /// `value or Down then x`, or `value or { arms }`: the arms take the reason.
    OrReason {
        value: Box<Expr>,
        function: Function,
        /// A reason that no arm takes stays a failure, as after `or Down then x`.
        passes_rest: bool,
    },
    /// The value if it fits the pattern, and otherwise a failure. The parser makes it from each attempt
    /// in a step such as `[a, b] = first or second`.
    Fits {
        pattern: Box<Pattern>,
        value: Box<Expr>,
    },
    /// `Unknown?` or `f()?`. After an `or` it covers only the last attempt, so
    /// `a or b?` is `Or(a, Question(b))`.
    Question(Box<Expr>),
    /// `value |> { arms }`
    Pipe {
        value: Box<Expr>,
        function: Function,
    },
    Function(Function),
    If {
        test: Vec<HeadStep>,
        then: Box<Expr>,
        otherwise: Option<Box<Otherwise>>,
    },
    /// The first step is always a [`HeadStep::Loop`].
    For {
        steps: Vec<HeadStep>,
        gives: Box<Outcome>,
        /// With this, no test stands before a loop.
        otherwise: Option<Box<Otherwise>>,
    },
}

#[derive(Clone, Copy, Debug, PartialEq, Eq)]
pub enum Operator {
    Add,
    Subtract,
    Multiply,
    Divide,
    Remainder,
    Equal,
    NotEqual,
    Less,
    Greater,
    LessOrEqual,
    GreaterOrEqual,
    Range,
}

#[derive(Clone, Debug, PartialEq)]
pub enum TextPart {
    /// With `\n`, `{{` and so on already replaced.
    Plain(String),
    /// `{name}`, or `{name:?}` when `as_data` is set
    Hole { value: Expr, as_data: bool },
}

/// One of the things between the brackets of a call, a list or a record.
#[derive(Clone, Debug, PartialEq)]
pub enum Part {
    Value(Expr),
    /// `count = 3`, or `customer.address.town = x` for something deeper
    Named {
        path: Vec<Ident>,
        value: Expr,
    },
    /// `["tea"] = 3`
    Keyed {
        key: Expr,
        value: Expr,
    },
    /// `...rest`
    Spread(Expr),
}

/// One step in the head of an `if` or a `for`. Between the steps stands `and`.
#[derive(Clone, Debug, PartialEq)]
pub enum HeadStep {
    /// `[key] = item in items`, only in a `for`
    Loop {
        key: Option<Pattern>,
        pattern: Pattern,
        source: Expr,
    },
    /// `price = prices[name]`, or `Sent(parcel) = order.delivery`
    Match {
        pattern: Pattern,
        value: Expr,
    },
    Test(Expr),
}

/// What a loop gives for each item.
#[derive(Clone, Debug, PartialEq)]
pub enum Outcome {
    Value(Expr),
    /// `[key] = value`, so the loop gives a map
    Keyed {
        key: Expr,
        value: Expr,
    },
}

/// What stands after `else`.
#[derive(Clone, Debug, PartialEq)]
pub enum Otherwise {
    /// `else x`. Only a loop gives `[key] = value`.
    Gives(Outcome),
    /// `else Down then x`, or `else { arms }`: the arms take the reason. All their choices are failures.
    Takes(Function),
}

/// `(a, b) => ..` has one arm that takes each parameter as a pattern, and `{ .. }` has one or more.
#[derive(Clone, Debug, PartialEq)]
pub struct Function {
    pub span: Span,
    pub arms: Vec<Arm>,
}

#[derive(Clone, Debug, PartialEq)]
pub struct Arm {
    pub span: Span,
    /// Starts with `else`, so it takes what the other arms leave.
    pub is_else: bool,
    /// `Down? | Full?` has two. Only an arm that is just `else` has none.
    pub choices: Vec<Choice>,
    pub body: Body,
}

#[derive(Clone, Debug, PartialEq)]
pub enum Choice {
    /// One pattern for each parameter.
    Value(Vec<Pattern>),
    /// `problem?`
    Failure(Vec<Pattern>),
    /// `?`
    AnyFailure(Span),
}

#[derive(Clone, Debug, PartialEq)]
pub struct Body {
    pub span: Span,
    /// Never empty. The last one is the value.
    pub steps: Vec<Step>,
}

#[derive(Clone, Debug, PartialEq)]
pub enum Step {
    /// `left = shelf[name]`
    Name {
        name: Ident,
        value: Expr,
    },
    /// `[name, price] = line.split(",")?`. Every attempt in the value is an [`ExprKind::Fits`].
    Match {
        pattern: Pattern,
        value: Expr,
    },
    Keyed {
        key: Expr,
        value: Expr,
    },
    Expr(Expr),
}

// --- patterns

#[derive(Clone, Debug, PartialEq)]
pub struct Pattern {
    pub span: Span,
    pub kind: PatternKind,
}

/// The parser makes sure that a pattern goes one level deep: inside [`PatternKind::Variant`] and
/// [`PatternKind::List`] there is no list and no variant that holds something.
#[derive(Clone, Debug, PartialEq)]
pub enum PatternKind {
    /// `_` or `_: number`
    Any {
        ty: Option<Type>,
    },
    /// `n` or `n: number`
    Name {
        name: Ident,
        ty: Option<Type>,
    },
    /// As written, with the minus.
    Number(String),
    Text(String),
    /// `Unpaid` or `Status(code)`
    Variant {
        name: Path,
        holds: Option<Box<Pattern>>,
    },
    /// `[first, ...rest]`
    List(Vec<ListPattern>),
}

#[derive(Clone, Debug, PartialEq)]
pub enum ListPattern {
    One(Pattern),
    /// `...rest`, or `...` without a name
    Rest(Span, Option<Ident>),
}

impl Expr {
    /// Visits this expression and all expressions inside it.
    pub fn each<'a>(&'a self, visit: &mut dyn FnMut(&'a Expr)) {
        visit(self);
        let mut parts = |parts: &'a [Part]| {
            for part in parts {
                match part {
                    Part::Value(value) | Part::Named { value, .. } | Part::Spread(value) => value.each(visit),
                    Part::Keyed { key, value } => {
                        key.each(visit);
                        value.each(visit);
                    }
                }
            }
        };
        match &self.kind {
            ExprKind::Number(_) | ExprKind::Name(_) | ExprKind::Constructor(_) => {}
            ExprKind::Text(texts) => {
                for text in texts {
                    if let TextPart::Hole { value, .. } = text {
                        value.each(visit);
                    }
                }
            }
            ExprKind::Record(inside) | ExprKind::List(inside) => parts(inside),
            ExprKind::Call { function, arguments, .. } => {
                parts(arguments);
                function.each(visit);
            }
            ExprKind::Access { value, .. }
            | ExprKind::Negate(value)
            | ExprKind::Not(value)
            | ExprKind::Question(value)
            | ExprKind::Fits { value, .. } => value.each(visit),
            ExprKind::Lookup { map: left, key: right }
            | ExprKind::Binary { left, right, .. }
            | ExprKind::And(left, right)
            | ExprKind::Or(left, right) => {
                left.each(visit);
                right.each(visit);
            }
            ExprKind::Pipe { value, function } | ExprKind::OrReason { value, function, .. } => {
                value.each(visit);
                function.each(visit);
            }
            ExprKind::Function(function) => function.each(visit),
            ExprKind::If { test, then, otherwise } => {
                test.iter().for_each(|step| step.value().each(visit));
                then.each(visit);
                otherwise.iter().for_each(|otherwise| otherwise.each(visit));
            }
            ExprKind::For { steps, gives, otherwise } => {
                steps.iter().for_each(|step| step.value().each(visit));
                gives.each(visit);
                otherwise.iter().for_each(|otherwise| otherwise.each(visit));
            }
        }
    }
}

impl Expr {
    /// Whether a `?` after this makes it a reason. After a call, a test or a lookup it passes a failure on.
    pub fn is_reason(&self) -> bool {
        let is_made = |name: &str| name.starts_with(char::is_uppercase);
        match &self.kind {
            ExprKind::Call { function, .. } => match &function.kind {
                ExprKind::Constructor(_) => true,
                ExprKind::Access { name, .. } => is_made(&name.name),
                _ => false,
            },
            ExprKind::Binary { operator, .. } => matches!(
                operator,
                Operator::Range
                    | Operator::Add
                    | Operator::Subtract
                    | Operator::Multiply
                    | Operator::Divide
                    | Operator::Remainder
            ),
            ExprKind::Number(_)
            | ExprKind::Text(_)
            | ExprKind::Name(_)
            | ExprKind::Constructor(_)
            | ExprKind::Record(_)
            | ExprKind::List(_)
            | ExprKind::Access { .. }
            | ExprKind::Negate(_)
            | ExprKind::Function(_) => true,
            _ => false,
        }
    }
}

impl Outcome {
    pub fn span(&self) -> Span {
        match self {
            Outcome::Value(value) => value.span,
            Outcome::Keyed { key, value } => key.span.to(value.span),
        }
    }

    fn each<'a>(&'a self, visit: &mut dyn FnMut(&'a Expr)) {
        match self {
            Outcome::Value(value) => value.each(visit),
            Outcome::Keyed { key, value } => {
                key.each(visit);
                value.each(visit);
            }
        }
    }
}

impl Otherwise {
    fn each<'a>(&'a self, visit: &mut dyn FnMut(&'a Expr)) {
        match self {
            Otherwise::Gives(gives) => gives.each(visit),
            Otherwise::Takes(function) => function.each(visit),
        }
    }
}

impl Function {
    fn each<'a>(&'a self, visit: &mut dyn FnMut(&'a Expr)) {
        for step in self.arms.iter().flat_map(|arm| &arm.body.steps) {
            match step {
                Step::Name { value, .. } | Step::Match { value, .. } | Step::Expr(value) => value.each(visit),
                Step::Keyed { key, value } => {
                    key.each(visit);
                    value.each(visit);
                }
            }
        }
    }
}

impl HeadStep {
    /// What is gone through, taken apart or tested.
    pub fn value(&self) -> &Expr {
        match self {
            HeadStep::Loop { source: value, .. } | HeadStep::Match { value, .. } | HeadStep::Test(value) => {
                value
            }
        }
    }
}

/// How many loops a `for` starts with.
pub fn first_test(steps: &[HeadStep]) -> usize {
    steps.iter().position(|step| !matches!(step, HeadStep::Loop { .. })).unwrap_or(steps.len())
}
