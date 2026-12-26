//! What the checker knows about a value: its type, how it can fail, and what it does outside.

use std::collections::BTreeSet;
use std::rc::Rc;

use crate::ast::NodeId;
use crate::program::Native;

/// The place of a type with a name in [`Checker::named`](super::Checker).
pub type NamedId = usize;

#[derive(Clone, Debug, PartialEq, Eq, Hash, PartialOrd, Ord)]
pub enum Type {
    /// No value ever comes.
    Never,
    Int,
    Number,
    /// A number that may be an `int`: all that is known is that something calculates with it. It goes
    /// where an `int` is wanted.
    SomeNumber,
    Text,
    /// `()` and `[]` are lists of [`Type::Never`].
    List(Rc<Type>),
    Map(Rc<(Type, Type)>),
    Record(Rc<Record>),
    Named(NamedId),
    /// The variants written in a type, without the other types that it joins them with.
    Variants(NamedId),
    /// One of these. It has at least two parts, and none of them is joined itself.
    Joined(Rc<BTreeSet<Type>>),
    /// All the functions that it can be.
    Function(Rc<BTreeSet<Code>>),
    /// `[key] = value` on its way to the loop that makes a map of it.
    Entry(Rc<(Type, Type)>),
    Unknown(Rc<Unknown>),
    /// Too deep to follow. It fits everywhere.
    Any,
}

#[derive(Clone, Debug, PartialEq, Eq, Hash, PartialOrd, Ord)]
pub struct Record {
    /// In alphabetical order.
    pub fields: Vec<(Rc<str>, Type)>,
    /// The key and the value, if it has open keys.
    pub open: Option<(Type, Type)>,
}

/// A function, together with the types of the names it uses from around it.
#[derive(Clone, Debug, PartialEq, Eq, Hash, PartialOrd, Ord)]
pub enum Code {
    Written(Callee),
    Native(Native),
    /// Only its type is known, as for `f: (int) => string`. The first is a place in
    /// [`Checker::signatures`](super::Checker), the second is what `This` stands for.
    Signature(usize, Option<Type>),
}

/// Something in the program that is worked out by itself.
#[derive(Clone, Debug, PartialEq, Eq, Hash, PartialOrd, Ord)]
pub enum Callee {
    /// A value at the top of a file.
    Global {
        module: usize,
        value: usize,
    },
    Method {
        ty: usize,
        method: usize,
    },
    Closure {
        module: usize,
        id: NodeId,
        around: Rc<[Slot]>,
    },
    /// The default values and the traits of a file.
    Promises {
        module: usize,
    },
}

impl Callee {
    /// Whether it is the same code, maybe with other types around it.
    pub fn same_code(&self, other: &Callee) -> bool {
        match (self, other) {
            (Callee::Closure { module: a, id: b, .. }, Callee::Closure { module: c, id: d, .. }) => {
                (a, b) == (c, d)
            }
            _ => self == other,
        }
    }
}

/// A name inside a function.
#[derive(Clone, Debug, PartialEq, Eq, Hash, PartialOrd, Ord)]
pub struct Slot {
    pub ty: Type,
    /// The function was given it by whoever calls.
    pub sent: bool,
}

/// A type that is only known by what is done with it.
#[derive(Clone, Debug, PartialEq, Eq, Hash, PartialOrd, Ord)]
pub enum Unknown {
    Parameter {
        of: Callee,
        at: usize,
    },
    Key(Rc<Unknown>),
    Item(Rc<Unknown>),
    Field(Rc<Unknown>, Rc<str>),
    Method(Rc<Unknown>, Rc<str>, Vec<Type>),
    Call(Rc<Unknown>, Vec<Type>),
    /// What the call that gives this fails with.
    Reason(Rc<Unknown>),
}

impl Unknown {
    pub fn depth(&self) -> usize {
        match self {
            Unknown::Parameter { .. } => 0,
            Unknown::Key(of)
            | Unknown::Item(of)
            | Unknown::Field(of, _)
            | Unknown::Method(of, ..)
            | Unknown::Call(of, _) => 1 + of.depth(),
            Unknown::Reason(of) => of.depth(),
        }
    }
}

/// What an unknown type must have.
#[derive(Clone, Debug, PartialEq, Eq, Hash, PartialOrd, Ord)]
pub enum Ask {
    Items,
    Keys,
    Lookup(Type),
    Field(Rc<str>),
    Method(Rc<str>, Vec<Type>),
    Trait(Rc<str>),
    Call(Vec<Type>),
    Order,
    Printed,
}

/// Why something fails.
#[derive(Clone, Debug, PartialEq, Eq, Hash, PartialOrd, Ord)]
pub enum Reason {
    /// A plain “no”.
    Plain,
    Type(Type),
    /// As the unknown function does that gives this, or after an error.
    Open(Option<Rc<Unknown>>),
}

#[derive(Clone, Debug, PartialEq, Eq, Hash, PartialOrd, Ord)]
pub enum Effect {
    Known(Rc<str>),
    Open(Option<Rc<Unknown>>),
}

pub type Failures = BTreeSet<Reason>;
pub type Effects = BTreeSet<Effect>;

/// What a call comes to.
#[derive(Clone, Debug, PartialEq, Eq)]
pub struct Outcome {
    pub gives: Type,
    pub fails: Failures,
    pub outside: Effects,
}

impl Outcome {
    pub fn never() -> Outcome {
        Outcome { gives: Type::Never, fails: Failures::new(), outside: Effects::new() }
    }

    /// After an error, so that it doesn't lead to more of them.
    pub fn broken() -> Outcome {
        Outcome {
            gives: Type::Never,
            fails: Failures::from([Reason::Open(None)]),
            outside: Effects::from([Effect::Open(None)]),
        }
    }
}

impl Type {
    pub fn list(item: Type) -> Type {
        Type::List(Rc::new(item))
    }

    pub fn map(key: Type, value: Type) -> Type {
        Type::Map(Rc::new((key, value)))
    }

    /// `()`, which is also `[]`.
    pub fn nothing() -> Type {
        Type::list(Type::Never)
    }

    pub fn function(code: Code) -> Type {
        Type::Function(Rc::new(BTreeSet::from([code])))
    }

    pub fn is_nothing(&self) -> bool {
        matches!(self, Type::List(item) if **item == Type::Never)
    }

    pub fn is_open(&self) -> bool {
        matches!(self, Type::Unknown(_) | Type::Any)
    }

    /// Puts types next to each other, without looking at what fits.
    pub fn joined(types: impl IntoIterator<Item = Type>) -> Type {
        let mut parts = BTreeSet::new();
        for ty in types {
            match ty {
                Type::Never => {}
                Type::Joined(more) => parts.extend(more.iter().cloned()),
                other => {
                    parts.insert(other);
                }
            }
        }
        if parts.len() > 1 {
            return Type::Joined(Rc::new(parts));
        }
        parts.pop_first().unwrap_or(Type::Never)
    }
}

impl Record {
    pub fn field(&self, name: &str) -> Option<&Type> {
        self.fields.iter().find(|(field, _)| **field == *name).map(|(_, ty)| ty)
    }

    pub fn same_fields(&self, other: &Record) -> bool {
        self.fields.iter().map(|(name, _)| name).eq(other.fields.iter().map(|(name, _)| name))
    }
}
