//! What a program works with while it runs. Nothing here ever changes once it is made.

use std::cmp::Ordering;
use std::collections::BTreeMap;
use std::ops::Deref;
use std::rc::Rc;

use crate::ast;
use crate::number::Number;
use crate::program::{Native, Program, TypeId, VariantId};

/// `'p` is the program: functions and names of fields point into it.
#[derive(Clone)]
pub enum Value<'p> {
    Number(Number),
    Text(Rc<str>),
    /// Also `()` and every map with the keys 0, 1, 2 and so on, since they are the same.
    List(List<'p>),
    /// A record or a map, or both at once.
    Product(Rc<Product<'p>>),
    /// A value of a type that isn't made of fields, such as `Board -> [Cell]`.
    Wrapped(Rc<Wrapped<'p>>),
    Variant(Rc<Variant<'p>>),
    Function(Function<'p>),
    /// `[key] -> value` on its way to the loop that makes a map of it.
    Entry(Rc<(Value<'p>, Value<'p>)>),
}

pub struct Product<'p> {
    pub ty: Option<TypeId>,
    pub fields: BTreeMap<&'p str, Value<'p>>,
    pub entries: BTreeMap<Value<'p>, Value<'p>>,
}

pub struct Wrapped<'p> {
    pub ty: TypeId,
    /// Never `Wrapped` itself.
    pub value: Value<'p>,
}

pub struct Variant<'p> {
    pub id: VariantId,
    pub holds: Option<Value<'p>>,
}

#[derive(Clone)]
pub enum Function<'p> {
    Native(Native),
    Written {
        /// The file it stands in.
        module: usize,
        function: &'p ast::Function,
        /// The values of all names around it.
        around: Rc<[Value<'p>]>,
    },
}

/// A list, or the rest of one. Taking off the first item copies nothing.
#[derive(Clone)]
pub struct List<'p> {
    items: Rc<[Value<'p>]>,
    from: usize,
    to: usize,
}

impl<'p> List<'p> {
    /// The items from one place up to another.
    pub fn part(&self, from: usize, to: usize) -> List<'p> {
        List { items: self.items.clone(), from: self.from + from, to: self.from + to }
    }
}

impl<'p> From<Vec<Value<'p>>> for List<'p> {
    fn from(items: Vec<Value<'p>>) -> Self {
        List { from: 0, to: items.len(), items: items.into() }
    }
}

impl<'p> Deref for List<'p> {
    type Target = [Value<'p>];

    fn deref(&self) -> &[Value<'p>] {
        &self.items[self.from..self.to]
    }
}

impl<'p> Value<'p> {
    /// `()`, which is also `[]`.
    pub fn nothing() -> Value<'p> {
        Value::list(Vec::new())
    }

    pub fn is_nothing(&self) -> bool {
        matches!(self, Value::List(items) if items.is_empty())
    }

    pub fn list(items: Vec<Value<'p>>) -> Value<'p> {
        Value::List(items.into())
    }

    pub fn text(text: impl Into<Rc<str>>) -> Value<'p> {
        Value::Text(text.into())
    }

    /// A record or a map without a type.
    pub fn product(
        fields: BTreeMap<&'p str, Value<'p>>,
        entries: BTreeMap<Value<'p>, Value<'p>>,
    ) -> Value<'p> {
        let is_list = fields.is_empty()
            && entries
                .keys()
                .enumerate()
                .all(|(at, key)| matches!(key, Value::Number(n) if *n == Number::from(at)));
        if is_list {
            return Value::list(entries.into_values().collect());
        }
        Value::Product(Rc::new(Product { ty: None, fields, entries }))
    }

    /// Without the type that was put around it.
    pub fn plain(&self) -> &Value<'p> {
        match self {
            Value::Wrapped(wrapped) => &wrapped.value,
            _ => self,
        }
    }

    /// What it holds by key, or nothing if it isn't a list, a map or a record.
    pub fn entries(&self) -> Option<Vec<(Value<'p>, Value<'p>)>> {
        match self.plain() {
            Value::List(items) => Some(
                items.iter().enumerate().map(|(at, item)| (Value::Number(at.into()), item.clone())).collect(),
            ),
            Value::Product(product) => {
                Some(product.entries.iter().map(|(key, value)| (key.clone(), value.clone())).collect())
            }
            _ => None,
        }
    }

    /// The same as `entries`, without the keys.
    pub fn items(&self) -> Option<List<'p>> {
        match self.plain() {
            Value::List(items) => Some(items.clone()),
            Value::Product(product) => Some(product.entries.values().cloned().collect::<Vec<_>>().into()),
            _ => None,
        }
    }

    pub fn is_function(&self) -> bool {
        matches!(self, Value::Function(_))
    }

    /// What it is, for errors.
    pub fn describe(&self, program: &Program) -> String {
        match self {
            Value::Number(_) => "a number".to_string(),
            Value::Text(_) => "a text".to_string(),
            Value::List(items) if items.is_empty() => "nothing".to_string(),
            Value::List(_) => "a list".to_string(),
            Value::Product(product) => match product.ty {
                Some(ty) => format!("`{}`", program.types[ty.0].name),
                None if product.fields.is_empty() => "a map".to_string(),
                None => "a record".to_string(),
            },
            Value::Wrapped(wrapped) => format!("`{}`", program.types[wrapped.ty.0].name),
            Value::Variant(variant) => format!("`{}`", program.variants[variant.id.0].name),
            Value::Function(_) => "a function".to_string(),
            Value::Entry(_) => "a key with a value".to_string(),
        }
    }

    /// As it looks in a program. Fields stand in the order of the alphabet, so that equal values
    /// always look the same.
    pub fn written(&self, program: &Program) -> String {
        match self {
            Value::Number(number) => number.to_string(),
            Value::Text(text) => {
                let mut out = String::from("\"");
                for c in text.chars() {
                    match c {
                        '\n' => out.push_str("\\n"),
                        '\t' => out.push_str("\\t"),
                        '"' | '\\' => out.extend(['\\', c]),
                        '{' | '}' => out.extend([c, c]),
                        _ => out.push(c),
                    }
                }
                out.push('"');
                out
            }
            Value::List(items) => {
                let items: Vec<String> = items.iter().map(|item| item.written(program)).collect();
                format!("[{}]", items.join(", "))
            }
            Value::Product(product) => {
                let fields = product
                    .fields
                    .iter()
                    .map(|(name, value)| format!("{name} -> {}", value.written(program)));
                let entries = product.entries.iter().map(|(key, value)| row(key, value, program));
                let parts = format!("({})", fields.chain(entries).collect::<Vec<_>>().join(", "));
                match product.ty {
                    Some(ty) => format!("{} -> {parts}", program.types[ty.0].name),
                    None => parts,
                }
            }
            Value::Wrapped(wrapped) => {
                format!("{} -> {}", program.types[wrapped.ty.0].name, wrapped.value.written(program))
            }
            Value::Variant(variant) => {
                let name = program.variants[variant.id.0].name;
                match &variant.holds {
                    Some(holds) => format!("{name} -> {}", holds.written(program)),
                    None => name.to_string(),
                }
            }
            Value::Function(_) => "(a function)".to_string(),
            Value::Entry(entry) => format!("({})", row(&entry.0, &entry.1, program)),
        }
    }
}

/// `"tea" -> 3`, or `[Red] -> 3` for a key that isn't a text or a number.
fn row(key: &Value, value: &Value, program: &Program) -> String {
    let (shown, value) = (key.written(program), value.written(program));
    // A fraction such as `1/3` is a calculation.
    let is_literal = matches!(key, Value::Text(_)) || matches!(key, Value::Number(_)) && !shown.contains('/');
    if is_literal { format!("{shown} -> {value}") } else { format!("[{shown}] -> {value}") }
}

/// Whether this is nothing, or a list of nothing.
pub fn gives_nothing(value: &Value) -> bool {
    matches!(value, Value::List(items) if items.iter().all(gives_nothing))
}

/// `==` compares by content. A list and a map with the same keys are the same, and so are a value of
/// a type such as `Board -> [Cell]` and the plain list in it.
impl Ord for Value<'_> {
    fn cmp(&self, other: &Self) -> Ordering {
        let (a, b) = (self.plain(), other.plain());
        match (a, b) {
            (Value::Number(a), Value::Number(b)) => a.cmp(b),
            (Value::Text(a), Value::Text(b)) => a.cmp(b),
            (Value::List(a), Value::List(b)) => a.iter().cmp(b.iter()),
            (Value::Product(a), Value::Product(b)) => {
                a.ty.cmp(&b.ty).then_with(|| a.fields.cmp(&b.fields)).then_with(|| a.entries.cmp(&b.entries))
            }
            (Value::Variant(a), Value::Variant(b)) => a.id.cmp(&b.id).then_with(|| a.holds.cmp(&b.holds)),
            _ => a.rank().cmp(&b.rank()),
        }
    }
}

impl Value<'_> {
    /// Orders values of different kinds, so that keys of any kind can stand in one map.
    fn rank(&self) -> u8 {
        match self {
            Value::Number(_) => 0,
            Value::Text(_) => 1,
            Value::List(_) => 2,
            Value::Product(_) => 3,
            Value::Variant(_) => 4,
            // These three are never compared: functions and entries aren't data, and `plain` unwraps.
            Value::Wrapped(_) | Value::Function(_) | Value::Entry(_) => 5,
        }
    }
}

impl PartialOrd for Value<'_> {
    fn partial_cmp(&self, other: &Self) -> Option<Ordering> {
        Some(self.cmp(other))
    }
}

impl PartialEq for Value<'_> {
    fn eq(&self, other: &Self) -> bool {
        self.cmp(other) == Ordering::Equal
    }
}

impl Eq for Value<'_> {}
