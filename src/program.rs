//! Loads a program with the files it imports, and finds out what every name in it means.
//!
//! What is wrong with names shows here, before the program runs. What is wrong with types will be
//! found by the type checker, and until then only when the program runs into it.

use std::collections::HashMap;
use std::path::{Path as FilePath, PathBuf};

use crate::ast::*;
use crate::diagnostic::{Diagnostic, Span};
use crate::{format, number::Number, parser};

/// The built-in functions of a module, by name.
type Natives = &'static [(&'static str, Native)];

/// A file of a program, or a module that comes with the language.
pub struct Source {
    /// As it is imported, such as `list`.
    pub name: String,
    /// As it is shown in errors.
    pub path: String,
    pub text: String,
    pub file: File,
    /// Comes with the language.
    pub is_library: bool,
    natives: Natives,
    /// The place of each imported file among the sources.
    imports: HashMap<String, usize>,
}

/// An error in one of the files of a program.
#[derive(Clone, Debug)]
pub struct Problem {
    pub path: Box<str>,
    pub text: Box<str>,
    pub diagnostic: Diagnostic,
    /// Other places that have to do with it.
    pub notes: Vec<Note>,
}

#[derive(Clone, Debug)]
pub struct Note {
    pub path: String,
    pub text: String,
    pub span: Span,
    pub message: String,
}

impl Problem {
    pub fn render(&self) -> String {
        self.render_in(false)
    }

    /// As it is shown in a terminal, with or without colors.
    pub fn render_in(&self, color: bool) -> String {
        let mut text = self.diagnostic.render(&self.path, &self.text, color);
        for note in &self.notes {
            text.push_str(&crate::diagnostic::show_place(
                &note.path,
                &note.text,
                note.span,
                &note.message,
                color,
            ));
        }
        text
    }
}

/// A function that is built in, because it can't be written in Rostfri.
#[derive(Clone, Copy, Debug, PartialEq, Eq, Hash, PartialOrd, Ord)]
pub enum Native {
    Print,
    Assert,
    ListLen,
    Join,
    TextLen,
    Split,
    Chars,
    TextContains,
    ToInt,
    ToNumber,
    Divide,
    Remainder,
    Round,
    Abs,
    ReadLine,
    ReadFile,
    WriteFile,
    Get,
    NextRequest,
    AnswerRequest,
}

impl Native {
    /// Reaches outside the program, so a call needs a `!`.
    pub fn has_effect(self) -> bool {
        use Native::*;
        matches!(self, Print | ReadLine | ReadFile | WriteFile | Get | NextRequest | AnswerRequest)
    }

    pub fn takes(self) -> usize {
        use Native::*;
        match self {
            ReadLine => 0,
            Print | Assert | ListLen | TextLen | Chars | ToInt | ToNumber | Round | Abs | ReadFile | Get
            | NextRequest => 1,
            Join | Split | TextContains | Divide | Remainder | WriteFile => 2,
            AnswerRequest => 3,
        }
    }
}

pub const LIST: usize = 0;
pub const TEXT: usize = 1;
pub const MATH: usize = 2;

/// The modules that come with the language. The first three also hold the methods of lists, texts and
/// numbers.
const LIBRARY: [(&str, &str, Natives); 7] = [
    ("list", include_str!("library/list.fri"), &[("len", Native::ListLen), ("join", Native::Join)]),
    (
        "text",
        "",
        &[
            ("len", Native::TextLen),
            ("split", Native::Split),
            ("chars", Native::Chars),
            ("contains", Native::TextContains),
            ("to_int", Native::ToInt),
            ("to_number", Native::ToNumber),
        ],
    ),
    (
        "math",
        include_str!("library/math.fri"),
        &[
            ("divide", Native::Divide),
            ("remainder", Native::Remainder),
            ("round", Native::Round),
            ("abs", Native::Abs),
        ],
    ),
    ("file", "", &[("read", Native::ReadFile), ("write", Native::WriteFile)]),
    ("input", "", &[("line", Native::ReadLine)]),
    ("net", "", &[("get", Native::Get)]),
    ("server", "", &[("next", Native::NextRequest), ("answer", Native::AnswerRequest)]),
];

// --- loading

/// Reads a file and everything it imports. `read` gives the text of a file, or why it can't be read.
pub fn load(
    path: &FilePath,
    read: &mut dyn FnMut(&FilePath) -> Result<String, String>,
) -> Result<Vec<Source>, Vec<Problem>> {
    let mut loader = Loader { read, sources: Vec::new(), loading: Vec::new(), places: HashMap::new() };
    for (name, text, natives) in LIBRARY {
        let file = parser::parse(text).map_err(|errors| problems(&format!("{name}.fri"), text, errors))?;
        let place = loader.sources.len();
        let imports = HashMap::new();
        let path = format!("{name}.fri (comes with the language)");
        let (name, text) = (name.to_string(), text.to_string());
        loader.places.insert(PathBuf::from(&name), place);
        loader.sources.push(Source { name, path, text, file, is_library: true, natives, imports });
    }
    match (loader.read)(path) {
        Ok(text) => loader.source(path, text)?,
        Err(reason) => {
            let span = Span::new(0, 0);
            let message = format!("this file can't be read: {reason}");
            return Err(problems(&path.display().to_string(), "", vec![Diagnostic::new(span, message)]));
        }
    };
    Ok(loader.sources)
}

fn problems(path: &str, text: &str, errors: Vec<Diagnostic>) -> Vec<Problem> {
    let problem =
        |diagnostic| Problem { path: path.into(), text: text.into(), diagnostic, notes: Vec::new() };
    errors.into_iter().map(problem).collect()
}

struct Loader<'a> {
    read: &'a mut dyn FnMut(&FilePath) -> Result<String, String>,
    sources: Vec<Source>,
    /// The files that are being read, each imported by the one before it.
    loading: Vec<PathBuf>,
    /// Where each file that has been read stands among the sources.
    places: HashMap<PathBuf, usize>,
}

impl Loader<'_> {
    /// Adds a file after everything it imports, and gives its place.
    fn source(&mut self, path: &FilePath, text: String) -> Result<usize, Vec<Problem>> {
        let shown = path.display().to_string();
        let wrong = |errors| problems(&shown, &text, errors);
        let file = parser::parse(&text).map_err(wrong)?;
        let layout = format::check_layout(&text).map_err(wrong)?;
        if !layout.is_empty() {
            return Err(wrong(layout));
        }
        self.loading.push(path.to_path_buf());
        let mut imports = HashMap::new();
        let mut errors = Vec::new();
        for item in &file.items {
            let ItemKind::Import(name) = &item.kind else { continue };
            let library = FilePath::new(&name.name);
            let imported = path.with_file_name(format!("{}.fri", name.name));
            let place = if let Some(place) = self.places.get(library).or_else(|| self.places.get(&imported)) {
                *place
            } else if self.loading.contains(&imported) {
                errors.push(
                    Diagnostic::new(name.span, "these files import each other in a circle")
                        .help("move what both of them need to a third file"),
                );
                continue;
            } else {
                match (self.read)(&imported) {
                    Ok(text) => self.source(&imported, text)?,
                    Err(reason) => {
                        let message = format!("{} can't be read: {reason}", imported.display());
                        errors.push(Diagnostic::new(name.span, message));
                        continue;
                    }
                }
            };
            if imports.insert(name.name.clone(), place).is_some() {
                errors.push(Diagnostic::new(name.span, format!("`{}` is imported twice", name.name)));
            }
        }
        self.loading.pop();
        if !errors.is_empty() {
            return Err(wrong(errors));
        }
        let name = path.file_stem().map_or(String::new(), |stem| stem.to_string_lossy().into_owned());
        let place = self.sources.len();
        self.places.insert(path.to_path_buf(), place);
        self.sources.push(Source { name, path: shown, text, file, is_library: false, natives: &[], imports });
        Ok(place)
    }
}

// --- what names mean

#[derive(Clone, Copy, Debug, PartialEq, Eq, PartialOrd, Ord)]
pub struct TypeId(pub usize);

#[derive(Clone, Copy, Debug, PartialEq, Eq, PartialOrd, Ord)]
pub struct VariantId(pub usize);

#[derive(Clone, Copy, Debug)]
pub enum Meaning {
    /// A name inside a function: its place among all the names that can be used there.
    Local(usize),
    /// A value at the top of a file.
    Global {
        module: usize,
        value: usize,
    },
    Native(Native),
    Module(usize),
    Type(TypeId),
    Variant(VariantId),
}

/// A program where every name has a meaning. It points into the sources.
pub struct Program<'p> {
    /// The last one is the file that was asked for.
    pub modules: Vec<Module<'p>>,
    pub types: Vec<TypeInfo<'p>>,
    pub variants: Vec<VariantInfo<'p>>,
    pub methods: Vec<MethodInfo<'p>>,
}

pub struct Module<'p> {
    pub source: &'p Source,
    pub values: Vec<GlobalValue<'p>>,
    /// Types, variants, values and imports, as seen from inside.
    names: HashMap<&'p str, Meaning>,
    traits: HashMap<&'p str, bool>,
    /// For each expression that is a name, by its `NodeId`.
    meanings: HashMap<NodeId, Meaning>,
}

pub struct GlobalValue<'p> {
    pub name: &'p Ident,
    pub value: &'p Expr,
    exported: bool,
}

pub struct TypeInfo<'p> {
    pub name: &'p str,
    pub module: usize,
    pub definition: &'p Type,
    pub shape: Shape<'p>,
    exported: bool,
}

/// How a value of a type is made.
pub enum Shape<'p> {
    Fields(Fields<'p>),
    /// It has another value in it, as in `Board: [Cell]`.
    Wraps,
    /// It has variants, or is one of several types, so its name makes nothing.
    Choice,
}

#[derive(Default)]
pub struct Fields<'p> {
    /// The names, with what they are when they are left out.
    pub named: Vec<(&'p Ident, Option<&'p Expr>)>,
    /// It also has keys of any kind.
    pub open: bool,
}

/// What a method belongs to.
#[derive(Clone, Copy, Debug, PartialEq, Eq)]
pub enum Holder {
    /// Every list, and every map.
    List,
    Text,
    Number,
    Type(TypeId),
}

pub struct MethodInfo<'p> {
    pub of: Holder,
    pub name: &'p str,
    pub span: Span,
    /// The file it is written in: that of the type, or that of the trait.
    pub module: usize,
    /// The file with the trait that it keeps.
    pub keeps: Option<usize>,
    pub private: bool,
    pub value: &'p Expr,
}

/// A method that a call can mean.
#[derive(Clone, Copy, Debug)]
pub enum Candidate {
    /// One of `Program::methods`.
    Written(usize),
    /// A function from the library.
    Library(Meaning),
}

/// What the name of a method means in one file, for one type.
pub enum Found {
    One(Candidate),
    /// Two or more, each with the file that it comes from. That is a mistake.
    Several(Vec<(Candidate, usize)>),
    /// It keeps a trait from this file, which isn't imported.
    Hidden(Candidate, usize),
    Nothing,
}

pub struct VariantInfo<'p> {
    pub name: &'p str,
    pub module: usize,
    /// The type it belongs to, if that has a name.
    pub owner: Option<TypeId>,
    pub holds: Option<&'p Type>,
    exported: bool,
}

impl Module<'_> {
    pub fn has_trait(&self, name: &str) -> bool {
        self.traits.contains_key(name)
    }

    /// What a name stands for in an expression.
    pub fn meaning(&self, id: NodeId) -> Option<Meaning> {
        self.meanings.get(&id).copied()
    }

    fn native(&self, name: &str) -> Option<Native> {
        self.source.natives.iter().find(|(native, _)| *native == name).map(|(_, native)| *native)
    }

    /// A function by its name, also one that is built in.
    pub fn function(&self, place: usize, name: &str) -> Option<Meaning> {
        if let Some(native) = self.native(name) {
            return Some(Meaning::Native(native));
        }
        let value = self.values.iter().position(|value| value.name.name == name)?;
        Some(Meaning::Global { module: place, value })
    }
}

impl<'p> Program<'p> {
    pub fn new(sources: &'p [Source]) -> Result<Program<'p>, Vec<Problem>> {
        let mut program =
            Program { modules: Vec::new(), types: Vec::new(), variants: Vec::new(), methods: Vec::new() };
        let mut found = Vec::new();
        for (place, source) in sources.iter().enumerate() {
            let mut errors = Vec::new();
            program.collect(place, source, &mut errors);
            let resolver =
                Resolver { program: &program, place, scope: Vec::new(), errors, meanings: HashMap::new() };
            let (meanings, mut errors) = resolver.file(&source.file);
            program.modules[place].meanings = meanings;
            errors.sort_by_key(|error| error.span.start);
            found.extend(problems(&source.path, &source.text, errors));
        }
        if found.is_empty() { Ok(program) } else { Err(found) }
    }

    /// The type or the variant with this name, as seen from a file.
    pub fn constructor(&self, module: usize, path: &Path) -> Option<Meaning> {
        let place = match &path.module {
            None => module,
            Some(name) => match self.modules[module].names.get(name.name.as_str()) {
                Some(Meaning::Module(place)) => *place,
                _ => return None,
            },
        };
        let meaning = *self.modules[place].names.get(path.name.name.as_str())?;
        let visible = match meaning {
            Meaning::Type(id) => self.types[id.0].exported,
            Meaning::Variant(id) => self.variants[id.0].exported,
            _ => return None,
        };
        (visible || place == module).then_some(meaning)
    }

    /// Adds the names at the top of a file.
    fn collect(&mut self, place: usize, source: &'p Source, errors: &mut Vec<Diagnostic>) {
        let mut module = Module {
            source,
            values: Vec::new(),
            names: source
                .imports
                .iter()
                .map(|(name, place)| (name.as_str(), Meaning::Module(*place)))
                .collect(),
            traits: HashMap::new(),
            meanings: HashMap::new(),
        };
        let mut taken = |names: &mut HashMap<&'p str, Meaning>, name: &'p Ident, meaning| {
            if names.insert(&name.name, meaning).is_some() {
                errors.push(Diagnostic::new(
                    name.span,
                    format!("`{}` already has a meaning in this file", name.name),
                ));
            }
        };
        for item in &source.file.items {
            match &item.kind {
                ItemKind::Import(_) | ItemKind::Method(_) => {}
                ItemKind::Trait { name, .. } => {
                    module.traits.insert(&name.name, item.exported);
                }
                ItemKind::Value { name, value } => {
                    let meaning = Meaning::Global { module: place, value: module.values.len() };
                    taken(&mut module.names, name, meaning);
                    module.values.push(GlobalValue { name, value, exported: item.exported });
                }
                ItemKind::Type { name, definition, .. } => {
                    let id = TypeId(self.types.len());
                    taken(&mut module.names, name, Meaning::Type(id));
                    self.types.push(TypeInfo {
                        name: &name.name,
                        module: place,
                        definition,
                        shape: shape(definition),
                        exported: item.exported,
                    });
                    let mut variants = Vec::new();
                    collect_variants(definition, Some(id), &mut variants);
                    for (variant, owner) in variants {
                        let id = VariantId(self.variants.len());
                        taken(&mut module.names, &variant.name, Meaning::Variant(id));
                        self.variants.push(VariantInfo {
                            name: &variant.name.name,
                            module: place,
                            owner,
                            holds: variant.holds.as_ref(),
                            exported: item.exported,
                        });
                    }
                }
            }
        }
        self.modules.push(module);

        // Methods come last, because they can belong to any type, and keep any trait, that is imported.
        for item in &source.file.items {
            if let ItemKind::Method(method) = &item.kind {
                match self.method(place, method) {
                    Ok(info) => self.methods.push(info),
                    Err(error) => errors.push(error),
                }
            }
        }
    }

    /// Checks where a method stands: in the file of its type, or in the file of the trait that it keeps.
    fn method(&self, place: usize, method: &'p Method) -> Result<MethodInfo<'p>, Diagnostic> {
        let name = method.name.name.name.as_str();
        let name_span = method.name.name.span;
        let of = match &method.owner {
            Owner::List => Holder::List,
            Owner::Text => Holder::Text,
            Owner::Number => Holder::Number,
            Owner::Type(path) => match self.constructor(place, path) {
                Some(Meaning::Type(id)) => Holder::Type(id),
                Some(_) => {
                    let message = format!("`{}` is a variant, not a type", path.name.name);
                    return Err(Diagnostic::new(method.owner_span, message)
                        .help("a method belongs to the whole type, and can have an arm for each variant"));
                }
                None => {
                    let message = format!("there is no type `{}` here", path.name.name);
                    return Err(Diagnostic::new(method.owner_span, message));
                }
            },
        };
        let info = if let Holder::Type(id) = of { Some(&self.types[id.0]) } else { None };
        let is_home = info.is_some_and(|info| info.module == place);
        let own_trait = self.modules[place].has_trait(name).then_some(place);

        let keeps = match &method.name.module {
            Some(module) if is_home => {
                let Some(Meaning::Module(file)) = self.modules[place].names.get(module.name.as_str()) else {
                    return Err(not_imported(module));
                };
                if self.modules[*file].traits.get(name) != Some(&true) {
                    let message = format!("`{}` exports no trait `{name}`", module.name);
                    return Err(Diagnostic::new(name_span, message));
                }
                Some(*file)
            }
            Some(module) => {
                let message = format!("neither the type nor the trait `{name}` is from this file");
                return Err(Diagnostic::new(method.owner_span.to(name_span), message).help(format!(
                    "write the method in `{}`, make a type of your own around this one, or send a function",
                    module.name
                )));
            }
            None if is_home || own_trait.is_some() => own_trait,
            None => {
                let message = format!("this type isn't from this file, and `{name}` is no trait in it");
                return Err(Diagnostic::new(method.owner_span.to(name_span), message)
                    .help(format!("write a function, `{name} = ..`, or a trait, `{name}: (This) => ..`")));
            }
        };

        let holder = self.holder_name(of);
        if self.methods.iter().any(|other| {
            other.of == of && other.name == name && other.keeps == keeps && other.module == place
        }) {
            return Err(Diagnostic::new(name_span, format!("`{holder}` already has a method `{name}`")));
        }
        if let Some(info) = info {
            if let Shape::Fields(fields) = &info.shape
                && fields.named.iter().any(|(field, _)| field.name == name)
            {
                return Err(Diagnostic::new(name_span, format!("`{holder}` already has a field `{name}`")));
            }
            // A variant knows its type, but a `5` doesn't, so it wouldn't find the method.
            if let TypeKind::Either(_) = info.definition.kind {
                let message = format!("`{holder}` isn't only variants, so it can't have methods");
                return Err(Diagnostic::new(method.owner_span, message)
                    .help("put the other types in variants, such as `Number: number`"));
            }
        }
        Ok(MethodInfo {
            of,
            name,
            span: method.span,
            module: place,
            keeps,
            private: method.private,
            value: &method.value,
        })
    }

    /// What stands before the dot of a method.
    pub fn holder_name(&self, of: Holder) -> &'p str {
        match of {
            Holder::List => "[]",
            Holder::Text => "string",
            Holder::Number => "number",
            Holder::Type(id) => self.types[id.0].name,
        }
    }

    /// The function in the library that works on a list, a text or a number.
    pub fn from_library(&self, of: Holder, name: &str) -> Option<Meaning> {
        self.modules[library(of)?].function(library(of)?, name)
    }

    /// The method with this name, as seen from the file `here`.
    pub fn find_method(&self, here: usize, of: Holder, name: &str) -> Found {
        let written =
            || self.methods.iter().enumerate().filter(|(_, info)| info.of == of && info.name == name);
        // In the file with a trait, its name means the trait.
        if self.modules[here].has_trait(name) {
            let own = written().find(|(_, info)| info.keeps == Some(here));
            return own.map_or(Found::Nothing, |(at, _)| Found::One(Candidate::Written(at)));
        }
        let imports = &self.modules[here].source.imports;
        let mut seen = Vec::new();
        let mut hidden = Found::Nothing;
        if let (Some(meaning), Some(library)) = (self.from_library(of, name), library(of)) {
            seen.push((Candidate::Library(meaning), library));
        }
        for (at, info) in written() {
            let method = Candidate::Written(at);
            let home = if let Holder::Type(id) = of { Some(self.types[id.0].module) } else { None };
            match info.keeps {
                Some(file) if home != Some(file) => {
                    if imports.values().any(|place| *place == file) {
                        seen.push((method, file));
                    } else {
                        hidden = Found::Hidden(method, file);
                    }
                }
                _ => seen.push((method, info.module)),
            }
        }
        match seen[..] {
            [] => hidden,
            [(method, _)] => Found::One(method),
            _ => Found::Several(seen),
        }
    }
}

/// The file in the library with the functions for this.
fn library(of: Holder) -> Option<usize> {
    match of {
        Holder::List => Some(LIST),
        Holder::Text => Some(TEXT),
        Holder::Number => Some(MATH),
        Holder::Type(_) => None,
    }
}

fn not_imported(name: &Ident) -> Diagnostic {
    Diagnostic::new(name.span, format!("`{}` isn't imported", name.name))
        .help(format!("write `import {}` at the top of the file", name.name))
}

fn shape(definition: &Type) -> Shape<'_> {
    match &definition.kind {
        TypeKind::Both(parts) => match parts.first() {
            Some(first) => shape(first),
            _ => Shape::Wraps,
        },
        TypeKind::Variants(_) | TypeKind::Either(_) => Shape::Choice,
        TypeKind::Product(rows) => {
            let fields = fields(rows);
            if fields.named.is_empty() { Shape::Wraps } else { Shape::Fields(fields) }
        }
        _ => Shape::Wraps,
    }
}

pub fn fields(rows: &[Row]) -> Fields<'_> {
    let mut fields = Fields::default();
    for row in rows {
        match row {
            Row::Field { name, default, .. } => fields.named.push((name, default.as_ref())),
            Row::Open { .. } => fields.open = true,
        }
    }
    fields
}

/// All variants in a type, also in types without a name inside it. Those belong to no named type.
fn collect_variants<'p>(ty: &'p Type, owner: Option<TypeId>, found: &mut Vec<(&'p Variant, Option<TypeId>)>) {
    match &ty.kind {
        TypeKind::Variants(variants) => {
            for variant in variants {
                found.push((variant, owner));
                if let Some(holds) = &variant.holds {
                    collect_variants(holds, None, found);
                }
            }
        }
        TypeKind::Either(types) | TypeKind::Both(types) => {
            types.iter().for_each(|ty| collect_variants(ty, owner, found))
        }
        TypeKind::List(item) => collect_variants(item, None, found),
        TypeKind::Product(rows) => {
            for row in rows {
                match row {
                    Row::Field { ty, .. } => collect_variants(ty, None, found),
                    Row::Open { key, value } => {
                        collect_variants(key, None, found);
                        collect_variants(value, None, found);
                    }
                }
            }
        }
        TypeKind::Int
        | TypeKind::Number
        | TypeKind::String
        | TypeKind::Named { .. }
        | TypeKind::Function(_) => {}
    }
}

/// Goes through one file and gives every name a meaning.
struct Resolver<'a, 'p> {
    program: &'a Program<'p>,
    place: usize,
    /// The names that can be used here. The interpreter keeps their values in the same order.
    scope: Vec<&'p str>,
    errors: Vec<Diagnostic>,
    meanings: HashMap<NodeId, Meaning>,
}

impl<'p> Resolver<'_, 'p> {
    fn module(&self) -> &Module<'p> {
        &self.program.modules[self.place]
    }

    fn error(&mut self, span: Span, message: impl Into<String>) {
        self.errors.push(Diagnostic::new(span, message));
    }

    fn file(mut self, file: &'p File) -> (HashMap<NodeId, Meaning>, Vec<Diagnostic>) {
        for item in &file.items {
            match &item.kind {
                ItemKind::Import(_) => {}
                ItemKind::Value { value, .. } | ItemKind::Method(Method { value, .. }) => self.expr(value),
                ItemKind::Type { open, definition, .. } => {
                    let open: Vec<&str> = open.iter().map(|name| name.name.as_str()).collect();
                    self.ty(definition, &open);
                }
                ItemKind::Trait { signature, .. } => self.signature(signature, &["This"]),
            }
        }
        (self.meanings, self.errors)
    }

    // --- types

    fn ty(&mut self, ty: &'p Type, open: &[&str]) {
        match &ty.kind {
            TypeKind::Int | TypeKind::Number | TypeKind::String => {}
            TypeKind::Named { name, open: with } => {
                with.iter().for_each(|ty| self.ty(ty, open));
                if name.module.is_none() && open.contains(&name.name.name.as_str()) {
                    return;
                }
                match self.constructor(name) {
                    Some(Meaning::Variant(_)) => {
                        self.error(ty.span, format!("`{}` is a variant, not a type", name.name.name));
                    }
                    Some(_) => {}
                    None => {
                        self.unknown_constructor(name);
                        if let Some(error) = self.errors.last_mut().filter(|_| name.module.is_none()) {
                            error.help = Some(
                                "to make a new variant, write it on a line of its own under the name of the type"
                                    .to_string(),
                            );
                        }
                    }
                }
            }
            TypeKind::List(item) => self.ty(item, open),
            TypeKind::Product(rows) => {
                let mut names: Vec<&str> = Vec::new();
                for row in rows {
                    match row {
                        Row::Field { name, ty, default, .. } => {
                            if names.contains(&name.name.as_str()) {
                                self.error(name.span, format!("there are two fields called `{}`", name.name));
                            }
                            names.push(&name.name);
                            self.ty(ty, open);
                            if let Some(default) = default {
                                self.expr(default);
                            }
                        }
                        Row::Open { key, value } => {
                            self.ty(key, open);
                            self.ty(value, open);
                        }
                    }
                }
            }
            TypeKind::Variants(variants) => {
                variants.iter().filter_map(|variant| variant.holds.as_ref()).for_each(|ty| self.ty(ty, open));
            }
            TypeKind::Either(types) => {
                let has_number = types.iter().any(|ty| matches!(ty.kind, TypeKind::Number));
                for ty in types {
                    if has_number && matches!(ty.kind, TypeKind::Int) {
                        self.errors.push(
                            Diagnostic::new(ty.span, "`number` takes every `int` already")
                                .help("leave out one of the two"),
                        );
                    }
                    self.ty(ty, open);
                }
            }
            TypeKind::Both(types) => {
                self.errors.push(
                    Diagnostic::new(ty.span, "joining two types with `&` can't be done yet")
                        .help("write all the fields in one type"),
                );
                types.iter().for_each(|ty| self.ty(ty, open));
            }
            TypeKind::Function(signature) => self.signature(signature, open),
        }
    }

    fn signature(&mut self, signature: &'p Signature, open: &[&str]) {
        let types = signature.takes.iter().chain([&signature.gives]).chain(&signature.fails);
        types.for_each(|ty| self.ty(ty, open));
    }

    fn constructor(&self, path: &Path) -> Option<Meaning> {
        self.program.constructor(self.place, path)
    }

    fn unknown_constructor(&mut self, path: &Path) {
        if let Some(module) = &path.module {
            if matches!(self.module().names.get(module.name.as_str()), Some(Meaning::Module(_))) {
                self.error(path.name.span, format!("`{}` exports no `{}`", module.name, path.name.name));
            } else {
                self.errors.push(not_imported(module));
            }
        } else {
            self.error(path.name.span, format!("there is no type or variant called `{}`", path.name.name));
        }
    }

    // --- names

    /// Adds a name that gets its value here.
    fn bind(&mut self, name: &'p Ident) {
        if name.name != "_" && self.scope.contains(&name.name.as_str()) {
            self.errors.push(
                Diagnostic::new(name.span, format!("`{}` already has a value here", name.name))
                    .help("a name gets its value once, so give this one another name"),
            );
        }
        self.scope.push(&name.name);
    }

    /// Reads something, and forgets the names it added.
    fn scoped(&mut self, read: impl FnOnce(&mut Self)) {
        let names = self.scope.len();
        read(self);
        self.scope.truncate(names);
    }

    fn name(&mut self, id: NodeId, name: &str, span: Span) {
        let local = self.scope.iter().rposition(|other| *other == name).map(Meaning::Local);
        let meaning = local
            .or_else(|| self.module().names.get(name).copied())
            .or_else(|| self.module().native(name).map(Meaning::Native))
            .or(match name {
                "print" => Some(Meaning::Native(Native::Print)),
                "assert" => Some(Meaning::Native(Native::Assert)),
                _ => None,
            });
        match meaning {
            Some(meaning) => {
                self.meanings.insert(id, meaning);
            }
            None => {
                let error = Diagnostic::new(span, format!("there is nothing called `{name}` here"));
                self.errors.push(match name {
                    "true" | "false" => error.help("a test succeeds or fails; it gives no value"),
                    _ if LIBRARY.iter().any(|(library, ..)| *library == name) => {
                        error.help(format!("write `import {name}` at the top of the file"))
                    }
                    _ if self.module().has_trait(name) => {
                        error.help(format!("call it on a value, `thing.{name}()`"))
                    }
                    _ => error,
                });
            }
        }
    }

    // --- expressions

    fn expr(&mut self, expr: &'p Expr) {
        match &expr.kind {
            ExprKind::Number(_) => {}
            ExprKind::Text(parts) => {
                for part in parts {
                    if let TextPart::Hole { value, .. } = part {
                        self.expr(value);
                    }
                }
            }
            ExprKind::Name(name) => {
                self.name(expr.id, name, expr.span);
                if let Some(Meaning::Module(_)) = self.meanings.get(&expr.id) {
                    self.errors.push(
                        Diagnostic::new(expr.span, format!("`{name}` is a file, not a value"))
                            .help(format!("name something in it, as in `{name}.first`")),
                    );
                }
            }
            ExprKind::Constructor(_) => {
                self.construct(expr, None);
            }
            ExprKind::Record(parts) => self.parts(parts),
            ExprKind::List(parts) => {
                for part in parts {
                    if let Part::Named { value, .. } | Part::Keyed { value, .. } = part {
                        self.errors.push(
                            Diagnostic::new(value.span, "an item in `[ ]` has no name or key of its own")
                                .help("use `( )` for fields and keys"),
                        );
                    }
                }
                self.parts(parts);
            }
            ExprKind::Access { value, name } => self.access(expr, value, name),
            ExprKind::Call { function, arguments, .. } => {
                if !self.construct(function, Some((arguments, expr.span))) {
                    match &function.kind {
                        // A method is found when the program runs, because that depends on the value.
                        ExprKind::Access { value, name } => {
                            if !self.member(function, value, name) {
                                self.expr(value);
                            }
                        }
                        _ => self.expr(function),
                    }
                    for argument in arguments {
                        if !matches!(argument, Part::Value(_)) {
                            self.errors.push(
                                Diagnostic::new(
                                    expr.span,
                                    "a function takes its values in order, without names",
                                )
                                .help(
                                    "only types and variants take `name = value`, `[key] = value` and `...`",
                                ),
                            );
                            break;
                        }
                    }
                }
                self.parts(arguments);
            }
            ExprKind::Lookup { map, key } => {
                self.expr(map);
                self.expr(key);
            }
            ExprKind::Negate(value)
            | ExprKind::Not(value)
            | ExprKind::Question(value)
            | ExprKind::Fits { value, .. } => self.expr(value),
            ExprKind::Binary { operator, left, right } => {
                self.expr(left);
                self.expr(right);
                let method = match operator {
                    Operator::Divide => "divide",
                    Operator::Remainder => "remainder",
                    _ => return,
                };
                let safe = matches!(&right.kind, ExprKind::Number(n) if Number::parse(n).is_some_and(|n| !n.is_zero()));
                if !safe {
                    self.errors.push(
                        Diagnostic::new(right.span, "only a written number other than 0 can stand here")
                            .help(format!("use `a.{method}(b)`, which fails if `b` is 0")),
                    );
                }
            }
            ExprKind::And(left, right) | ExprKind::Or(left, right) => {
                self.expr(left);
                self.expr(right);
            }
            ExprKind::Pipe { value, function } | ExprKind::OrReason { value, function } => {
                self.expr(value);
                self.function(function);
            }
            ExprKind::Function(function) => self.function(function),
            ExprKind::If { tests, then, otherwise } => {
                tests.iter().chain([&**then]).chain(otherwise.as_deref()).for_each(|expr| self.expr(expr));
            }
            ExprKind::For { steps, gives } => self.scoped(|r| {
                r.steps(steps);
                r.outcome(gives);
            }),
        }
    }

    fn outcome(&mut self, gives: &'p Outcome) {
        match gives {
            Outcome::Value(value) => self.expr(value),
            Outcome::Keyed { key, value } => {
                self.expr(key);
                self.expr(value);
            }
        }
    }

    fn parts(&mut self, parts: &'p [Part]) {
        let mut names: Vec<&[Ident]> = Vec::new();
        for part in parts {
            match part {
                Part::Value(value) | Part::Spread(value) => self.expr(value),
                Part::Named { path, value } => {
                    let same =
                        |other: &&[Ident]| other.iter().map(|n| &n.name).eq(path.iter().map(|n| &n.name));
                    if names.iter().any(same) {
                        self.error(path[0].span, format!("`{}` is written twice", path[0].name));
                    }
                    names.push(path);
                    self.expr(value);
                }
                Part::Keyed { key, value } => {
                    self.expr(key);
                    self.expr(value);
                }
            }
        }
    }

    /// `value.name` that isn't called.
    fn access(&mut self, expr: &'p Expr, value: &'p Expr, name: &'p Ident) {
        if self.construct(expr, None) || self.member(expr, value, name) {
            return;
        }
        if name.name.starts_with(char::is_uppercase) {
            self.error(name.span, "only a file has types and variants in it");
        }
        self.expr(value);
    }

    /// Whether this is something in another file, such as `list.sum`.
    fn member(&mut self, expr: &'p Expr, value: &'p Expr, name: &'p Ident) -> bool {
        let ExprKind::Name(file) = &value.kind else { return false };
        if self.scope.contains(&file.as_str()) {
            return false;
        }
        let Some(Meaning::Module(place)) = self.module().names.get(file.as_str()).copied() else {
            return false;
        };
        let module = &self.program.modules[place];
        let exported = match module.function(place, &name.name) {
            Some(Meaning::Global { value, .. }) if !module.values[value].exported => None,
            other => other,
        };
        match exported {
            Some(meaning) => {
                self.meanings.insert(expr.id, meaning);
            }
            None if module.has_trait(&name.name) => self.errors.push(
                Diagnostic::new(name.span, format!("`{}` is a trait", name.name))
                    .help(format!("call it on a value, `thing.{}()`", name.name)),
            ),
            None => self.error(name.span, format!("`{file}` exports no `{}`", name.name)),
        }
        true
    }

    /// Whether this is a type or a variant. With arguments, it is called.
    fn construct(&mut self, expr: &'p Expr, call: Option<(&'p [Part], Span)>) -> bool {
        let path = match &expr.kind {
            ExprKind::Constructor(name) => {
                Path { module: None, name: Ident { name: name.clone(), span: expr.span } }
            }
            ExprKind::Access { value, name } if name.name.starts_with(char::is_uppercase) => {
                match &value.kind {
                    ExprKind::Name(module) => Path {
                        module: Some(Ident { name: module.clone(), span: value.span }),
                        name: name.clone(),
                    },
                    _ => return false,
                }
            }
            _ => return false,
        };
        let name = &path.name.name;
        let Some(meaning) = self.constructor(&path) else {
            self.unknown_constructor(&path);
            return true;
        };
        self.meanings.insert(expr.id, meaning);
        let program = self.program;
        match (meaning, call) {
            (Meaning::Variant(id), Some((_, span))) if program.variants[id.0].holds.is_none() => {
                self.error(span, format!("`{name}` holds nothing, so it stands without brackets"));
            }
            (Meaning::Variant(id), None) if program.variants[id.0].holds.is_some() => {
                self.error(expr.span, format!("`{name}` holds a value, so it needs brackets"));
            }
            (Meaning::Variant(id), Some((parts, span))) => {
                if let Some(Type { kind: TypeKind::Product(rows), .. }) = program.variants[id.0].holds {
                    let fields = fields(rows);
                    if !fields.named.is_empty() && !matches!(parts, [Part::Value(_)]) {
                        self.fields(name, &fields, parts, span);
                    }
                }
            }
            (Meaning::Type(_), None) => self.error(expr.span, format!("`{name}` is a type, not a value")),
            (Meaning::Type(id), Some((parts, span))) => match &program.types[id.0].shape {
                Shape::Choice => self.errors.push(
                    Diagnostic::new(
                        span,
                        format!("`{name}` is one of several things, so it can't be made by its name"),
                    )
                    .help("write the variant or the value itself"),
                ),
                Shape::Fields(fields) => self.fields(name, fields, parts, span),
                Shape::Wraps => {}
            },
            _ => {}
        }
        if let Some((parts, span)) = call {
            let values = parts.iter().filter(|part| matches!(part, Part::Value(_))).count();
            if values > 1 || values == 1 && parts.len() > 1 {
                self.errors.push(
                    Diagnostic::new(
                        span,
                        format!("`{name}` takes one value, or fields and keys with their names"),
                    )
                    .help("write `name = value` for each field"),
                );
            }
        }
        true
    }

    /// Checks the names of the fields when a value is made.
    fn fields(&mut self, name: &str, fields: &Fields, parts: &'p [Part], span: Span) {
        for part in parts {
            if let Part::Named { path, .. } = part
                && !fields.named.iter().any(|(field, _)| field.name == path[0].name)
            {
                self.error(path[0].span, format!("`{name}` has no field `{}`", path[0].name));
            }
            if let Part::Value(value) = part {
                self.errors.push(
                    Diagnostic::new(value.span, format!("`{name}` has fields, so each value needs a name"))
                        .help(format!("write `{name}({} = ..)`", fields.named[0].0.name)),
                );
                return;
            }
        }
        if parts.iter().any(|part| matches!(part, Part::Spread(_))) {
            return;
        }
        let written = |field: &str| {
            parts.iter().any(|p| matches!(p, Part::Named { path, .. } if path[0].name == field))
        };
        let missing: Vec<String> = fields
            .named
            .iter()
            .filter(|(field, default)| default.is_none() && !written(&field.name))
            .map(|(field, _)| format!("`{}`", field.name))
            .collect();
        if !missing.is_empty() {
            self.error(span, format!("`{name}` needs {}", missing.join(" and ")));
        }
    }

    // --- if, for and functions

    fn steps(&mut self, steps: &'p [HeadStep]) {
        for step in steps {
            match step {
                HeadStep::Loop { key, pattern, source } => {
                    self.expr(source);
                    if let Some(key) = key {
                        self.pattern(key);
                    }
                    self.pattern(pattern);
                }
                HeadStep::Match { pattern, value } => {
                    self.expr(value);
                    self.pattern(pattern);
                }
                HeadStep::Test(value) => {
                    self.expr(value);
                }
            }
        }
    }

    fn function(&mut self, function: &'p Function) {
        for arm in &function.arms {
            self.scoped(|r| {
                let names = r.scope.len();
                for (at, choice) in arm.choices.iter().enumerate() {
                    // Every choice of an arm has to give the same names.
                    let before = r.scope[names..].to_vec();
                    r.scope.truncate(names);
                    let span = match choice {
                        Choice::Value(patterns) | Choice::Failure(patterns) => {
                            patterns.iter().for_each(|pattern| r.pattern(pattern));
                            patterns.first().map_or(arm.span, |pattern| pattern.span)
                        }
                        Choice::AnyFailure(span) => *span,
                    };
                    if at > 0 && before != r.scope[names..] {
                        r.error(span, "every choice of an arm has to give the same names, in the same order");
                    }
                }
                r.body(&arm.body);
            });
        }
    }

    fn body(&mut self, body: &'p Body) {
        for (at, step) in body.steps.iter().enumerate() {
            match step {
                Step::Name { name, value } => {
                    self.expr(value);
                    self.bind(name);
                    let only = format!("leave out `{} =`, or add a line after this one", name.name);
                    self.not_last(at + 1 == body.steps.len(), name.span, &only);
                }
                Step::Match { pattern, value } => {
                    self.expr(value);
                    self.pattern(pattern);
                    self.not_last(at + 1 == body.steps.len(), pattern.span, "add a line after this one");
                }
                Step::Keyed { key, value } => {
                    self.expr(key);
                    self.expr(value);
                }
                Step::Expr(value) => self.expr(value),
            }
        }
    }

    fn not_last(&mut self, is_last: bool, span: Span, help: &str) {
        if is_last {
            let message = "the last line of a function has to be what it gives";
            self.errors.push(Diagnostic::new(span, message).help(help));
        }
    }

    // --- patterns

    /// Adds the names of a pattern from left to right, which is also how the interpreter does it.
    fn pattern(&mut self, pattern: &'p Pattern) {
        match &pattern.kind {
            PatternKind::Any { ty } => ty.iter().for_each(|ty| self.ty(ty, &[])),
            PatternKind::Name { name, ty } => {
                ty.iter().for_each(|ty| self.ty(ty, &[]));
                self.bind(name);
            }
            PatternKind::Number(_) | PatternKind::Text(_) => {}
            PatternKind::Variant { name, holds } => {
                match self.constructor(name) {
                    None => self.unknown_constructor(name),
                    Some(Meaning::Variant(id)) => match (self.program.variants[id.0].holds, holds) {
                        (Some(_), None) => self.errors.push(
                            Diagnostic::new(pattern.span, format!("`{}` holds a value", name.name.name))
                                .help(format!("write `{}(_)` if you don't need it", name.name.name)),
                        ),
                        (None, Some(_)) => {
                            self.error(pattern.span, format!("`{}` holds nothing", name.name.name));
                        }
                        _ => {}
                    },
                    Some(_) => self.errors.push(
                        Diagnostic::new(
                            pattern.span,
                            format!("`{}` is a type, not a variant", name.name.name),
                        )
                        .help(format!("write `value: {}`", name.name.name)),
                    ),
                }
                if let Some(holds) = holds {
                    self.pattern(holds);
                }
            }
            PatternKind::List(parts) => {
                let mut rests = 0;
                for part in parts {
                    match part {
                        ListPattern::One(pattern) => self.pattern(pattern),
                        ListPattern::Rest(span, name) => {
                            rests += 1;
                            if rests > 1 {
                                self.error(*span, "a pattern can have `...` only once");
                            }
                            if let Some(name) = name {
                                self.bind(name);
                            }
                        }
                    }
                }
            }
        }
    }
}
