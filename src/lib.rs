//! The Rostfri language.
//!
//! Source text goes through three stages:
//!
//! 1. [`lexer`] cuts it into tokens,
//! 2. [`layout`] turns line breaks and indentation into tokens of their own,
//! 3. [`parser`] builds the syntax tree in [`ast`].
//!
//! [`format`] writes a program in the standard layout. [`program`] loads a program with the files it
//! imports and finds out what every name means, [`checker`] works out all types, and [`interpreter`]
//! runs it. All that a program can reach outside itself is in [`world`].

pub mod ast;
pub mod checker;
pub mod color;
pub mod diagnostic;
pub mod format;
pub mod interpreter;
pub mod layout;
pub mod lexer;
pub mod number;
pub mod parser;
pub mod program;
pub mod value;
pub mod world;

pub use diagnostic::{Diagnostic, Span};
pub use format::{check_layout, format};
pub use parser::parse;
