//! The front end of the Rostfri language.
//!
//! Source text goes through three stages:
//!
//! 1. [`lexer`] cuts it into tokens,
//! 2. [`layout`] turns line breaks and indentation into tokens of their own,
//! 3. [`parser`] builds the syntax tree in [`ast`].
//!
//! [`format`] writes a program in the standard layout.

pub mod ast;
pub mod diagnostic;
pub mod format;
pub mod layout;
pub mod lexer;
pub mod parser;

pub use diagnostic::{Diagnostic, Span};
pub use format::{check_layout, format};
pub use parser::parse;
