//! Moonshot's front end: source files and spans, the lexer, the grammar and the AST, and the
//! diagnostics every later stage reports through.

pub mod ast;
pub mod diagnostic;
pub mod index;
pub mod lexer;
pub mod parser;
pub mod source;

pub use diagnostic::{Code, Diagnostic, Diagnostics, ErrorReported, Label, Severity};
pub use source::{FileId, SourceMap, Span};
