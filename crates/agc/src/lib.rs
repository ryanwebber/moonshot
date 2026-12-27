//! The Apollo Guidance Computer, as the rest of the toolchain needs to know it: words, and the
//! instructions the compiler emits with their costs.

pub mod isa;
mod word;

pub use isa::{Op, OperandKind};
pub use word::Word;
