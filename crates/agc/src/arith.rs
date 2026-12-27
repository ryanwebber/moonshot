//! Ones'-complement fixed-point arithmetic, in two layers.
//!
//! - [`machine`] is what the arithmetic instructions do to the registers, bit for bit, as yaAGC
//!   does it. The harness checks it against yaAGC instruction by instruction.
//! - [`fixed`] is what the language's operations mean: typed `sp` and `dp` values, scales,
//!   checks, saturation and wrapping. The compiler folds constants with it, and the generated
//!   differential tests use it as their oracle.

pub mod fixed;
pub mod machine;

pub use fixed::{Fault, Fixed, Precision, Scale, Sp, Ty, Words};
