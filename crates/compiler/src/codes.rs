//! Every diagnostic code the compiler reports. `docs/diagnostics.md` lists each one with its
//! rule and the test that covers it.

use syntax::Code;

pub use syntax::lexer::E_INVALID_CHARACTER;
pub use syntax::parser::E_SYNTAX;

/// A number that isn't a plain whole number: a fraction or a unit.
pub const E_UNSUPPORTED_LITERAL: Code = Code("E0003");
/// A syntax form that parses but has no meaning yet.
pub const E_UNSUPPORTED: Code = Code("E0004");

pub const E_DUPLICATE_DEFINITION: Code = Code("E0101");
pub const E_NO_MAIN: Code = Code("E0102");
pub const E_UNKNOWN_TYPE: Code = Code("E0103");
pub const E_UNKNOWN_NAME: Code = Code("E0104");
pub const E_UNKNOWN_SUB: Code = Code("E0105");
pub const E_UNKNOWN_MODULE: Code = Code("E0106");
pub const E_DUPLICATE_PARAMETER: Code = Code("E0107");
pub const E_CALL_TO_STATE: Code = Code("E0108");

pub const E_UNKNOWN_ARGUMENT: Code = Code("E0201");
pub const E_DUPLICATE_ARGUMENT: Code = Code("E0202");
pub const E_MISSING_ARGUMENT: Code = Code("E0203");
pub const E_NO_VALUE: Code = Code("E0204");
pub const E_UNEXPECTED_RETURN_VALUE: Code = Code("E0205");
pub const E_MISSING_RETURN_VALUE: Code = Code("E0206");
pub const E_MISSING_RETURN: Code = Code("E0207");
pub const E_LITERAL_OUT_OF_RANGE: Code = Code("E0208");

pub const E_UNKNOWN_INSTRUCTION: Code = Code("E0301");
pub const E_ASM_OPERAND: Code = Code("E0302");

pub const E_RECURSION: Code = Code("E0401");
