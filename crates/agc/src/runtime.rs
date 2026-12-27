//! The names of the symbols the runtime (`runtime/embed.agc.in`) and the compiler's start code
//! define, shared by the compiler, the harness and the CLI.

/// The power-up and restart entry point at 04000.
pub const GOJAM: &str = "GOJAM";
/// Where a finished program jumps: the runtime's idle loop.
pub const EXIT: &str = "EXIT";
/// Where the start code begins: it calls `main`.
pub const SYSMAIN: &str = "SYSMAIN";
/// The start code's exit, reached when `main` returns.
pub const SYSEXIT: &str = "SYSEXIT";
/// An erasable word set aside for tests: programs store the value they check there.
pub const ASSRTVAL: &str = "ASSRTVAL";
