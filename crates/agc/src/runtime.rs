//! The symbols the runtime (`compiler/src/runtime/embed.agc.in`) and the compiler's start code
//! define that the compiler, the harness, the CLI or a program's `@asm` refer to.

use std::fmt;

/// A symbol the runtime defines. `@asm` may name these and nothing else.
#[derive(Debug, Clone, Copy, PartialEq, Eq, Hash)]
pub enum Symbol {
    /// The power-up and restart entry point at 04000.
    Gojam,
    /// Where a finished program jumps: the runtime's idle loop.
    Exit,
    /// Where the start code begins: it calls `main`.
    Sysmain,
    /// The start code's exit, reached when `main` is done.
    Sysexit,
    /// An erasable word set aside for tests: programs store the value they check there.
    Assrtval,
    /// The last key the DSKY sent, stored by the keyboard interrupt.
    Key,
    /// A count of TIME3 interrupts, every 40 ms.
    Clock,
}

/// Whether a symbol names code (for `TC`) or an erasable word (for `XCH`, `CA`, …).
#[derive(Debug, Clone, Copy, PartialEq, Eq)]
pub enum SymbolKind {
    Code,
    Erasable,
}

impl Symbol {
    pub const ALL: [Symbol; 7] = [
        Symbol::Gojam,
        Symbol::Exit,
        Symbol::Sysmain,
        Symbol::Sysexit,
        Symbol::Assrtval,
        Symbol::Key,
        Symbol::Clock,
    ];

    /// The name in the assembly.
    #[must_use]
    pub const fn name(self) -> &'static str {
        match self {
            Symbol::Gojam => "GOJAM",
            Symbol::Exit => "EXIT",
            Symbol::Sysmain => "SYSMAIN",
            Symbol::Sysexit => "SYSEXIT",
            Symbol::Assrtval => "ASSRTVAL",
            Symbol::Key => "KEY",
            Symbol::Clock => "CLOCK",
        }
    }

    #[must_use]
    pub fn from_name(name: &str) -> Option<Symbol> {
        Symbol::ALL.into_iter().find(|s| s.name() == name)
    }

    #[must_use]
    pub const fn kind(self) -> SymbolKind {
        match self {
            Symbol::Gojam | Symbol::Exit | Symbol::Sysmain | Symbol::Sysexit => SymbolKind::Code,
            Symbol::Assrtval | Symbol::Key | Symbol::Clock => SymbolKind::Erasable,
        }
    }
}

impl fmt::Display for Symbol {
    fn fmt(&self, f: &mut fmt::Formatter<'_>) -> fmt::Result {
        f.write_str(self.name())
    }
}

pub const GOJAM: &str = Symbol::Gojam.name();
pub const EXIT: &str = Symbol::Exit.name();
pub const SYSMAIN: &str = Symbol::Sysmain.name();
pub const SYSEXIT: &str = Symbol::Sysexit.name();
pub const ASSRTVAL: &str = Symbol::Assrtval.name();

#[cfg(test)]
mod tests {
    use super::*;

    #[test]
    fn names_round_trip() {
        for s in Symbol::ALL {
            assert_eq!(Symbol::from_name(s.name()), Some(s));
        }
        assert_eq!(Symbol::from_name("NOPE"), None);
    }
}
