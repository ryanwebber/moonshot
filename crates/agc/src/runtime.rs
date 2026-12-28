//! The symbols of a compiled program that the compiler, the harness, the CLI or a program's `@asm`
//! refer to: the runtime's (`runtime/`, docs/runtime.md), which are the labels in
//! `runtime/interface.moon` and a few more, and the few that the compiler's program template and
//! start code define.

use std::fmt;

/// A symbol a compiled program has. `@asm` may name these and nothing else.
#[derive(Debug, Clone, Copy, PartialEq, Eq, Hash)]
pub enum Symbol {
    /// The power-up and restart entry point at 04000.
    Gojam,
    /// Where a finished program goes: an idle loop the harness stops at. The program defines it.
    Exit,
    /// The start code's entry, the job the fresh start begins: it calls `main`.
    Sysmain,
    /// The start code's `done`: the save of the exit phase that ends the job, then `SYSEXIT`.
    Sysdone,
    /// The start code's exit, reached when `main` is done.
    Sysexit,
    /// An erasable word set aside for tests: programs store the value they check there. The
    /// program defines it.
    Assrtval,
    /// Makes the two words of a double-length value in A and L agree in sign, keeping the value
    /// (Luminary's `ALSIGNAG`). The program defines it.
    Agree,
    /// Replaces the double-length value in A and L with the largest one of its sign, in both A
    /// and L: the saturated result of a check. The sign is A's, or L's when A is ±0, and + for
    /// zero. The program defines it.
    Limit,
    /// Three erasable words of alarm and failed-check codes: the first, the second, the latest.
    Failreg,
    /// `$clock::now`.
    Clocknow,
    /// `alarm`.
    Alarm,
    /// `$dps::engine_on` and `$dps::engine_off`.
    Engineon,
    Enginoff,
    /// The `$runtime::` calling sequences of lowering.
    Save,
    Phschngx,
    /// Where a save routine ends, `TCF SWRETURN`.
    Swreturn,
    Novac,
    Waitlist,
    Delayjob,
    /// The Executive's `CHANG1`: the job gives way to one of higher priority, after
    /// `CCS NEWJOB`.
    Chang1,
    /// The erasable word the Executive sets when a job of higher priority is waiting.
    Newjob,
    /// Sleeps the job until the deadline in A and L, a `time`, against the mission clock (a
    /// state's entry that a `goto … at` saved a time for). The program defines it.
    Sleepunt,
    Endofjob,
    Taskover,
    T5start,
    T5stop,
    Poodoo,
    /// `goto restart`: records the code after the call, then restarts the computer.
    Bailout,
    Chkfail,
    /// The two halves of `goto abort` (runtime/abort.agc): the staging, from the state, of what
    /// `FAILREG` will hold with the code after the call; and, in the save routine, the copy of it
    /// into `FAILREG`, with PROG lit.
    Abtstage,
    Abtcomit,
    /// The program's safe state, which an abort runs (semantics 10.2). The program defines it.
    Progsafe,
    Testend,
}

/// Whether a symbol names code (for `TC`) or an erasable word (for `XCH`, `CA`, …).
#[derive(Debug, Clone, Copy, PartialEq, Eq)]
pub enum SymbolKind {
    Code,
    Erasable,
}

impl Symbol {
    pub const ALL: [Symbol; 33] = [
        Symbol::Gojam,
        Symbol::Exit,
        Symbol::Sysmain,
        Symbol::Sysdone,
        Symbol::Sysexit,
        Symbol::Assrtval,
        Symbol::Agree,
        Symbol::Limit,
        Symbol::Failreg,
        Symbol::Clocknow,
        Symbol::Alarm,
        Symbol::Engineon,
        Symbol::Enginoff,
        Symbol::Save,
        Symbol::Phschngx,
        Symbol::Swreturn,
        Symbol::Novac,
        Symbol::Waitlist,
        Symbol::Delayjob,
        Symbol::Chang1,
        Symbol::Newjob,
        Symbol::Sleepunt,
        Symbol::Endofjob,
        Symbol::Taskover,
        Symbol::T5start,
        Symbol::T5stop,
        Symbol::Poodoo,
        Symbol::Bailout,
        Symbol::Chkfail,
        Symbol::Abtstage,
        Symbol::Abtcomit,
        Symbol::Progsafe,
        Symbol::Testend,
    ];

    /// The name in the assembly.
    #[must_use]
    pub const fn name(self) -> &'static str {
        match self {
            Symbol::Gojam => "GOJAM",
            Symbol::Exit => "EXIT",
            Symbol::Sysmain => "SYSMAIN",
            Symbol::Sysdone => "SYSDONE",
            Symbol::Sysexit => "SYSEXIT",
            Symbol::Assrtval => "ASSRTVAL",
            Symbol::Agree => "AGREE",
            Symbol::Limit => "LIMIT",
            Symbol::Failreg => "FAILREG",
            Symbol::Clocknow => "CLOCKNOW",
            Symbol::Alarm => "ALARM",
            Symbol::Engineon => "ENGINEON",
            Symbol::Enginoff => "ENGINOFF",
            Symbol::Save => "SAVE",
            Symbol::Phschngx => "PHSCHNGX",
            Symbol::Swreturn => "SWRETURN",
            Symbol::Novac => "NOVAC",
            Symbol::Waitlist => "WAITLIST",
            Symbol::Delayjob => "DELAYJOB",
            Symbol::Chang1 => "CHANG1",
            Symbol::Newjob => "NEWJOB",
            Symbol::Sleepunt => "SLEEPUNT",
            Symbol::Endofjob => "ENDOFJOB",
            Symbol::Taskover => "TASKOVER",
            Symbol::T5start => "T5START",
            Symbol::T5stop => "T5STOP",
            Symbol::Poodoo => "POODOO",
            Symbol::Bailout => "BAILOUT",
            Symbol::Chkfail => "CHKFAIL",
            Symbol::Abtstage => "ABTSTAGE",
            Symbol::Abtcomit => "ABTCOMIT",
            Symbol::Progsafe => "PROGSAFE",
            Symbol::Testend => "TESTEND",
        }
    }

    #[must_use]
    pub fn from_name(name: &str) -> Option<Symbol> {
        Symbol::ALL.into_iter().find(|s| s.name() == name)
    }

    #[must_use]
    pub const fn kind(self) -> SymbolKind {
        match self {
            Symbol::Assrtval | Symbol::Failreg | Symbol::Newjob | Symbol::Testend => SymbolKind::Erasable,
            _ => SymbolKind::Code,
        }
    }

    /// Whether the compiled program defines it, rather than the runtime.
    #[must_use]
    pub const fn is_the_programs(self) -> bool {
        matches!(
            self,
            Symbol::Exit
                | Symbol::Sysmain
                | Symbol::Sysdone
                | Symbol::Sysexit
                | Symbol::Assrtval
                | Symbol::Agree
                | Symbol::Limit
                | Symbol::Sleepunt
                | Symbol::Progsafe
                | Symbol::Testend
        )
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
pub const SYSDONE: &str = Symbol::Sysdone.name();
pub const SYSEXIT: &str = Symbol::Sysexit.name();
pub const ASSRTVAL: &str = Symbol::Assrtval.name();
pub const FAILREG: &str = Symbol::Failreg.name();

/// `FAILREG`'s three words: the first code, the second, the most recent. yaAGC's debugger prints a
/// word by a label, not as `FAILREG +1`, so the program's template names the other two.
pub const FAILREG_WORDS: [&str; 3] = [FAILREG, "FAILREG1", "FAILREG2"];

/// `TESTEND`'s two words, which say how a test program ended (see [`TestEnd`]), each by a label
/// for the debugger as `FAILREG`'s are.
pub const TEST_END_WORDS: [&str; 2] = [Symbol::Testend.name(), "TESTFAIL"];

/// How a program ended through one of the test states: `goto $tests::pass` or
/// `goto $tests::fail(code: n)`. Each writes its two words, [`TestEnd::words`], in `TESTEND` and
/// `TESTFAIL`, and ends the program as `done` does. A program that ends any other way leaves
/// both +0.
#[derive(Debug, Clone, Copy, PartialEq, Eq, Hash)]
pub enum TestEnd {
    Pass,
    /// `code` is from 1 to [`TestEnd::MAX_CODE`], so that the test says which `fail` it took.
    Fail {
        code: u16,
    },
}

impl TestEnd {
    /// The largest code a `fail` can give: a positive single word.
    pub const MAX_CODE: u16 = 0o37777;
    const PASS: u16 = 1;
    const FAIL: u16 = 2;

    /// What `TESTEND` and `TESTFAIL` hold after it.
    #[must_use]
    pub const fn words(self) -> [u16; 2] {
        match self {
            TestEnd::Pass => [Self::PASS, 0],
            TestEnd::Fail { code } => [Self::FAIL, code],
        }
    }

    /// How a program ended, from `TESTEND` and `TESTFAIL`: `None` if neither test state wrote
    /// them, and an error if they hold anything a test state doesn't write.
    pub fn from_words(words: [u16; 2]) -> Result<Option<Self>, String> {
        match words {
            [0, 0] => Ok(None),
            [Self::PASS, 0] => Ok(Some(TestEnd::Pass)),
            [Self::FAIL, code @ 1..=Self::MAX_CODE] => Ok(Some(TestEnd::Fail { code })),
            [end, code] => Err(format!("TESTEND holds {end:05o} {code:05o}, which no test state writes")),
        }
    }
}

impl fmt::Display for TestEnd {
    fn fmt(&self, f: &mut fmt::Formatter<'_>) -> fmt::Result {
        match self {
            TestEnd::Pass => f.write_str("$tests::pass"),
            TestEnd::Fail { code } => write!(f, "$tests::fail(code: {code})"),
        }
    }
}

/// What `CHKFAIL` does once it has recorded a failed check's code: the program's `CHKPOL`
/// (docs/runtime.md section 3, semantics 10.2).
#[derive(Debug, Clone, Copy, PartialEq, Eq, Default)]
pub enum OnError {
    /// End the program at `EXIT`: `CHKPOL` 0.
    #[default]
    Abort,
    /// Go on past the check, with its substitute value: `CHKPOL` 1.
    Continue,
}

impl OnError {
    pub const ALL: [OnError; 2] = [OnError::Abort, OnError::Continue];

    /// Its name, as the CLI and a test's `// on-error:` header write it.
    #[must_use]
    pub const fn name(self) -> &'static str {
        match self {
            OnError::Abort => "abort",
            OnError::Continue => "continue",
        }
    }

    #[must_use]
    pub fn from_name(name: &str) -> Option<OnError> {
        OnError::ALL.into_iter().find(|p| p.name() == name)
    }

    /// The value of `CHKPOL`.
    #[must_use]
    pub const fn chkpol(self) -> u8 {
        match self {
            OnError::Abort => 0,
            OnError::Continue => 1,
        }
    }
}

impl fmt::Display for OnError {
    fn fmt(&self, f: &mut fmt::Formatter<'_>) -> fmt::Result {
        f.write_str(self.name())
    }
}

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

    #[test]
    fn test_ends_round_trip() {
        for end in [
            TestEnd::Pass,
            TestEnd::Fail { code: 1 },
            TestEnd::Fail { code: TestEnd::MAX_CODE },
        ] {
            assert_eq!(TestEnd::from_words(end.words()), Ok(Some(end)));
        }
        assert_eq!(TestEnd::from_words([0, 0]), Ok(None));
        assert!(TestEnd::from_words([2, 0]).is_err());
        assert!(TestEnd::from_words([1, 5]).is_err());
    }

    #[test]
    fn policies_round_trip() {
        for p in OnError::ALL {
            assert_eq!(OnError::from_name(p.name()), Some(p));
        }
        assert_eq!(OnError::from_name("restart"), None);
        assert_eq!(OnError::default().chkpol(), 0);
    }
}
