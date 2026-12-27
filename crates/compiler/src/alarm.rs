//! The checks compiled code makes as it runs, and the alarm code each one records when it fails
//! (semantics §10). This is the one table of them: lowering, the verifiers and the docs all
//! take the codes from here.

/// A check that compiled code makes. When one fails, the code calls the runtime's `CHKFAIL`
/// with the check's alarm code, which records it in `FAILREG` and then aborts or goes on, as
/// the program's error policy says.
#[derive(Debug, Clone, Copy, PartialEq, Eq, Hash)]
pub enum Check {
    /// An arithmetic result doesn't fit its type.
    Overflow,
    /// A quotient doesn't fit its type: the division guard.
    Quotient,
    DivideByZero,
    /// An `as` to a narrower type loses the value.
    Narrowing,
    /// A `while` loop's condition still holds after its bound, and it has no `else`.
    LoopBound,
}

impl From<agc::arith::Fault> for Check {
    /// The check that finds an arithmetic fault the model (`agc::arith`) reports.
    fn from(fault: agc::arith::Fault) -> Check {
        match fault {
            agc::arith::Fault::Overflow => Check::Overflow,
            agc::arith::Fault::Quotient => Check::Quotient,
            agc::arith::Fault::DivideByZero => Check::DivideByZero,
            agc::arith::Fault::Narrowing => Check::Narrowing,
        }
    }
}

impl Check {
    pub const ALL: [Check; 5] = [
        Check::Overflow,
        Check::Quotient,
        Check::DivideByZero,
        Check::Narrowing,
        Check::LoopBound,
    ];

    /// The alarm code, in octal like the DSKY shows it. Provisional until the phase-2 runtime
    /// settles the alarm numbering.
    #[must_use]
    pub const fn code(self) -> u16 {
        match self {
            Check::Overflow => 0o3001,
            Check::Quotient => 0o3002,
            Check::DivideByZero => 0o3003,
            Check::Narrowing => 0o3004,
            Check::LoopBound => 0o3005,
        }
    }

    /// Its name in dumps.
    #[must_use]
    pub const fn name(self) -> &'static str {
        match self {
            Check::Overflow => "overflow",
            Check::Quotient => "quotient",
            Check::DivideByZero => "divide-by-zero",
            Check::Narrowing => "narrowing",
            Check::LoopBound => "loop-bound",
        }
    }
}

#[cfg(test)]
mod tests {
    use super::*;

    #[test]
    fn codes_are_distinct_and_fit_in_a_word() {
        let mut codes: Vec<u16> = Check::ALL.iter().map(|c| c.code()).collect();
        codes.sort_unstable();
        codes.dedup();
        assert_eq!(codes.len(), Check::ALL.len());
        // FAILREG keeps a code in 14 bits: bit 15 marks "more alarms than three".
        assert!(codes.iter().all(|&c| c < 0o40000));
    }
}
