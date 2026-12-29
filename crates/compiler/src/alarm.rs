//! The checks compiled code makes as it runs, and the alarm code each one records when it fails
//! (semantics §10). This is the one table of them: lowering, the verifiers and the docs all
//! take the codes from here.

/// A check that compiled code makes. When one fails, the code calls the runtime's `CHKFAIL`
/// with the check's alarm code, which records it in `FAILREG` and then aborts, restarts or goes
/// on, as the running job's `on_error` says.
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
    /// `check(cond, alarm: code)` found `cond` false.
    User(AlarmCode),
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
    /// The compiler's own checks: all but `User`.
    pub const BUILTIN: [Check; 5] = [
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
            Check::User(code) => code.get(),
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
            Check::User(_) => "check",
        }
    }
}

/// The alarm code verification mode (`Options::verify_analyses`) raises where range analysis
/// was wrong: a check it removed would have failed, or a branch it decided went the other way.
/// A program never sees it unless the compiler has a bug, so it is the last of the checks' block.
pub const ANALYSIS_WRONG: u16 = 0o3077;

/// An alarm code a program raises with `alarm(code)` or `check(cond, alarm: code)`: one the
/// compiler's checks and the runtime don't use, so a program's alarm can't be taken for theirs.
#[derive(Debug, Clone, Copy, PartialEq, Eq, Hash)]
pub struct AlarmCode(u16);

/// Why a number can't be a program's alarm code.
#[derive(Debug, Clone, Copy, PartialEq, Eq)]
pub enum BadAlarmCode {
    /// Zero: an empty `FAILREG` word, which means no alarm.
    Zero,
    /// Beyond 14 bits: `FAILREG`'s bit 15 marks more alarms than three.
    TooLarge,
    /// In the block the compiler's own checks use.
    Check,
    /// In the blocks the runtime raises: Luminary's Executive, Waitlist and restart alarms,
    /// such as 1107 and 1202.
    Runtime,
}

impl AlarmCode {
    /// The compiler's checks: the 030 block, 03000 to 03077.
    pub const CHECKS: std::ops::RangeInclusive<u16> = 0o3000..=0o3077;
    /// The runtime's: the 011 and 012 blocks, 01100 to 01277.
    pub const RUNTIME: std::ops::RangeInclusive<u16> = 0o1100..=0o1277;

    /// # Errors
    /// If a program can't raise `code` (see [`BadAlarmCode`]).
    pub fn new(code: u128) -> Result<AlarmCode, BadAlarmCode> {
        let code = u16::try_from(code)
            .ok()
            .filter(|&c| c < 0o40000)
            .ok_or(BadAlarmCode::TooLarge)?;
        if code == 0 {
            Err(BadAlarmCode::Zero)
        } else if Self::CHECKS.contains(&code) {
            Err(BadAlarmCode::Check)
        } else if Self::RUNTIME.contains(&code) {
            Err(BadAlarmCode::Runtime)
        } else {
            Ok(AlarmCode(code))
        }
    }

    #[must_use]
    pub const fn get(self) -> u16 {
        self.0
    }
}

impl std::fmt::Display for AlarmCode {
    /// In octal, as the DSKY shows it: `01234`.
    fn fmt(&self, f: &mut std::fmt::Formatter<'_>) -> std::fmt::Result {
        write!(f, "{:05o}", self.0)
    }
}

#[cfg(test)]
mod tests {
    use super::*;

    #[test]
    fn codes_are_distinct_and_fit_in_a_word() {
        let mut codes: Vec<u16> = Check::BUILTIN.iter().map(|c| c.code()).collect();
        codes.push(ANALYSIS_WRONG);
        codes.sort_unstable();
        codes.dedup();
        assert_eq!(codes.len(), Check::BUILTIN.len() + 1);
        // FAILREG keeps a code in 14 bits: bit 15 marks "more alarms than three".
        assert!(codes.iter().all(|&c| c < 0o40000));
    }

    #[test]
    fn the_checks_codes_are_reserved_for_them() {
        assert_eq!(AlarmCode::new(ANALYSIS_WRONG.into()), Err(BadAlarmCode::Check));
        for check in Check::BUILTIN {
            assert!(AlarmCode::CHECKS.contains(&check.code()), "{check:?}");
            assert_eq!(AlarmCode::new(check.code().into()), Err(BadAlarmCode::Check));
        }
    }

    #[test]
    fn a_program_can_raise_codes_nobody_else_does() {
        assert_eq!(AlarmCode::new(0o1202), Err(BadAlarmCode::Runtime));
        assert_eq!(AlarmCode::new(0o1107), Err(BadAlarmCode::Runtime));
        assert_eq!(AlarmCode::new(0), Err(BadAlarmCode::Zero));
        assert_eq!(AlarmCode::new(0o40000), Err(BadAlarmCode::TooLarge));
        assert_eq!(AlarmCode::new(1 << 20), Err(BadAlarmCode::TooLarge));
        assert_eq!(AlarmCode::new(0o1520).map(AlarmCode::get), Ok(0o1520));
        assert_eq!(AlarmCode::new(0o37777).map(|c| c.to_string()), Ok("37777".to_string()));
    }
}
