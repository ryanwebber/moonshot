//! The instructions the compiler emits, with what their operand must be and what they cost.
//!
//! Costs are in memory cycle times (MCT, 11.72 µs each), from the AGC instruction set as
//! described in Virtual AGC's assembly-language manual. An extended instruction also pays for
//! the `EXTEND` in front of it, which `Op::cost` includes.

use std::fmt;

#[derive(Debug, Clone, Copy, PartialEq, Eq, Hash, PartialOrd, Ord)]
pub enum Op {
    /// Add to storage: A + K → A and K.
    Ads,
    /// Clear and add, erasable: K → A.
    Cae,
    /// Clear and add, fixed: K → A.
    Caf,
    /// Exchange Q and K. Extended.
    Qxch,
    /// Transfer control, saving the return address in Q.
    Tc,
    /// Exchange A and K.
    Xch,
    /// Do nothing.
    Noop,
    /// Return to the address in Q (`TC Q`).
    Return,
}

/// What an instruction's operand has to be.
#[derive(Debug, Clone, Copy, PartialEq, Eq)]
pub enum OperandKind {
    None,
    /// An erasable location; the instruction may write it.
    Erasable,
    /// A fixed location; read only.
    Fixed,
    /// A location to jump to.
    Code,
}

impl Op {
    pub const ALL: [Op; 8] = [Op::Ads, Op::Cae, Op::Caf, Op::Qxch, Op::Tc, Op::Xch, Op::Noop, Op::Return];

    #[must_use]
    pub fn mnemonic(self) -> &'static str {
        match self {
            Op::Ads => "ADS",
            Op::Cae => "CAE",
            Op::Caf => "CAF",
            Op::Qxch => "QXCH",
            Op::Tc => "TC",
            Op::Xch => "XCH",
            Op::Noop => "NOOP",
            Op::Return => "RETURN",
        }
    }

    #[must_use]
    pub fn from_mnemonic(text: &str) -> Option<Op> {
        Op::ALL.into_iter().find(|op| op.mnemonic() == text)
    }

    #[must_use]
    pub fn operand(self) -> OperandKind {
        match self {
            Op::Ads | Op::Cae | Op::Qxch | Op::Xch => OperandKind::Erasable,
            Op::Caf => OperandKind::Fixed,
            Op::Tc => OperandKind::Code,
            Op::Noop | Op::Return => OperandKind::None,
        }
    }

    /// Needs an `EXTEND` in front of it.
    #[must_use]
    pub fn is_extended(self) -> bool {
        matches!(self, Op::Qxch)
    }

    /// Cost in MCT, including the `EXTEND` of an extended instruction. `NOOP` is the
    /// fixed-memory form (`TCF` to the next word), since code is always in fixed memory.
    #[must_use]
    pub fn cost(self) -> u32 {
        let base = match self {
            Op::Tc | Op::Return | Op::Noop => 1,
            Op::Ads | Op::Cae | Op::Caf | Op::Qxch | Op::Xch => 2,
        };
        base + u32::from(self.is_extended())
    }
}

impl fmt::Display for Op {
    fn fmt(&self, f: &mut fmt::Formatter<'_>) -> fmt::Result {
        f.write_str(self.mnemonic())
    }
}

#[cfg(test)]
mod tests {
    use super::*;

    #[test]
    fn mnemonics_round_trip() {
        for op in Op::ALL {
            assert_eq!(Op::from_mnemonic(op.mnemonic()), Some(op));
        }
        assert_eq!(Op::from_mnemonic("ERASE"), None);
    }

    #[test]
    fn extended_instructions_pay_for_extend() {
        assert_eq!(Op::Xch.cost(), 2);
        assert_eq!(Op::Qxch.cost(), 3);
        assert_eq!(Op::Tc.cost(), 1);
    }
}
