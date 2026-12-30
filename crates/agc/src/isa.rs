//! The instructions the compiler emits, with what their operand must be and what they cost.
//!
//! Costs are in memory cycle times (MCT, 11.72 µs each), as yaAGC counts them
//! (`InstructionTiming` and `ExtracodeTiming` in `agc_engine.c`, one more than each entry). An
//! extended instruction also pays for the `EXTEND` in front of it, which `Op::cost` includes. On
//! the hardware a `BZF` or `BZMF` that doesn't branch takes one more MCT; yaAGC doesn't model
//! that, and the costs here are yaAGC's, since they're what the tests measure.

use std::fmt;

#[derive(Debug, Clone, Copy, PartialEq, Eq, Hash, PartialOrd, Ord)]
pub enum Op {
    /// Add: A + K → A. A may overflow.
    Ad,
    /// Add to storage: A + K → A and K.
    Ads,
    /// Branch to K if A is ±0. Extended.
    Bzf,
    /// Branch to K if A is ±0 or negative. Extended.
    Bzmf,
    /// Clear and add: K → A.
    Ca,
    /// Clear and add, erasable: K → A. `CA` with an operand in erasable memory.
    Cae,
    /// Clear and add, fixed: K → A. `CA` with an operand in fixed memory.
    Caf,
    /// Count, compare and skip: by the sign of K, skip none to three of the next words.
    Ccs,
    /// Clear and subtract: −K → A.
    Cs,
    /// Double add to storage: (A, L) + (K, K+1) → (K, K+1); A then holds the overflow.
    Das,
    /// Double clear and add: (K, K+1) → (A, L). Extended.
    Dca,
    /// Double clear and subtract: −(K, K+1) → (A, L). Extended.
    Dcs,
    /// Divide: (A, L) / K → quotient in A, remainder in L. Extended.
    Dv,
    /// Double exchange: (A, L) ↔ (K, K+1).
    Dxch,
    /// Index: adds K to the next instruction's address, so that it reads or jumps to the
    /// K-th word past the one it names. Only the compiler's exit dispatch uses it, not `@asm`.
    Index,
    /// Exchange L and K.
    Lxch,
    /// Logical and: A & K → A.
    Mask,
    /// Multiply: A × K → (A, L). Extended.
    Mp,
    /// Exchange Q and K. Extended.
    Qxch,
    /// Subtract: A − K → A. Extended.
    Su,
    /// Transfer control, saving the return address in Q.
    Tc,
    /// Transfer control to fixed memory, without saving the return address.
    Tcf,
    /// Transfer to storage: A → K. If A has overflowed, K gets the corrected value, A becomes ±1
    /// and the next instruction is skipped.
    Ts,
    /// Exchange A and K.
    Xch,
    /// Do nothing.
    Noop,
    /// Inhibit interrupts.
    Inhint,
    /// Allow interrupts again.
    Relint,
    /// Return to the address in Q (`TC Q`). It costs 2 MCT: the `TC` to Q runs Q, the return
    /// address, as a `TC` to it.
    Return,
}

/// What an instruction's operand has to be.
#[derive(Debug, Clone, Copy, PartialEq, Eq)]
pub enum OperandKind {
    None,
    /// An erasable location, which the instruction may write. It takes a 10-bit address, so it
    /// can't name fixed memory.
    Erasable,
    /// Anywhere in memory, erasable or fixed; read only.
    Memory,
    /// A fixed location; read only.
    Fixed,
    /// A location in fixed memory to jump to.
    Code,
}

impl Op {
    pub const ALL: [Op; 28] = [
        Op::Ad,
        Op::Ads,
        Op::Bzf,
        Op::Bzmf,
        Op::Ca,
        Op::Cae,
        Op::Caf,
        Op::Ccs,
        Op::Cs,
        Op::Das,
        Op::Dca,
        Op::Dcs,
        Op::Dv,
        Op::Dxch,
        Op::Index,
        Op::Lxch,
        Op::Mask,
        Op::Mp,
        Op::Qxch,
        Op::Su,
        Op::Tc,
        Op::Tcf,
        Op::Ts,
        Op::Xch,
        Op::Noop,
        Op::Inhint,
        Op::Relint,
        Op::Return,
    ];

    #[must_use]
    pub fn mnemonic(self) -> &'static str {
        match self {
            Op::Ad => "AD",
            Op::Ads => "ADS",
            Op::Bzf => "BZF",
            Op::Bzmf => "BZMF",
            Op::Ca => "CA",
            Op::Cae => "CAE",
            Op::Caf => "CAF",
            Op::Ccs => "CCS",
            Op::Cs => "CS",
            Op::Das => "DAS",
            Op::Dca => "DCA",
            Op::Dcs => "DCS",
            Op::Dv => "DV",
            Op::Dxch => "DXCH",
            Op::Index => "INDEX",
            Op::Lxch => "LXCH",
            Op::Mask => "MASK",
            Op::Mp => "MP",
            Op::Qxch => "QXCH",
            Op::Su => "SU",
            Op::Tc => "TC",
            Op::Tcf => "TCF",
            Op::Ts => "TS",
            Op::Xch => "XCH",
            Op::Noop => "NOOP",
            Op::Inhint => "INHINT",
            Op::Relint => "RELINT",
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
            Op::Ads
            | Op::Cae
            | Op::Ccs
            | Op::Das
            | Op::Dv
            | Op::Dxch
            | Op::Index
            | Op::Lxch
            | Op::Qxch
            | Op::Su
            | Op::Ts
            | Op::Xch => OperandKind::Erasable,
            Op::Ad | Op::Ca | Op::Cs | Op::Dca | Op::Dcs | Op::Mask | Op::Mp => OperandKind::Memory,
            Op::Caf => OperandKind::Fixed,
            Op::Bzf | Op::Bzmf | Op::Tc | Op::Tcf => OperandKind::Code,
            Op::Noop | Op::Inhint | Op::Relint | Op::Return => OperandKind::None,
        }
    }

    /// Whether `@asm` may write it. `INDEX` changes the instruction after it, which the analyses
    /// of `@asm` code don't follow.
    #[must_use]
    pub fn in_asm(self) -> bool {
        self != Op::Index
    }

    /// Needs an `EXTEND` in front of it.
    #[must_use]
    pub fn is_extended(self) -> bool {
        matches!(
            self,
            Op::Bzf | Op::Bzmf | Op::Dca | Op::Dcs | Op::Dv | Op::Mp | Op::Qxch | Op::Su
        )
    }

    /// Whether the operand is the first of two words, K and K + 1.
    #[must_use]
    pub fn is_double(self) -> bool {
        matches!(self, Op::Das | Op::Dca | Op::Dcs | Op::Dxch)
    }

    /// Whether the instruction writes the memory its operand names. `@asm` uses it: only a
    /// `var` may be written.
    #[must_use]
    pub fn writes_operand(self) -> bool {
        matches!(self, Op::Ads | Op::Das | Op::Dxch | Op::Lxch | Op::Qxch | Op::Ts | Op::Xch)
    }

    /// Whether the instruction may go somewhere other than the next one: a jump, a branch, or
    /// a skip.
    #[must_use]
    pub fn transfers_control(self) -> bool {
        matches!(self, Op::Bzf | Op::Bzmf | Op::Ccs | Op::Tc | Op::Tcf | Op::Ts | Op::Return)
    }

    /// Cost in MCT, including the `EXTEND` of an extended instruction. `NOOP` is the
    /// fixed-memory form (`TCF` to the next word), since code is always in fixed memory.
    #[must_use]
    pub fn cost(self) -> u32 {
        let base = match self {
            Op::Bzf | Op::Bzmf | Op::Noop | Op::Inhint | Op::Relint | Op::Tc | Op::Tcf => 1,
            Op::Return => 2,
            Op::Ad
            | Op::Ads
            | Op::Ca
            | Op::Cae
            | Op::Caf
            | Op::Ccs
            | Op::Cs
            | Op::Index
            | Op::Lxch
            | Op::Mask
            | Op::Qxch
            | Op::Su
            | Op::Ts
            | Op::Xch => 2,
            Op::Das | Op::Dca | Op::Dcs | Op::Dxch | Op::Mp => 3,
            Op::Dv => 6,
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
        assert_eq!(Op::Bzf.cost(), 2);
        assert_eq!(Op::Su.cost(), 3);
        assert_eq!(Op::Dv.cost(), 7);
        assert_eq!(Op::Das.cost(), 3);
    }
}
