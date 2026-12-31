//! Luminary's interpreter (runtime/luminary/INTERPRETER.agc), op by op and bit for bit.
//!
//! The interpreter keeps its value in MPAC: a `dp` in MPAC and MPAC+1, with a third word in
//! MPAC+2 that some ops leave and `SQRT` reads. Each function here ports one op's code, built on
//! [`machine`]'s instructions, so it leaves the words yaAGC leaves, whatever their signs. The
//! harness runs each one on yaAGC against this (crates/harness/tests/arith_machine.rs), and the
//! differential tests use it as the oracle for what the compiler lowers onto the interpreter.

use crate::{
    Word,
    arith::machine::{self, DoubleWord, Pair, Register},
};

/// What each op costs past an empty region's `TC INTPRET` and `EXIT` (runtime/interface.moon's
/// `INTPRET`), in MCT, at its worst: from the word that dispatches it to the next op's dispatch,
/// with its operand in unswitched or switched erasable or in fixed; switched erasable is the
/// dearest. crates/harness/tests/costs.rs measures each on yaAGC.
pub mod cost {
    pub const DLOAD: u64 = 82;
    pub const DMP: u64 = 105;
    pub const STORE: u64 = 69;
}

/// MPAC's first three words. A `dp` in MPAC is the first two; the third is what lies below it.
#[derive(Debug, Clone, Copy, PartialEq, Eq, Hash)]
pub struct Triple(pub [Word; 3]);

impl Triple {
    /// The `dp` that a `STORE` in `dp` mode writes: MPAC and MPAC+1, as they are.
    #[must_use]
    pub fn double(self) -> DoubleWord {
        DoubleWord {
            hi: self.0[0],
            lo: self.0[1],
        }
    }
}

/// `XCH K` on erasable: A ↔ K. K gets A overflow-corrected, A gets K.
fn xch(a: Register, k: &mut Word) -> Register {
    let old = *k;
    *k = a.corrected();
    Register::load(old)
}

/// `DAS K` on two words of `mpac`, from `at`: A is the upper word's overflow afterwards.
fn das(addend: Pair, mpac: &mut [Word; 3], at: usize) -> Register {
    let das = machine::das(
        addend,
        DoubleWord {
            hi: mpac[at],
            lo: mpac[at + 1],
        },
    );
    mpac[at] = das.stored.hi;
    mpac[at + 1] = das.stored.lo;
    das.a
}

/// `DMPSUB` (INTERP:912-937): MPAC, MPAC+1 times the `dp` `k`, a triple in MPAC. It is the
/// interpreter's `DMP`, and the routine a basic `TC DMP` calls.
///
/// It forms the three larger partial products and only the upper word of the minor × minor
/// one, so the triple can be below the exact product, and its words need not agree in sign.
#[must_use]
pub fn dmp(m: DoubleWord, k: DoubleWord) -> Triple {
    let mut mpac = [m.hi, m.lo, Word::PLUS_ZERO];
    // INDEX ADDRWD, CA 1; TS MPAC+2.
    let a = Register::load(k.lo);
    mpac[2] = machine::ts(a).stored;
    // CAF ZERO; XCH MPAC+1; TS MPTEMP.
    let a = xch(Register::ZERO, &mut mpac[1]);
    let mut mptemp = machine::ts(a).stored;
    // MP MPAC+2: the minors.
    let p = machine::mp(a, mpac[2]);
    // XCH MPAC+2: keep the product's upper word, bring back k's minor.
    let a = xch(p.a, &mut mpac[2]);
    // MP MPAC: MPAC's major × k's minor, into MPAC+1, +2.
    let p = machine::mp(a, mpac[0]);
    das(p, &mut mpac, 1);
    // INDEX ADDRWD, CA 0; XCH MPTEMP: k's major to MPTEMP, MPAC's minor to A.
    let a = xch(Register::load(k.hi), &mut mptemp);
    // MP MPTEMP: k's major × MPAC's minor, into MPAC+1, +2, with the net overflow in A.
    let p = machine::mp(a, mptemp);
    let a = das(p, &mut mpac, 1);
    // XCH MPAC: MPAC becomes the overflow, A MPAC's major.
    let a = xch(a, &mut mpac[0]);
    // MP MPTEMP: the majors, into MPAC, +1.
    let p = machine::mp(a, mptemp);
    das(p, &mut mpac, 0);
    Triple(mpac)
}

#[cfg(test)]
mod tests {
    use super::*;
    use crate::arith::{Fixed, Scale};

    fn dp(units: i32) -> DoubleWord {
        match Fixed::from_units(crate::arith::Ty::dp(Scale::new(0)), units).unwrap().words() {
            crate::arith::Words::Double(words) => words,
            crate::arith::Words::Single(_) => unreachable!(),
        }
    }

    fn value(words: DoubleWord) -> i64 {
        i64::from(words.hi.as_i16()) * (1 << 14) + i64::from(words.lo.as_i16())
    }

    #[test]
    fn dmp_of_halves_is_a_quarter() {
        let half = dp(1 << 27);
        assert_eq!(value(dmp(half, half).double()), 1 << 26);
    }

    /// With words that agree in sign, as every `dp` in memory has, the partial products all
    /// carry the product's sign, and the one word DMPSUB drops is the exact product's bits below
    /// MPAC+2. So the `dp` is the exact product truncated toward zero, its words agreeing.
    #[test]
    fn dmp_of_agreeing_words_is_the_exact_product_truncated() {
        let mut seed = 0x2545_f491_u64;
        let mut next = || {
            seed ^= seed << 13;
            seed ^= seed >> 7;
            seed ^= seed << 17;
            let max = (1i64 << 28) - 1;
            let edges = [0, 1, -1, max, -max, (1 << 14) - 1, -(1 << 14), 1 << 14];
            match seed % 8 {
                0 => edges[(seed >> 8) as usize % edges.len()],
                _ => (seed >> 3) as i64 % (2 * max + 1) - max,
            }
        };
        for _ in 0..200_000 {
            let (a, b) = (next(), next());
            let got = dmp(dp(a as i32), dp(b as i32)).double();
            assert_eq!(value(got), a * b / (1 << 28), "{a} × {b}");
            let agree = got.hi.as_i16() == 0 || got.lo.as_i16() == 0 || got.hi.is_negative() == got.lo.is_negative();
            assert!(agree, "{a} × {b}: {got:?}");
            // Never −0 beside a positive word, which yaAGC's `DV` misreads (channel kb).
            let minus_zero = |w: Word| w.bits() == 0o77777;
            let plus = |w: Word| !w.is_negative() && w.as_i16() != 0;
            assert!(!(minus_zero(got.lo) && plus(got.hi)), "{a} × {b}: {got:?}");
            assert!(!(minus_zero(got.hi) && plus(got.lo)), "{a} × {b}: {got:?}");
        }
    }
}
