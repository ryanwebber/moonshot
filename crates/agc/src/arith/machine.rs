//! The arithmetic instructions, bit for bit.
//!
//! Each function computes what one instruction leaves in the registers and memory, exactly as
//! yaAGC does at the pinned commit (`yaAGC/agc_engine.c`, 0cfe36b): the same overflow bits, the
//! same zeros and the same "total nonsense" from a `DV` whose quotient doesn't fit. Only memory
//! operands are modelled: an instruction whose operand is A, L, Q or Z itself (`DOUBLE`, `SQUARE`,
//! `DV L` and the like) behaves differently and isn't covered.
//!
//! [`fixed`](super::fixed) builds the language's operations on top of these. The harness checks
//! every function here against yaAGC on random operands.

use crate::Word;

/// A 16-bit central register: A or L. It holds a word with its sign bit doubled, so a sum can
/// carry into bit 16 and leave an overflow for `TS` to see.
#[derive(Debug, Clone, Copy, PartialEq, Eq, Hash)]
pub struct Register(u16);

/// What a register's two top bits say.
#[derive(Debug, Clone, Copy, PartialEq, Eq, Hash)]
pub enum Overflow {
    None,
    Positive,
    Negative,
}

impl Register {
    pub const ZERO: Register = Register(0);

    pub fn from_bits(bits: u16) -> Self {
        Self(bits)
    }

    /// A word loaded into a register: its sign is copied into bit 16 (yaAGC's `SignExtend`).
    pub fn load(word: Word) -> Self {
        let bits = word.bits();
        Self(bits | ((bits << 1) & 0o100000))
    }

    pub fn bits(self) -> u16 {
        self.0
    }

    pub fn overflow(self) -> Overflow {
        match self.0 & 0o140000 {
            0o040000 => Overflow::Positive,
            0o100000 => Overflow::Negative,
            _ => Overflow::None,
        }
    }

    /// The word a store writes: bits 1–14 and the true sign, bit 16 (`OverflowCorrected`). A
    /// positive overflow keeps its low 14 bits, so it is the sum less 2^14.
    pub fn corrected(self) -> Word {
        Word::from_bits((self.0 & 0o37777) | ((self.0 >> 1) & 0o40000))
    }

    fn complement(self) -> Self {
        Self(!self.0)
    }
}

/// The AGC's 16-bit ones'-complement adder, with its end-around carry (`AddSP16`).
fn add16(a: u16, b: u16) -> u16 {
    let sum = u32::from(a) + u32::from(b);
    if sum & 0o200000 != 0 {
        ((sum + 1) & 0o177777) as u16
    } else {
        sum as u16
    }
}

/// A double-precision value in memory: the more significant word first, as at K and K+1. The
/// two words may have different signs; the value is `hi × 2^14 + lo`.
#[derive(Debug, Clone, Copy, PartialEq, Eq, Hash)]
pub struct DoubleWord {
    pub hi: Word,
    pub lo: Word,
}

/// The A and L registers together, as the double-length instructions leave them.
#[derive(Debug, Clone, Copy, PartialEq, Eq, Hash)]
pub struct Pair {
    pub a: Register,
    pub l: Register,
}

/// `AD K`: A + K → A. The sum may overflow into bit 16.
pub fn ad(a: Register, k: Word) -> Register {
    Register(add16(a.0, Register::load(k).0))
}

/// `AD A` (`DOUBLE`), `AD L`: one register added to another, with the overflow kept.
pub fn add(a: Register, b: Register) -> Register {
    Register(add16(a.0, b.0))
}

/// `SU K`: A − K → A.
pub fn su(a: Register, k: Word) -> Register {
    Register(add16(a.0, Register::load(negate(k)).0))
}

/// `CS K`: −K → A.
pub fn cs(k: Word) -> Register {
    Register::load(k).complement()
}

/// The ones'-complement negation of a word: every bit flipped.
pub fn negate(word: Word) -> Word {
    Word::from_bits(!word.bits())
}

/// What `TS K` does.
#[derive(Debug, Clone, Copy, PartialEq, Eq)]
pub struct Ts {
    /// The word written to K: A, overflow-corrected.
    pub stored: Word,
    /// A afterwards: unchanged, or ±1 if it held an overflow.
    pub a: Register,
    /// Whether the next instruction is skipped, which it is when A held an overflow.
    pub skips: bool,
}

/// `TS K`: A → K, and on overflow, ±1 → A and skip the next instruction.
pub fn ts(a: Register) -> Ts {
    let stored = a.corrected();
    match a.overflow() {
        Overflow::None => Ts { stored, a, skips: false },
        Overflow::Positive => Ts {
            stored,
            a: Register(1),
            skips: true,
        },
        Overflow::Negative => Ts {
            stored,
            a: Register::load(negate(Word::from_bits(1))),
            skips: true,
        },
    }
}

/// `MP K`: A × K → A, L, the 28-bit product with both words carrying its sign. A product with a
/// zero factor is a zero: +0 when K is ±0, otherwise signed by both factors.
pub fn mp(a: Register, k: Word) -> Pair {
    let multiplicand = a.corrected();
    let (hi, lo) = if k.as_i16() == 0 {
        (Word::PLUS_ZERO, Word::PLUS_ZERO)
    } else if multiplicand.as_i16() == 0 {
        let negative = multiplicand.is_negative_zero() != k.is_negative();
        let zero = if negative { Word::MINUS_ZERO } else { Word::PLUS_ZERO };
        (zero, zero)
    } else {
        let product = i32::from(multiplicand.as_i16()) * i32::from(k.as_i16());
        split_agreeing(product)
    };
    Pair {
        a: Register::load(hi),
        l: Register::load(lo),
    }
}

/// The two words of a nonzero double-length value with both words carrying its sign.
fn split_agreeing(value: i32) -> (Word, Word) {
    let magnitude = value.unsigned_abs();
    let hi = Word::from_magnitude((magnitude >> 14) as u16, value < 0);
    let lo = Word::from_magnitude((magnitude & 0o37777) as u16, value < 0);
    (hi, lo)
}

/// `DV K`: A, L ÷ K → A (quotient), L (remainder).
///
/// When |A, L| < |K| this is the usual truncating division, with the quotient signed by both
/// operands and the remainder by the dividend. Otherwise the AGC produces what its divide
/// sequence happens to produce, and so does this.
pub fn dv(dividend: Pair, k: Word) -> Pair {
    let (hi, lo) = make_signs_agree(dividend.a.corrected(), dividend.l);
    let abs_a = hi.magnitude();
    let abs_l = lo.magnitude();
    let abs_k = k.magnitude();

    if abs_a > abs_k || (abs_a == abs_k && abs_l != 0) {
        return simulate_dv(dividend, Register::load(k));
    }
    if abs_a == 0 && abs_l == 0 {
        // A zero dividend: A gets a zero, or the maximum for 0 ÷ 0, signed by L (as it was, not
        // as normalised) and K. L is kept.
        let negative = Word::from_bits(dividend.l.0).is_negative() != k.is_negative();
        let magnitude = if abs_k == 0 { Word::MAX_MAGNITUDE as u16 } else { 0 };
        return Pair {
            a: Register::load(Word::from_magnitude(magnitude, negative)),
            l: dividend.l,
        };
    }
    if abs_a == abs_k {
        // The dividend equals the divisor (and L is +0): the quotient is the maximum.
        let negative = hi != k;
        return Pair {
            a: Register::load(Word::from_magnitude(Word::MAX_MAGNITUDE as u16, negative)),
            l: Register::load(hi),
        };
    }

    let value = i32::from(hi.as_i16()) * (1 << 14) + i32::from(lo.as_i16());
    let divisor = i32::from(k.as_i16());
    let quotient = value / divisor;
    let remainder = value % divisor;
    let remainder = if remainder == 0 {
        if value >= 0 { Word::PLUS_ZERO } else { Word::MINUS_ZERO }
    } else {
        Word::from_i16(remainder as i16).expect("a remainder is smaller than the divisor")
    };
    Pair {
        a: Register::load(Word::from_i16(quotient as i16).expect("the quotient fits when |A| < |K|")),
        l: Register::load(remainder),
    }
}

/// yaAGC's `SpToDecent` and back: the two words of a double-length value rewritten so they have
/// the same sign, keeping the value. With a zero upper word, the sign is the lower word's.
///
/// One case doesn't keep the value. yaAGC looks for a zero lower word with the 15-bit zeros,
/// but L holds −0 sign-extended (0177777), so a −0 under a positive upper word takes the borrow
/// instead, whose 2^14 then falls off the lower word: (h, −0) becomes (h − 1, +0).
fn make_signs_agree(hi: Word, l: Register) -> (Word, Word) {
    let lo = Word::from_bits(l.0);
    if hi.as_i16() == 0 {
        let zero = if lo.is_negative() { Word::MINUS_ZERO } else { Word::PLUS_ZERO };
        return (zero, lo);
    }
    if hi.is_negative() == lo.is_negative() {
        return (hi, lo);
    }
    if l.0 == Word::PLUS_ZERO.bits() || l.0 == Word::MINUS_ZERO.bits() {
        let zero = if hi.is_negative() { Word::MINUS_ZERO } else { Word::PLUS_ZERO };
        return (hi, zero);
    }
    // Borrow one from the upper word: hi × 2^14 + lo = (hi ∓ 1) × 2^14 + (lo ± 2^14).
    let negative = hi.is_negative();
    let (hi_mag, lo_mag) = (hi.magnitude(), lo.magnitude());
    (
        Word::from_magnitude(hi_mag - 1, negative),
        Word::from_magnitude(((1 << 14) - lo_mag) & Word::MAX_MAGNITUDE as u16, negative),
    )
}

/// The AGC's divide sequence step by step (yaAGC's `SimulateDV`), for the cases where the
/// quotient doesn't fit.
fn simulate_dv(dividend: Pair, divisor: Register) -> Pair {
    let mut a = dividend.a.0;
    let mut l = dividend.l.0;
    let mut divisor = divisor.0;

    let mut dividend_sign = a & 0o100000;
    if dividend_sign == 0 {
        a = !a;
    }
    if a == 0o177777 {
        dividend_sign = l & 0o100000;
    }
    if dividend_sign != 0 {
        l = !l;
    }

    l = add16(l, 0o40000);
    if Register(l).overflow() != Overflow::Positive {
        a = add16(a, 1);
    }
    let mut remainder = a;

    let divisor_sign = divisor & 0o100000;
    if divisor_sign != 0 {
        divisor = !divisor;
    }
    let quotient_sign = l & 0o100000;
    let mut quotient = quotient_sign | ((l & 0o37777) << 1) | (quotient_sign >> 15);

    for _ in 0..14 {
        quotient <<= 1;
        let remainder_sign = remainder & 0o100000;
        remainder = remainder_sign | ((remainder & 0o37777) << 1);
        if quotient & 0o100000 == 0 {
            remainder |= remainder_sign >> 15;
        }
        let sum = add16(remainder, divisor);
        if sum & 0o100000 != 0 {
            quotient |= 1;
            remainder = sum;
        }
    }
    let a = quotient_sign | (quotient & 0o77777);
    Pair {
        a: Register(if dividend_sign != divisor_sign { !a } else { a }),
        l: Register(if dividend_sign != 0 { remainder } else { !remainder }),
    }
}

/// What `DAS K` does.
#[derive(Debug, Clone, Copy, PartialEq, Eq)]
pub struct Das {
    /// K, K+1 afterwards: A, L + K, K+1, each word added on its own, with the lower word's
    /// overflow carried into the upper. The words may end up with different signs.
    pub stored: DoubleWord,
    /// A afterwards: the upper word's overflow, as +1, −1 or +0. L is left +0.
    pub a: Register,
}

/// `DAS K`: A, L + K, K+1 → K, K+1, then the overflow → A and +0 → L.
pub fn das(addend: Pair, k: DoubleWord) -> Das {
    let lsw = add16(addend.l.0, Register::load(k.lo).0);
    let mut msw = add16(addend.a.0, Register::load(k.hi).0);
    match Register(lsw).overflow() {
        Overflow::Positive => msw = add16(msw, 1),
        Overflow::Negative => msw = add16(msw, Register::load(negate(Word::from_bits(1))).0),
        Overflow::None => {}
    }
    let a = match Register(msw).overflow() {
        Overflow::Positive => Register(1),
        Overflow::Negative => Register::load(negate(Word::from_bits(1))),
        Overflow::None => Register::ZERO,
    };
    Das {
        stored: DoubleWord {
            hi: Register(msw).corrected(),
            lo: Register(lsw).corrected(),
        },
        a,
    }
}

/// `DCA K`: K, K+1 → A, L.
pub fn dca(k: DoubleWord) -> Pair {
    Pair {
        a: Register::load(k.hi),
        l: Register::load(k.lo),
    }
}

/// `DCS K`: −(K, K+1) → A, L.
pub fn dcs(k: DoubleWord) -> Pair {
    Pair {
        a: Register::load(negate(k.hi)),
        l: Register::load(negate(k.lo)),
    }
}

#[cfg(test)]
mod tests {
    use super::*;

    fn w(value: i16) -> Word {
        Word::from_i16(value).unwrap()
    }

    fn reg(value: i16) -> Register {
        Register::load(w(value))
    }

    #[test]
    fn ad_adds_and_overflows_into_bit_16() {
        assert_eq!(ad(reg(2), w(3)), reg(5));
        assert_eq!(ad(reg(-2), w(3)), reg(1));
        // The end-around carry: -2 + -3 = -5.
        assert_eq!(ad(reg(-2), w(-3)), reg(-5));
        // A number plus its negative is -0, and so is -0 + -0; +0 + -0 is -0.
        assert_eq!(ad(reg(5), w(-5)).corrected(), Word::MINUS_ZERO);
        assert_eq!(
            ad(Register::load(Word::MINUS_ZERO), Word::MINUS_ZERO).corrected(),
            Word::MINUS_ZERO
        );
        assert_eq!(ad(Register::ZERO, Word::MINUS_ZERO).corrected(), Word::MINUS_ZERO);
        assert_eq!(ad(Register::ZERO, Word::PLUS_ZERO), Register::ZERO);

        let positive = ad(reg(16383), w(1));
        assert_eq!(positive.bits(), 0o040000);
        assert_eq!(positive.overflow(), Overflow::Positive);
        let negative = ad(reg(-16383), w(-1));
        assert_eq!(negative.bits(), 0o137777);
        assert_eq!(negative.overflow(), Overflow::Negative);
    }

    #[test]
    fn su_subtracts() {
        assert_eq!(su(reg(2), w(3)), reg(-1));
        assert_eq!(su(reg(5), w(5)).corrected(), Word::MINUS_ZERO);
        assert_eq!(su(reg(-16383), w(1)).overflow(), Overflow::Negative);
    }

    #[test]
    fn ts_stores_overflow_corrected_and_skips() {
        let plain = ts(reg(-7));
        assert_eq!((plain.stored, plain.a, plain.skips), (w(-7), reg(-7), false));

        // 16383 + 16383 = 32766 stores as 32766 - 16384 = 16382, and A becomes +1.
        let up = ts(ad(reg(16383), w(16383)));
        assert_eq!((up.stored, up.a, up.skips), (w(16382), reg(1), true));
        // -16383 + -1 stores as -0, and A becomes -1.
        let down = ts(ad(reg(-16383), w(-1)));
        assert_eq!((down.stored, down.a, down.skips), (Word::MINUS_ZERO, reg(-1), true));
    }

    #[test]
    fn mp_gives_the_double_length_product() {
        // 0.5 × 0.5 = 0.25: 020000 × 020000 → 010000, 00000.
        let product = mp(reg(0o20000), w(0o20000));
        assert_eq!((product.a, product.l), (reg(0o10000), Register::ZERO));
        // The largest magnitudes: 37777 × 37777 = 37776, 00001.
        let product = mp(reg(16383), w(16383));
        assert_eq!((product.a, product.l), (reg(0o37776), reg(1)));
        let product = mp(reg(-16383), w(16383));
        assert_eq!((product.a, product.l), (reg(-0o37776), reg(-1)));
        // A small product keeps the sign in both words.
        let product = mp(reg(-3), w(5));
        assert_eq!(product.a.corrected(), Word::MINUS_ZERO);
        assert_eq!(product.l, reg(-15));
    }

    #[test]
    fn mp_signs_zero_products() {
        let minus = Register::load(Word::MINUS_ZERO);
        let cases = [
            (Register::ZERO, w(5), Word::PLUS_ZERO),
            (Register::ZERO, w(-5), Word::MINUS_ZERO),
            (minus, w(5), Word::MINUS_ZERO),
            (minus, w(-5), Word::PLUS_ZERO),
            (reg(-5), Word::PLUS_ZERO, Word::PLUS_ZERO),
            (reg(-5), Word::MINUS_ZERO, Word::PLUS_ZERO),
        ];
        for (a, k, zero) in cases {
            let product = mp(a, k);
            assert_eq!((product.a.corrected(), product.l.corrected()), (zero, zero), "{a:?} × {k:?}");
        }
    }

    #[test]
    fn dv_divides_when_the_quotient_fits() {
        // 0.25 ÷ 0.5 = 0.5.
        let quotient = dv(
            Pair {
                a: reg(0o10000),
                l: Register::ZERO,
            },
            w(0o20000),
        );
        assert_eq!((quotient.a, quotient.l), (reg(0o20000), Register::ZERO));
        // (1 × 2^14 + 1) ÷ 3 = 5461 remainder 2; with the dividend negative, both negate.
        let quotient = dv(Pair { a: reg(1), l: reg(1) }, w(3));
        assert_eq!((quotient.a, quotient.l), (reg(5461), reg(2)));
        let quotient = dv(Pair { a: reg(-1), l: reg(-1) }, w(3));
        assert_eq!((quotient.a, quotient.l), (reg(-5461), reg(-2)));
        let quotient = dv(Pair { a: reg(1), l: reg(1) }, w(-3));
        assert_eq!((quotient.a, quotient.l), (reg(-5461), reg(2)));
        // Mixed-sign words: 1 × 2^14 - 1 = 16383, ÷ 2 = 8191 remainder 1.
        let quotient = dv(Pair { a: reg(1), l: reg(-1) }, w(2));
        assert_eq!((quotient.a, quotient.l), (reg(8191), reg(1)));
    }

    #[test]
    fn dv_edge_cases() {
        // Equal magnitudes give the maximum, and L gets A.
        let quotient = dv(
            Pair {
                a: reg(5),
                l: Register::ZERO,
            },
            w(-5),
        );
        assert_eq!((quotient.a, quotient.l), (reg(-16383), reg(5)));
        // A zero dividend gives a signed zero and leaves L alone; 0 ÷ 0 is the maximum.
        let quotient = dv(
            Pair {
                a: Register::ZERO,
                l: Register::ZERO,
            },
            w(-5),
        );
        assert_eq!((quotient.a.corrected(), quotient.l), (Word::MINUS_ZERO, Register::ZERO));
        let quotient = dv(
            Pair {
                a: Register::ZERO,
                l: Register::ZERO,
            },
            Word::PLUS_ZERO,
        );
        assert_eq!(quotient.a, reg(16383));
        // yaAGC's quirk: L = −0 under a positive A loses 2^14, so (1, −0) ÷ K is 0 ÷ K, signed by
        // L: −0, and L stays −0. Found by the yaAGC comparison in crates/harness.
        let minus_zero = Register::load(Word::MINUS_ZERO);
        let quotient = dv(
            Pair {
                a: reg(1),
                l: minus_zero,
            },
            w(0o22310),
        );
        assert_eq!((quotient.a, quotient.l), (minus_zero, minus_zero));
        let quotient = dv(
            Pair {
                a: reg(2),
                l: minus_zero,
            },
            w(3),
        );
        assert_eq!((quotient.a, quotient.l), (reg(5461), reg(1)));
    }

    #[test]
    fn das_adds_word_by_word() {
        let sum = das(
            Pair {
                a: reg(1),
                l: reg(16383),
            },
            DoubleWord { hi: w(2), lo: w(1) },
        );
        assert_eq!(
            sum.stored,
            DoubleWord {
                hi: w(4),
                lo: Word::PLUS_ZERO
            }
        );
        assert_eq!(sum.a, Register::ZERO);
        // Signs may disagree afterwards: (1, 5) + (0, -7) = (1, -2).
        let sum = das(Pair { a: reg(1), l: reg(5) }, DoubleWord { hi: w(0), lo: w(-7) });
        assert_eq!(sum.stored, DoubleWord { hi: w(1), lo: w(-2) });
        // An overflow out of the upper word leaves ±1 in A.
        let sum = das(
            Pair {
                a: reg(16383),
                l: reg(16383),
            },
            DoubleWord { hi: w(0), lo: w(1) },
        );
        assert_eq!(
            sum.stored,
            DoubleWord {
                hi: Word::PLUS_ZERO,
                lo: Word::PLUS_ZERO
            }
        );
        assert_eq!(sum.a, reg(1));
    }

    #[test]
    fn dca_and_dcs_load() {
        let k = DoubleWord { hi: w(3), lo: w(-4) };
        assert_eq!(dca(k), Pair { a: reg(3), l: reg(-4) });
        assert_eq!(dcs(k), Pair { a: reg(-3), l: reg(4) });
    }
}
