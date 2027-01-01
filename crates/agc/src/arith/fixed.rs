//! The language's fixed-point arithmetic: `sp<Bk>` and `dp<Bk>` values and the operations of
//! semantics section 3, exactly.
//!
//! This is the meaning of each operation. The compiler folds constants with it, and the
//! differential tests compare what compiled code computes on yaAGC with it. Each operation
//! works out its result type from its operands' (semantics 3.1), so callers never pass a scale
//! that could disagree with them; only a quotient's scale and a conversion's target are chosen.
//!
//! Values are exact: an `sp<Bk>` is a whole number of units of 2^(k−14), within ±(2^14 − 1),
//! and a `dp<Bk>` a whole number of units of 2^(k−28), within ±(2^28 − 1). Both zeros are the
//! same value (semantics 3.3); [`Fixed::words`] stores zero as +0 and a `dp`'s words with
//! agreeing signs.
//!
//! **Rounding.** Every operation that drops bits truncates toward zero, as `MP` by a power of
//! two, `DV`, and taking the upper word of a sign-agreed `dp` do. That covers aligning an
//! operand to a larger scale, `D × S`, `D × D`, a quotient and a narrowing `as`.
//!
//! **Failed checks.** An operation that can fail returns a [`Fault`]; its `saturating_` form
//! gives what `saturate(e)` and the `continue` policy give instead (semantics 3.2 and 10.2).

use std::{
    cmp::Ordering,
    fmt,
    ops::{Mul, Neg},
};

use crate::{
    Word,
    arith::machine::DoubleWord,
    interp::{self, Triple},
};

/// A scale, `Bk`: a value `v` is stored as the fraction `v / 2^k`.
#[derive(Debug, Clone, Copy, PartialEq, Eq, Hash, PartialOrd, Ord)]
pub struct Scale(i16);

impl Scale {
    /// `int` is `sp<B14>`.
    pub const INT: Scale = Scale(14);

    pub const fn new(k: i16) -> Self {
        Self(k)
    }

    /// The `k` of `Bk`.
    pub fn exponent(self) -> i16 {
        self.0
    }

    /// The scale of a product, B(a+b).
    pub fn product(a: Scale, b: Scale) -> Scale {
        Scale(a.0.checked_add(b.0).expect("a product's scale fits an i16"))
    }

    /// The scale of a quotient with no type from context, B(a−b).
    pub fn quotient(a: Scale, b: Scale) -> Scale {
        Scale(a.0.checked_sub(b.0).expect("a quotient's scale fits an i16"))
    }
}

impl fmt::Display for Scale {
    fn fmt(&self, f: &mut fmt::Formatter<'_>) -> fmt::Result {
        write!(f, "B{}", self.0)
    }
}

/// Single or double precision: one word or two.
#[derive(Debug, Clone, Copy, PartialEq, Eq, Hash, PartialOrd, Ord)]
pub enum Precision {
    Single,
    Double,
}

impl Precision {
    /// The bits after the binary point.
    pub fn fraction_bits(self) -> u32 {
        match self {
            Precision::Single => 14,
            Precision::Double => 28,
        }
    }

    /// The largest magnitude, in units.
    pub fn max_units(self) -> i32 {
        (1 << self.fraction_bits()) - 1
    }
}

/// A fixed-point type, `sp<Bk>` or `dp<Bk>`. Units and ranges aren't part of the arithmetic.
#[derive(Debug, Clone, Copy, PartialEq, Eq, Hash)]
pub struct Ty {
    pub precision: Precision,
    pub scale: Scale,
}

impl Ty {
    pub const INT: Ty = Ty::sp(Scale::INT);

    pub const fn sp(scale: Scale) -> Self {
        Self {
            precision: Precision::Single,
            scale,
        }
    }

    pub const fn dp(scale: Scale) -> Self {
        Self {
            precision: Precision::Double,
            scale,
        }
    }

    /// Whether every value of `from` converts to this type without a check: implicitly
    /// (semantics 2.4). Low-order bits may be lost.
    pub fn holds(self, from: Ty) -> bool {
        self.scale >= from.scale && self.precision >= from.precision
    }

    /// The type of `a + b`, `a - b` and of comparing them: the larger scale, and `dp` if
    /// either is.
    pub fn common(a: Ty, b: Ty) -> Ty {
        Ty {
            precision: a.precision.max(b.precision),
            scale: a.scale.max(b.scale),
        }
    }

    /// The binary exponent of one unit, k − 14 or k − 28.
    pub fn unit_exponent(self) -> i32 {
        i32::from(self.scale.0) - self.precision.fraction_bits() as i32
    }
}

impl fmt::Display for Ty {
    fn fmt(&self, f: &mut fmt::Formatter<'_>) -> fmt::Result {
        match self.precision {
            Precision::Single => write!(f, "sp<{}>", self.scale),
            Precision::Double => write!(f, "dp<{}>", self.scale),
        }
    }
}

/// A failed check (semantics 3.2).
#[derive(Debug, Clone, Copy, PartialEq, Eq, Hash)]
pub enum Fault {
    /// `+` or `-` overflowed its result type.
    Overflow,
    /// A quotient doesn't fit its scale: the division guard.
    Quotient,
    /// Division by ±0.
    DivideByZero,
    /// A narrowing `as` lost range.
    Narrowing,
}

impl fmt::Display for Fault {
    fn fmt(&self, f: &mut fmt::Formatter<'_>) -> fmt::Result {
        f.write_str(match self {
            Fault::Overflow => "overflow",
            Fault::Quotient => "quotient doesn't fit",
            Fault::DivideByZero => "division by zero",
            Fault::Narrowing => "narrowing conversion lost range",
        })
    }
}

/// A value of an `sp` or `dp` type.
#[derive(Debug, Clone, Copy, PartialEq, Eq, Hash)]
pub struct Fixed {
    ty: Ty,
    /// The value in units of the type's resolution, within ± `max_units`.
    units: i32,
}

/// A single-precision value: the divisor of a division and the multiplier of a product.
#[derive(Debug, Clone, Copy, PartialEq, Eq, Hash)]
pub struct Sp(Fixed);

/// How a `dp` or an `sp` is stored.
#[derive(Debug, Clone, Copy, PartialEq, Eq, Hash)]
pub enum Words {
    Single(Word),
    Double(DoubleWord),
}

impl Fixed {
    /// The value `units × 2^(k − 14)` (or `k − 28`), if it is in range.
    pub fn from_units(ty: Ty, units: i32) -> Option<Self> {
        (units.unsigned_abs() <= ty.precision.max_units() as u32).then_some(Self { ty, units })
    }

    /// The value an `sp` holds.
    pub fn from_word(scale: Scale, word: Word) -> Self {
        Self {
            ty: Ty::sp(scale),
            units: i32::from(word.as_i16()),
        }
    }

    /// The value a `dp` holds. Its words may have different signs.
    pub fn from_double(scale: Scale, words: DoubleWord) -> Self {
        let units = i32::from(words.hi.as_i16()) * (1 << 14) + i32::from(words.lo.as_i16());
        Self {
            ty: Ty::dp(scale),
            units,
        }
    }

    /// The largest value of a type, or its negative.
    pub fn limit(ty: Ty, negative: bool) -> Self {
        let max = ty.precision.max_units();
        Self {
            ty,
            units: if negative { -max } else { max },
        }
    }

    pub fn zero(ty: Ty) -> Self {
        Self { ty, units: 0 }
    }

    pub fn ty(self) -> Ty {
        self.ty
    }

    pub fn units(self) -> i32 {
        self.units
    }

    pub fn is_zero(self) -> bool {
        self.units == 0
    }

    pub fn is_negative(self) -> bool {
        self.units < 0
    }

    /// The single-precision value, if this is one.
    pub fn as_sp(self) -> Option<Sp> {
        (self.ty.precision == Precision::Single).then_some(Sp(self))
    }

    /// The words that store the value: zero is +0, and a `dp`'s words have the value's sign.
    pub fn words(self) -> Words {
        let negative = self.units < 0;
        let magnitude = self.units.unsigned_abs();
        match self.ty.precision {
            Precision::Single => Words::Single(Word::from_magnitude(magnitude as u16, negative && magnitude != 0)),
            Precision::Double => {
                let negative = negative && magnitude != 0;
                Words::Double(DoubleWord {
                    hi: Word::from_magnitude((magnitude >> 14) as u16, negative),
                    lo: Word::from_magnitude((magnitude & 0o37777) as u16, negative),
                })
            }
        }
    }

    /// The value in units of `ty`, truncated toward zero, whether or not it fits: the ideal
    /// result of a conversion, before any check. Past 2^62 it saturates. It never decreases as
    /// the value grows, so the ends of a range of values convert to the ends of the result's.
    pub fn rescaled(self, ty: Ty) -> i64 {
        shift(i64::from(self.units), self.ty.unit_exponent() - ty.unit_exponent())
    }

    /// An implicit conversion to a type that holds this one's range (semantics 2.4).
    ///
    /// Panics if `ty` doesn't hold it: the type checker allows only those.
    pub fn widen(self, ty: Ty) -> Fixed {
        assert!(ty.holds(self.ty), "{} doesn't implicitly convert to {ty}", self.ty);
        Fixed {
            ty,
            units: self.rescaled(ty) as i32,
        }
    }

    /// `x as T`: a checked conversion.
    pub fn convert(self, ty: Ty) -> Result<Fixed, Fault> {
        Fixed::in_range(ty, self.rescaled(ty)).ok_or(Fault::Narrowing)
    }

    /// `saturate(x as T)`.
    pub fn saturating_convert(self, ty: Ty) -> Fixed {
        Fixed::clamped(ty, self.rescaled(ty))
    }

    fn in_range(ty: Ty, units: i64) -> Option<Fixed> {
        let units = i32::try_from(units).ok()?;
        Fixed::from_units(ty, units)
    }

    fn clamped(ty: Ty, units: i64) -> Fixed {
        let max = i64::from(ty.precision.max_units());
        Fixed {
            ty,
            units: units.clamp(-max, max) as i32,
        }
    }

    /// Both operands in the type of their sum.
    fn aligned(a: Fixed, b: Fixed) -> (Ty, i64, i64) {
        let ty = Ty::common(a.ty, b.ty);
        (ty, a.rescaled(ty), b.rescaled(ty))
    }

    /// `a + b`, checked.
    pub fn checked_add(a: Fixed, b: Fixed) -> Result<Fixed, Fault> {
        let (ty, a, b) = Fixed::aligned(a, b);
        Fixed::in_range(ty, a + b).ok_or(Fault::Overflow)
    }

    /// `a - b`, checked.
    pub fn checked_sub(a: Fixed, b: Fixed) -> Result<Fixed, Fault> {
        Fixed::checked_add(a, -b)
    }

    /// `saturate(a + b)`.
    pub fn saturating_add(a: Fixed, b: Fixed) -> Fixed {
        let (ty, a, b) = Fixed::aligned(a, b);
        Fixed::clamped(ty, a + b)
    }

    /// `saturate(a - b)`.
    pub fn saturating_sub(a: Fixed, b: Fixed) -> Fixed {
        Fixed::saturating_add(a, -b)
    }

    /// `wrap(a + b)`: an overflow loses its carry out of the top bit, as `TS` (or `DAS`) stores
    /// it. A sum past the maximum comes back 2^14 units lower (2^28 for a `dp`).
    pub fn wrapping_add(a: Fixed, b: Fixed) -> Fixed {
        let (ty, a, b) = Fixed::aligned(a, b);
        let sum = a + b;
        let max = i64::from(ty.precision.max_units());
        let modulus = max + 1;
        let units = if sum > max {
            sum - modulus
        } else if sum < -max {
            sum + modulus
        } else {
            sum
        };
        Fixed { ty, units: units as i32 }
    }

    /// `wrap(a - b)`.
    pub fn wrapping_sub(a: Fixed, b: Fixed) -> Fixed {
        Fixed::wrapping_add(a, -b)
    }

    /// `abs(a)`.
    pub fn abs(self) -> Fixed {
        Fixed {
            ty: self.ty,
            units: self.units.abs(),
        }
    }

    /// `a / b` into `into`, checked: an `sp` or a `dp` for an `sp` divisor, a `dp` for a `dp` one.
    /// Fails if `b` is ±0 or the quotient doesn't fit.
    pub fn checked_div(a: Fixed, b: Fixed, into: Ty) -> Result<Fixed, Fault> {
        match quotient(a, b, into) {
            Quotient::ByZero => Err(Fault::DivideByZero),
            Quotient::TooLarge { .. } => Err(Fault::Quotient),
            Quotient::Fits(value) => Ok(value),
        }
    }

    /// `saturate(a / b)`. Division by zero gives ± the maximum with the dividend's sign (+ for a
    /// zero dividend); a quotient too large gives the maximum with its sign. For a `dp` divisor
    /// that is what `DDV`'s overflow leaves (INTERP:1824-1829, 1885-1891).
    pub fn saturating_div(a: Fixed, b: Fixed, into: Ty) -> Fixed {
        match quotient(a, b, into) {
            Quotient::ByZero => Fixed::limit(into, a.is_negative()),
            Quotient::TooLarge { negative } => Fixed::limit(into, negative),
            Quotient::Fits(value) => value,
        }
    }

    /// The dividend `DDV` divides to give a quotient at scale `scale`: `a` as a
    /// `dp<B(scale + b)>`, saturated. A dividend too large for it gives a quotient too large.
    pub fn ddv_dividend(a: Fixed, b: Fixed, scale: Scale) -> Fixed {
        a.saturating_convert(Ty::dp(Scale::product(scale, b.ty.scale)))
    }

    /// Compares the exact values of `a` and `b`, whatever their types: bits below the coarser
    /// scale count (semantics 3.1). ±0 are equal.
    pub fn compare(a: Fixed, b: Fixed) -> Ordering {
        let by_sign = a.units.signum().cmp(&b.units.signum());
        if by_sign != Ordering::Equal || a.units == 0 {
            return by_sign;
        }
        // The same sign: compare in units of the finer scale. A shift past 2^64 makes that
        // operand's magnitude larger than any other's, which are below 2^31.
        let by = a.ty.unit_exponent() - b.ty.unit_exponent();
        if by.abs() > 64 {
            let a_is_larger = by > 0;
            return if a_is_larger == (a.units > 0) {
                Ordering::Greater
            } else {
                Ordering::Less
            };
        }
        let (a, b) = (i128::from(a.units), i128::from(b.units));
        if by >= 0 { (a << by).cmp(&b) } else { a.cmp(&(b << -by)) }
    }

    /// The exact value as `numerator × 2^exponent`.
    pub fn exact(self) -> (i32, i32) {
        (self.units, self.ty.unit_exponent())
    }
}

impl Sp {
    pub fn new(scale: Scale, word: Word) -> Self {
        Sp(Fixed::from_word(scale, word))
    }

    pub fn value(self) -> Fixed {
        self.0
    }
}

impl From<Sp> for Fixed {
    fn from(sp: Sp) -> Self {
        sp.0
    }
}

/// `-a`. Ones' complement has no asymmetric limit, so it can't overflow.
impl Neg for Fixed {
    type Output = Fixed;

    fn neg(self) -> Fixed {
        Fixed {
            ty: self.ty,
            units: -self.units,
        }
    }
}

/// `a * b` with `b` single precision: `dp<B(a+b)>`. `S × S` is exact; `D × S` truncates toward
/// zero. It can't overflow.
impl Mul<Sp> for Fixed {
    type Output = Fixed;

    fn mul(self, b: Sp) -> Fixed {
        self.product(b.0)
    }
}

impl Fixed {
    /// `a * b`, of any precisions: `dp<B(a+b)>`, the exact product truncated toward zero. It
    /// can't overflow. For `D × D` that is what the interpreter's `DMP` gives on words that
    /// agree in sign (`agc::interp`'s tests).
    pub fn product(self, b: Fixed) -> Fixed {
        let ty = Ty::dp(Scale::product(self.ty.scale, b.ty.scale));
        let product = i64::from(self.units) * i64::from(b.units);
        let dropped = self.ty.precision.fraction_bits() + b.ty.precision.fraction_bits() - 28;
        Fixed {
            ty,
            units: (product / (1 << dropped)) as i32,
        }
    }
}

/// The exact decimal value, with its type: `0.375 sp<B0>`.
impl fmt::Display for Fixed {
    fn fmt(&self, f: &mut fmt::Formatter<'_>) -> fmt::Result {
        write!(f, "{} {}", decimal(self.units, self.ty.unit_exponent()), self.ty)
    }
}

/// `numerator × 2^exponent` as an exact decimal. Every such number has one.
pub fn decimal(numerator: impl Into<i64>, exponent: i32) -> String {
    let numerator: i64 = numerator.into();
    let sign = if numerator < 0 { "-" } else { "" };
    let magnitude = u128::from(numerator.unsigned_abs());
    if exponent >= 0 {
        // Large scales are rare, and their values whole: print them in full.
        let mut digits = magnitude.to_string();
        for _ in 0..exponent {
            digits = double(&digits);
        }
        return format!("{sign}{digits}.0");
    }
    // magnitude / 2^n = magnitude × 5^n / 10^n.
    let n = exponent.unsigned_abs() as usize;
    let mut digits = magnitude.to_string();
    for _ in 0..n {
        digits = times_five(&digits);
    }
    let digits = format!("{digits:0>width$}", width = n + 1);
    let (whole, fraction) = digits.split_at(digits.len() - n);
    let fraction = fraction.trim_end_matches('0');
    let fraction = if fraction.is_empty() { "0" } else { fraction };
    format!("{sign}{whole}.{fraction}")
}

fn double(digits: &str) -> String {
    multiply_decimal(digits, 2)
}

fn times_five(digits: &str) -> String {
    multiply_decimal(digits, 5)
}

/// A decimal string times a small factor, in decimal, so no width limits it.
fn multiply_decimal(digits: &str, factor: u32) -> String {
    let mut out = Vec::with_capacity(digits.len() + 1);
    let mut carry = 0;
    for digit in digits.bytes().rev() {
        let value = u32::from(digit - b'0') * factor + carry;
        out.push(b'0' + (value % 10) as u8);
        carry = value / 10;
    }
    while carry > 0 {
        out.push(b'0' + (carry % 10) as u8);
        carry /= 10;
    }
    while out.len() > 1 && out.last() == Some(&b'0') {
        out.pop();
    }
    out.reverse();
    String::from_utf8(out).expect("digits are ASCII")
}

enum Quotient {
    ByZero,
    TooLarge { negative: bool },
    Fits(Fixed),
}

/// The quotient `a / b` in units of `into`, truncated toward zero, whether or not it fits, or
/// `None` if `b` is ±0: the ideal result of a division, before any check. Past 2^62 it
/// saturates. For divisors of one sign, it moves one way as either operand grows, so the
/// corners of a range of operands give the ends of the quotient's. A quotient by an `sp` is an
/// `sp` or a `dp`; one by a `dp` is a `dp`.
///
/// For a `dp` divisor it divides the dividend `DDV` divides, [`Fixed::ddv_dividend`] without the
/// saturation, and `DDV`'s quotient is within [`interp::DDV_ERROR`] units of it when it fits.
pub fn exact_quotient(a: Fixed, b: Fixed, into: Ty) -> Option<i64> {
    assert!(
        b.ty.precision == Precision::Single || into.precision == Precision::Double,
        "a quotient by a dp is a dp"
    );
    if b.units == 0 {
        return None;
    }
    let (a_units, a_exponent) = match b.ty.precision {
        Precision::Single => (i64::from(a.units), a.ty.unit_exponent()),
        Precision::Double => {
            let dividend = Ty::dp(Scale::product(into.scale, b.ty.scale));
            (a.rescaled(dividend), dividend.unit_exponent())
        }
    };
    // q = (a × 2^ea) / (b.units × 2^eb) / 2^eq, so q = a × 2^(ea − eb − eq) / b.units.
    let exponent = a_exponent - b.ty.unit_exponent() - into.unit_exponent();
    // |a| ≤ 2^62 and |b.units| ≥ 1: past these shifts the answer is already known.
    let q = if a_units == 0 || exponent < -64 {
        0
    } else if exponent > 64 {
        let negative = (a_units < 0) != (b.units < 0);
        if negative { -(1 << 62) } else { 1 << 62 }
    } else if exponent >= 0 {
        (i128::from(a_units) << exponent) / i128::from(b.units)
    } else {
        i128::from(a_units) / (i128::from(b.units) << -exponent)
    };
    Some(q.clamp(-(1 << 62), 1 << 62) as i64)
}

/// The quotient `a / b` into `into`. An `sp` divisor gives the exact quotient truncated; a `dp`
/// one gives `DDV`'s bits on the words that store its operands.
fn quotient(a: Fixed, b: Fixed, into: Ty) -> Quotient {
    let negative = (a.units < 0) != (b.units < 0);
    let scale = into.scale;
    if b.ty.precision == Precision::Double {
        if b.is_zero() {
            return Quotient::ByZero;
        }
        let (Words::Double(n), Words::Double(d)) = (Fixed::ddv_dividend(a, b, scale).words(), b.words()) else {
            unreachable!("a dp's words are double")
        };
        let division = interp::ddv(Triple([n.hi, n.lo, Word::PLUS_ZERO]), d);
        return if division.overflow {
            Quotient::TooLarge { negative }
        } else {
            Quotient::Fits(Fixed::from_double(scale, division.mpac.double()))
        };
    }
    match exact_quotient(a, b, into) {
        None => Quotient::ByZero,
        Some(q) => match Fixed::in_range(into, q) {
            Some(value) => Quotient::Fits(value),
            None => Quotient::TooLarge { negative },
        },
    }
}

/// `units × 2^by`, truncated toward zero when `by` is negative. A left shift is used only on
/// values whose result is range-checked, so one past 2^62 saturates rather than wrapping.
fn shift(units: i64, by: i32) -> i64 {
    if by >= 0 {
        if units == 0 {
            0
        } else if by > 32 {
            units.signum() << 62
        } else {
            units << by
        }
    } else if by < -62 {
        0
    } else {
        // Integer division truncates toward zero, as the AGC's shifts do.
        units / (1 << -by)
    }
}

#[cfg(test)]
mod tests {
    use super::*;

    fn sp(k: i16, units: i32) -> Fixed {
        Fixed::from_units(Ty::sp(Scale::new(k)), units).unwrap()
    }

    fn dp(k: i16, units: i32) -> Fixed {
        Fixed::from_units(Ty::dp(Scale::new(k)), units).unwrap()
    }

    fn sp_operand(k: i16, units: i32) -> Sp {
        sp(k, units).as_sp().unwrap()
    }

    #[test]
    fn values_and_their_types() {
        // sp<B9> holds ±512 at a resolution of 1/32 (semantics 2.1).
        let rate = sp(9, 32);
        assert_eq!(rate.to_string(), "1.0 sp<B9>");
        assert_eq!(Fixed::limit(Ty::sp(Scale::new(9)), false).to_string(), "511.96875 sp<B9>");
        assert_eq!(sp(0, 1).to_string(), "0.00006103515625 sp<B0>");
        assert_eq!(dp(28, -1).to_string(), "-1.0 dp<B28>");
        assert_eq!(sp(16, 3).to_string(), "12.0 sp<B16>");
        assert_eq!(sp(-3, 0).to_string(), "0.0 sp<B-3>");
        assert!(Fixed::from_units(Ty::INT, 16384).is_none());
        assert!(Fixed::from_units(Ty::INT, -16383).is_some());
    }

    #[test]
    fn words_store_plus_zero_and_agreeing_signs() {
        assert_eq!(sp(0, 0).words(), Words::Single(Word::PLUS_ZERO));
        assert_eq!(sp(0, -5).words(), Words::Single(Word::from_i16(-5).unwrap()));
        let Words::Double(words) = dp(0, -(3 << 14) - 2).words() else {
            panic!()
        };
        assert_eq!((words.hi.as_i16(), words.lo.as_i16()), (-3, -2));
        let Words::Double(words) = dp(0, -2).words() else { panic!() };
        assert!(words.hi.is_negative_zero());
        // Mixed-sign words read back as their value: 1 × 2^14 − 1.
        let mixed = DoubleWord {
            hi: Word::from_i16(1).unwrap(),
            lo: Word::from_i16(-1).unwrap(),
        };
        assert_eq!(Fixed::from_double(Scale::new(0), mixed).units(), 16383);
    }

    #[test]
    fn addition_takes_the_larger_scale() {
        // 1.5 at B2 (units of 1/4096) + 2.25 at B4 (units of 1/1024) = 3.75 at B4.
        let sum = Fixed::checked_add(sp(2, 6144), sp(4, 2304)).unwrap();
        assert_eq!(sum, sp(4, 3840));
        // The finer operand truncates toward zero: 3 units at B0 are 0 at B2, and so are -3.
        assert_eq!(Fixed::checked_add(sp(0, 3), sp(2, 0)).unwrap(), sp(2, 0));
        assert_eq!(Fixed::checked_add(sp(0, -3), sp(2, 0)).unwrap(), sp(2, 0));
        assert_eq!(Fixed::checked_add(sp(0, -7), sp(2, 0)).unwrap(), sp(2, -1));
        // sp + dp is a dp, at the larger scale.
        assert_eq!(Fixed::checked_add(sp(3, 1), dp(1, 1)).unwrap(), dp(3, 1 << 14));
        assert_eq!(Fixed::checked_sub(sp(3, 1), dp(1, 4)).unwrap(), dp(3, (1 << 14) - 1));
    }

    #[test]
    fn addition_overflow_saturate_and_wrap() {
        let max = sp(0, 16383);
        assert_eq!(Fixed::checked_add(max, sp(0, 1)), Err(Fault::Overflow));
        assert_eq!(Fixed::checked_sub(sp(0, -16383), sp(0, 1)), Err(Fault::Overflow));
        assert_eq!(Fixed::checked_add(max, sp(0, -1)), Ok(sp(0, 16382)));
        assert_eq!(Fixed::saturating_add(max, sp(0, 5)), max);
        assert_eq!(Fixed::saturating_sub(sp(0, -2), max), sp(0, -16383));
        // Wrapping matches AD then TS: 16383 + 16383 stores 16382 - 0, -16383 - 1 stores -0.
        assert_eq!(Fixed::wrapping_add(max, max), sp(0, 16382));
        assert_eq!(Fixed::wrapping_add(max, sp(0, 1)), sp(0, 0));
        assert_eq!(Fixed::wrapping_sub(sp(0, -16383), sp(0, 1)), sp(0, 0));
        let dmax = dp(0, (1 << 28) - 1);
        assert_eq!(Fixed::checked_add(dmax, sp(-14, 1)), Err(Fault::Overflow));
        assert_eq!(Fixed::wrapping_add(dmax, dp(0, 2)), dp(0, 1));
    }

    #[test]
    fn products_are_double_at_the_summed_scale() {
        // 0.5 × 0.5 = 0.25, at B0.
        let product = Fixed::mul(sp(0, 8192), sp_operand(0, 8192));
        assert_eq!(product, dp(0, 1 << 26));
        // 3 m/s at B9 times 2 s at B14 is 6 m at B23, exactly.
        let product = Fixed::mul(sp(9, 3 * 32), sp_operand(14, 2));
        assert_eq!(product, dp(23, 6 << 5));
        assert_eq!(product.to_string(), "6.0 dp<B23>");
        // The largest product doesn't overflow.
        assert_eq!(Fixed::mul(sp(0, -16383), sp_operand(0, 16383)).units(), -16383 * 16383);
        // D × S truncates toward zero: (2^14 + 1) units × 0.5 = 2^13 units, the half dropped.
        assert_eq!(Fixed::mul(dp(0, (1 << 14) + 1), sp_operand(0, 8192)), dp(0, 1 << 13));
        assert_eq!(Fixed::mul(dp(0, -(1 << 14) - 1), sp_operand(0, 8192)), dp(0, -(1 << 13)));
    }

    #[test]
    fn quotients_take_the_scale_they_are_given() {
        // 1500 m at B14 ÷ 30 m/s at B9 = 50 s, into B7 (±128 s).
        let h = sp(14, 1500);
        let v = sp(9, 30 * 32);
        let q = Fixed::checked_div(h, v, Ty::sp(Scale::new(7))).unwrap();
        assert_eq!(q.to_string(), "50.0 sp<B7>");
        // With no context the scale is B(a−b) = B5: 50 doesn't fit ±32.
        assert_eq!(
            Fixed::checked_div(h, v, Ty::sp(Scale::quotient(Scale::new(14), Scale::new(9)))),
            Err(Fault::Quotient)
        );
        assert_eq!(
            Fixed::saturating_div(h, v, Ty::sp(Scale::new(5))),
            Fixed::limit(Ty::sp(Scale::new(5)), false)
        );
        // Truncation toward zero: 1/3 at B0.
        let third = Fixed::checked_div(sp(0, 1), sp(0, 3), Ty::sp(Scale::new(0))).unwrap();
        assert_eq!(third.units(), 16384 / 3);
        assert_eq!(
            Fixed::checked_div(sp(0, -1), sp(0, 3), Ty::sp(Scale::new(0)))
                .unwrap()
                .units(),
            -(16384 / 3)
        );
        // A dp dividend divides at full length.
        let q = Fixed::checked_div(dp(0, (1 << 14) + 1), sp(0, 16383), Ty::sp(Scale::new(0))).unwrap();
        assert_eq!(q.units(), 1);
        // A tiny quotient is zero, a huge one doesn't fit.
        assert_eq!(Fixed::checked_div(sp(-40, 1), sp(40, 1), Ty::sp(Scale::new(0))), Ok(sp(0, 0)));
        assert_eq!(
            Fixed::checked_div(sp(40, 1), sp(-40, 1), Ty::sp(Scale::new(0))),
            Err(Fault::Quotient)
        );
    }

    #[test]
    fn a_quotient_by_an_sp_into_a_dp_keeps_its_bits() {
        // 73 / 0.5 into dp<B28> is 146, where an sp<B28> (last bit 2^14) would be 0.
        let into = Ty::dp(Scale::new(28));
        assert_eq!(Fixed::checked_div(sp(7, 73 << 7), sp(0, 8192), into), Ok(dp(28, 146)));
        assert_eq!(Fixed::checked_div(sp(7, -73 << 7), sp(0, 8192), into), Ok(dp(28, -146)));
        // Truncated toward zero, at full length: 1/3 at B0 as a dp.
        let third = Fixed::checked_div(sp(0, 1), sp(0, 3), Ty::dp(Scale::new(0))).unwrap();
        assert_eq!(third.units(), (1 << 28) / 3);
        // Too large and by zero saturate to the dp's largest.
        let into = Ty::dp(Scale::new(4));
        assert_eq!(Fixed::checked_div(sp(0, 6144), sp(0, 16), into), Err(Fault::Quotient));
        assert_eq!(Fixed::saturating_div(sp(0, 6144), sp(0, 16), into), Fixed::limit(into, false));
        assert_eq!(Fixed::saturating_div(sp(0, -6144), sp(0, 0), into), Fixed::limit(into, true));
    }

    #[test]
    fn division_by_zero() {
        let zero = sp(3, 0);
        let ty = Ty::sp(Scale::new(2));
        assert_eq!(
            Fixed::checked_div(sp(0, 5), zero, Ty::sp(Scale::new(2))),
            Err(Fault::DivideByZero)
        );
        assert_eq!(
            Fixed::saturating_div(sp(0, -5), zero, Ty::sp(Scale::new(2))),
            Fixed::limit(ty, true)
        );
        assert_eq!(
            Fixed::saturating_div(sp(0, 0), zero, Ty::sp(Scale::new(2))),
            Fixed::limit(ty, false)
        );
        assert_eq!(
            Fixed::checked_div(sp(0, 0), sp(0, 5), Ty::sp(Scale::new(2))),
            Ok(Fixed::zero(ty))
        );
    }

    #[test]
    fn dividing_by_a_dp_is_ddv() {
        let ty = Ty::dp(Scale::new(0));
        // 0.25 / 0.5 at B0: DDV's quotient, near 0.5.
        let q = Fixed::checked_div(dp(0, 1 << 26), dp(0, 1 << 27), Ty::dp(Scale::new(0))).unwrap();
        assert_eq!(q.ty(), ty);
        assert!((q.units() - (1 << 27)).abs() <= interp::DDV_ERROR as i32, "{q}");
        // An sp dividend converts: 3 / 2.0 at B2 is 1.5.
        let q = Fixed::checked_div(sp(14, 3), dp(4, 2 << 24), Ty::dp(Scale::new(2))).unwrap();
        assert!((i64::from(q.units()) - (3 << 25)).abs() <= interp::DDV_ERROR, "{q}");
        // The dividend's bits below B(q + b) are gone before it divides: 1 at B28 is 0 at B14.
        assert_eq!(exact_quotient(dp(-14, 1), dp(14, 1 << 14), Ty::dp(Scale::new(0))), Some(0));
        assert_eq!(
            Fixed::checked_div(dp(-14, 1), dp(14, 1 << 14), Ty::dp(Scale::new(0))),
            Ok(Fixed::zero(ty))
        );
        // A quotient of 1 or more doesn't fit, and saturates with its sign.
        let half = dp(0, 1 << 27);
        assert_eq!(Fixed::checked_div(half, half, Ty::dp(Scale::new(0))), Err(Fault::Quotient));
        assert_eq!(
            Fixed::saturating_div(half, -half, Ty::dp(Scale::new(0))),
            Fixed::limit(ty, true)
        );
        assert_eq!(
            Fixed::saturating_div(dp(3, 1 << 25), half, Ty::dp(Scale::new(0))),
            Fixed::limit(ty, false)
        );
        // By zero, the dividend's sign, + for zero.
        let zero = dp(0, 0);
        assert_eq!(
            Fixed::checked_div(half, zero, Ty::dp(Scale::new(0))),
            Err(Fault::DivideByZero)
        );
        assert_eq!(
            Fixed::saturating_div(-half, zero, Ty::dp(Scale::new(0))),
            Fixed::limit(ty, true)
        );
        assert_eq!(
            Fixed::saturating_div(zero, zero, Ty::dp(Scale::new(0))),
            Fixed::limit(ty, false)
        );
        assert_eq!(Fixed::checked_div(zero, half, Ty::dp(Scale::new(0))), Ok(Fixed::zero(ty)));
    }

    #[test]
    fn ddv_quotients_are_near_the_exact_quotient() {
        // A small LCG: the operands of every size, both signs.
        let mut state: u64 = 0x2545_f491_4f6c_dd1d;
        let mut next = move |bits: u32| {
            state = state.wrapping_mul(6364136223846793005).wrapping_add(1442695040888963407);
            let magnitude = ((state >> 33) & ((1 << 28) - 1)) >> (28 - bits);
            if state & 1 == 0 {
                magnitude as i32
            } else {
                -(magnitude as i32)
            }
        };
        for i in 0..20_000 {
            let (a, b) = (dp(3, next(1 + i % 28)), dp(1, next(1 + (i / 28) % 28)));
            let scale = Scale::new(2);
            let Ok(q) = Fixed::checked_div(a, b, Ty::dp(scale)) else {
                continue;
            };
            let exact = exact_quotient(a, b, Ty::dp(scale)).unwrap();
            assert!(
                (i64::from(q.units()) - exact).abs() <= interp::DDV_ERROR,
                "{a} / {b}: {q}, {exact}"
            );
        }
    }

    #[test]
    fn conversions() {
        let x = sp(3, 1000);
        // Widening keeps the value, but not the bits a larger scale can't hold.
        assert_eq!(x.widen(Ty::sp(Scale::new(5))), sp(5, 250));
        assert_eq!(sp(3, 1001).widen(Ty::sp(Scale::new(5))), sp(5, 250));
        assert_eq!(x.widen(Ty::dp(Scale::new(3))), dp(3, 1000 << 14));
        assert!(!Ty::sp(Scale::new(3)).holds(Ty::dp(Scale::new(3))));
        assert!(!Ty::sp(Scale::new(2)).holds(Ty::sp(Scale::new(3))));
        // Narrowing is checked.
        assert_eq!(x.convert(Ty::sp(Scale::new(0))), Ok(sp(0, 8000)));
        assert_eq!(sp(3, 3000).convert(Ty::sp(Scale::new(0))), Err(Fault::Narrowing));
        assert_eq!(
            sp(3, -3000).saturating_convert(Ty::sp(Scale::new(0))),
            Fixed::limit(Ty::sp(Scale::new(0)), true)
        );
        // dp to sp keeps the upper word, truncating toward zero.
        assert_eq!(dp(0, -(5 << 14) - 7).convert(Ty::sp(Scale::new(0))), Ok(sp(0, -5)));
        // int to a fraction: 3 as sp<B2> is 0.75 of the range.
        assert_eq!(sp(14, 3).convert(Ty::sp(Scale::new(2))), Ok(sp(2, 3 << 12)));
    }

    #[test]
    fn comparisons_are_exact() {
        assert_eq!(Fixed::compare(sp(0, 0), Fixed::zero(Ty::dp(Scale::new(5)))), Ordering::Equal);
        assert_eq!(Fixed::compare(sp(2, 1), sp(0, 4)), Ordering::Equal);
        assert_eq!(Fixed::compare(sp(2, 1), sp(0, 5)), Ordering::Less);
        assert_eq!(Fixed::compare(dp(-6, 1), sp(-6, 0)), Ordering::Greater);
        assert_eq!(Fixed::compare(sp(28, -1), dp(-14, -1)), Ordering::Less);
        assert_eq!(Fixed::compare(sp(2, 1), sp(0, 8)), Ordering::Less);
        assert_eq!(Fixed::compare(sp(0, -1), sp(0, 1)), Ordering::Less);
        assert_eq!(Fixed::compare(sp(200, -1), sp(-200, -16383)), Ordering::Less);
        assert_eq!(Fixed::compare(sp(-200, 1), dp(200, 1)), Ordering::Less);
    }

    /// Against f64, which holds every value here exactly (31 significant bits).
    #[test]
    fn comparisons_agree_with_the_exact_values() {
        let value = |x: Fixed| {
            let (numerator, exponent) = x.exact();
            f64::from(numerator) * 2f64.powi(exponent)
        };
        let units = [0, 1, -1, 3, -5, 4096, -4097, 16383, -16383];
        for sa in -20..=20 {
            for sb in [-20, -3, 0, 1, 2, 14, 20] {
                for &ua in &units {
                    for &ub in &units {
                        for (a, b) in [(sp(sa, ua), sp(sb, ub)), (dp(sa, ua << 14), sp(sb, ub))] {
                            let expected = value(a).partial_cmp(&value(b)).unwrap();
                            assert_eq!(Fixed::compare(a, b), expected, "{a} vs {b}");
                        }
                    }
                }
            }
        }
    }

    #[test]
    fn negation_and_abs_are_exact() {
        assert_eq!(sp(0, 16383).neg(), sp(0, -16383));
        assert_eq!(dp(0, -9).abs(), dp(0, 9));
        assert_eq!(sp(0, 0).neg().words(), Words::Single(Word::PLUS_ZERO));
    }

    /// Algebraic properties over a grid of operands, against plain integer arithmetic.
    #[test]
    fn addition_is_the_exact_sum_when_scales_agree() {
        for a in (-16383..=16383).step_by(127) {
            for b in (-16383..=16383).step_by(131) {
                let sum = a + b;
                let checked = Fixed::checked_add(sp(0, a), sp(0, b));
                if sum.abs() <= 16383 {
                    assert_eq!(checked, Ok(sp(0, sum)));
                } else {
                    assert_eq!(checked, Err(Fault::Overflow));
                }
                assert_eq!(Fixed::checked_add(sp(0, a), sp(0, b)), Fixed::checked_add(sp(0, b), sp(0, a)));
                assert_eq!(
                    Fixed::checked_sub(sp(0, a), sp(0, b)),
                    Fixed::checked_add(sp(0, a), sp(0, -b))
                );
            }
        }
    }

    #[test]
    fn division_inverts_multiplication() {
        for a in (-16383..=16383).step_by(257) {
            for b in (1..=16383).step_by(263) {
                // (a × b) / b at the scale of a gives back a.
                let product = Fixed::mul(sp(0, a), sp_operand(0, b));
                assert_eq!(Fixed::checked_div(product, sp(0, b), Ty::sp(Scale::new(0))), Ok(sp(0, a)));
                assert_eq!(Fixed::checked_div(product, sp(0, -b), Ty::sp(Scale::new(0))), Ok(sp(0, -a)));
            }
        }
    }
}
