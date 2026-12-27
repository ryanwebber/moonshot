//! Number literals: an exact decimal, rounded to the nearest value of a fixed-point type
//! (semantics 2.3). A literal with a unit converts exactly to another unit of its dimension
//! first, so `2s` in a `cs` context is 200 cs.

use std::fmt;

use agc::arith::{Fixed, Precision, Scale, Ty, fixed::decimal};
use syntax::{Code, Diagnostic, Diagnostics, ErrorReported, Span, ast::Decimal};

use crate::{
    types::{MAX_SCALE, Num, exact},
    units::{Factor, Unit, reduce},
};

/// A number literal as it's written, with the minus in front of it if there is one, and its unit:
/// `3`, `-0.25`, `1_200.0m`. It has no type until `typeck` gives it one from where it's used.
#[derive(Debug, Clone, Copy, PartialEq, Eq)]
pub struct Literal {
    pub value: Decimal,
    pub negative: bool,
    pub unit: Unit,
}

impl fmt::Display for Literal {
    fn fmt(&self, f: &mut fmt::Formatter<'_>) -> fmt::Result {
        let sign = if self.negative { "-" } else { "" };
        write!(f, "{sign}{}{}", self.value, self.unit)
    }
}

/// `literal` as a value of `num`, or the error that it doesn't fit. `num`'s unit is the literal's
/// or another of its dimension, which it's converted to exactly. Warns when rounding moves it by
/// more than 0.1%. `span` covers the minus.
pub fn typed(literal: Literal, num: Num, span: Span, diagnostics: &mut Diagnostics) -> Result<Fixed, ErrorReported> {
    let ty = num.repr;
    let factor = literal
        .unit
        .factor_to(num.unit)
        .expect("typeck gives a literal a unit of its dimension");
    let converted = (!factor.is_one()).then(|| converted(literal, factor, num.unit));
    let ratio = factor.ratio().and_then(|r| scaled(literal.value, r));
    let Some((numerator, denominator)) = ratio else {
        return Err(diagnostics.emit(
            Diagnostic::error(
                Code::Unsupported,
                format!("`{literal}` has too many digits to convert to `{}`", num.unit),
                span,
                "too many digits",
            )
            .with_help("write it in the unit it's used in"),
        ));
    };
    let Some(value) = round_ratio(numerator, denominator, literal.negative, ty) else {
        let range = if ty == Ty::INT {
            format!("`{num}` holds {} to {}", -agc::Word::MAX_MAGNITUDE, agc::Word::MAX_MAGNITUDE)
        } else {
            let limit = decimal(1, i32::from(ty.scale.exponent()));
            format!("`{num}` holds values strictly between -{limit} and {limit}")
        };
        let mut d = Diagnostic::error(
            Code::LiteralOutOfRange,
            format!("`{literal}` doesn't fit in `{num}`"),
            span,
            if literal.negative { "too negative" } else { "too large" },
        );
        if let Some(converted) = converted {
            d = d.with_note(converted);
        }
        return Err(diagnostics.emit(d.with_note(range)));
    };
    if !num.contains(value) {
        let (lo, hi) = num.bounds();
        let too_large = Fixed::compare(value, hi).is_gt();
        return Err(diagnostics.emit(
            Diagnostic::error(
                Code::LiteralOutOfRange,
                format!("`{literal}` is outside `{num}`"),
                span,
                if too_large { "too large" } else { "too negative" },
            )
            .with_note(format!("`{num}` holds {} to {}", exact(lo), exact(hi))),
        ));
    }
    let error = relative_error(numerator, denominator, value);
    if error > 0.001 {
        let (units, exponent) = value.exact();
        diagnostics.warn(
            Diagnostic::warning(
                Code::LiteralRounded,
                format!("`{literal}` is {}{} as an `{num}`", decimal(units, exponent), num.unit),
                span,
                format!("rounded by {:.1}%", error * 100.0),
            )
            .with_help("a smaller scale has finer steps"),
        );
    }
    Ok(value)
}

/// What a note says a converted literal is: "`2s` is 200cs".
fn converted(literal: Literal, factor: Factor, to: Unit) -> String {
    let exact = literal.value.digits as f64 / 10f64.powi(literal.value.frac_digits as i32);
    let (num, den) = factor.ratio().unwrap_or((0, 1));
    let sign = if literal.negative { "-" } else { "" };
    format!("`{literal}` is {sign}{}{to}", exact * num as f64 / den as f64)
}

/// `value × num / den` as a fraction, or `None` if it doesn't fit a `u128` with room to divide.
fn scaled(value: Decimal, (num, den): (u128, u128)) -> Option<(u128, u128)> {
    // A literal has at most 38 digits, so 10^frac_digits fits.
    let (digits, den) = reduce(value.digits, den);
    let (num, ten) = reduce(num, 10u128.pow(value.frac_digits));
    let (numerator, denominator) = (digits.checked_mul(num)?, ten.checked_mul(den)?);
    // Long division doubles the remainder, which is below the denominator.
    (denominator < 1 << 126).then_some((numerator, denominator))
}

/// `value`, negated if `negative`, rounded to the nearest value of `ty`, halves away from zero.
/// `None` if it doesn't fit.
#[must_use]
pub fn round(value: Decimal, negative: bool, ty: Ty) -> Option<Fixed> {
    round_ratio(value.digits, 10u128.pow(value.frac_digits), negative, ty)
}

/// `numerator / denominator`, negated if `negative`, rounded as [`round`] does.
fn round_ratio(numerator: u128, denominator: u128, negative: bool, ty: Ty) -> Option<Fixed> {
    let units = units(numerator, denominator, shift_to_units(ty))?;
    let units = i32::try_from(units).ok()?;
    Fixed::from_units(ty, if negative { -units } else { units })
}

/// How far the rounded value is from the exact one, `numerator / denominator`, as a fraction of
/// the exact one: 0 for an exact literal, 1 for one that rounds to zero.
fn relative_error(numerator: u128, denominator: u128, rounded: Fixed) -> f64 {
    let exact = numerator as f64 / denominator as f64;
    if exact == 0.0 {
        return 0.0;
    }
    let (units, exponent) = rounded.exact();
    let rounded = f64::from(units.unsigned_abs()) * 2f64.powi(exponent);
    (rounded - exact).abs() / exact
}

/// The `sp` with the smallest scale that `value` fits, which a literal gets in `*` and `/` when
/// nothing else gives it a type: `sp<B0>` for zero. `None` if no scale within
/// [`MAX_SCALE`](crate::types::MAX_SCALE) holds it.
#[must_use]
pub fn smallest_sp(value: Decimal) -> Option<Ty> {
    let fits = |k: i16| round(value, false, Ty::sp(Scale::new(k))).is_some();
    if value.digits == 0 {
        return Some(Ty::sp(Scale::new(0)));
    }
    // An estimate from the logarithm, then exact steps either way.
    let exact = value.digits as f64 / 10f64.powi(value.frac_digits as i32);
    let mut k = (exact.log2().floor() as i16).saturating_add(1).clamp(-MAX_SCALE, MAX_SCALE);
    while k > -MAX_SCALE && fits(k - 1) {
        k -= 1;
    }
    while !fits(k) {
        if k == MAX_SCALE {
            return None;
        }
        k += 1;
    }
    Some(Ty::sp(Scale::new(k)))
}

/// The power of two that turns a value of `ty` into units: 14 − k or 28 − k.
fn shift_to_units(ty: Ty) -> i32 {
    let fraction = match ty.precision {
        Precision::Single => 14,
        Precision::Double => 28,
    };
    fraction - i32::from(ty.scale.exponent())
}

/// Larger than any type's units, so rounding can stop once it gets here.
const TOO_MANY_UNITS: u128 = 1 << 40;

/// `numerator / denominator × 2^shift`, rounded to the nearest whole number, halves up. `None` if
/// it is at least [`TOO_MANY_UNITS`]. `denominator` is below 2^127.
fn units(numerator: u128, denominator: u128, shift: i32) -> Option<u128> {
    let (whole, mut remainder) = (numerator / denominator, numerator % denominator);
    let units = if shift >= 0 {
        // Long division, a bit at a time: each step doubles the whole part and brings in the
        // next bit of the fraction. `remainder` stays below `denominator`, under 2^127.
        let mut units = whole;
        for _ in 0..shift {
            if units >= TOO_MANY_UNITS {
                return None;
            }
            remainder *= 2;
            units = units * 2 + u128::from(remainder >= denominator);
            if remainder >= denominator {
                remainder -= denominator;
            }
        }
        units + u128::from(remainder * 2 >= denominator)
    } else {
        // Dividing by 2^t: the whole part shifted, rounded up when the bit just below the
        // point is set. The fraction below that can't reach the next half.
        let t = shift.unsigned_abs();
        let shifted = whole.checked_shr(t).unwrap_or(0);
        let half = whole.checked_shr(t - 1).unwrap_or(0) & 1;
        shifted + half
    };
    (units < TOO_MANY_UNITS).then_some(units)
}

#[cfg(test)]
mod tests {
    use super::*;

    fn decimal(text: &str) -> Decimal {
        let (whole, frac) = text.split_once('.').unwrap_or((text, ""));
        Decimal {
            digits: format!("{whole}{frac}").parse().unwrap(),
            frac_digits: frac.len() as u32,
        }
    }

    fn sp(k: i16) -> Ty {
        Ty::sp(Scale::new(k))
    }

    fn units(text: &str, ty: Ty) -> Option<i32> {
        round(decimal(text), false, ty).map(Fixed::units)
    }

    #[test]
    fn exact_values_round_to_themselves() {
        assert_eq!(units("1.5", sp(2)), Some(3 << 11));
        assert_eq!(units("3", Ty::INT), Some(3));
        assert_eq!(units("0.25", sp(-1)), Some(1 << 13));
        assert_eq!(units("16383", Ty::INT), Some(16383));
        assert_eq!(units("1.5", Ty::dp(Scale::new(2))), Some(3 << 25));
    }

    #[test]
    fn rounding_is_to_nearest_halves_away_from_zero() {
        // 0.3 at B9 is 0.3 × 32 = 9.6 units.
        assert_eq!(units("0.3", sp(9)), Some(10));
        // 2.5 units, and 3.5.
        assert_eq!(units("2.5", sp(14)), Some(3));
        assert_eq!(units("3.5", sp(14)), Some(4));
        assert_eq!(round(decimal("2.5"), true, Ty::INT).map(Fixed::units), Some(-3));
        // Large scales divide: 48 at B18 is 3 units, 40 is 2.5 and 39 is 2.4375.
        assert_eq!(units("48", sp(18)), Some(3));
        assert_eq!(units("40", sp(18)), Some(3));
        assert_eq!(units("39", sp(18)), Some(2));
        assert_eq!(units("7", sp(200)), Some(0));
    }

    #[test]
    fn values_that_dont_fit_are_rejected() {
        assert_eq!(units("8.0", sp(3)), None);
        assert_eq!(units("16384", Ty::INT), None);
        // Rounds up to 2^14 units.
        assert_eq!(units("7.9999", sp(3)), None);
        assert_eq!(units("99999999999999999999999999999999999999", sp(-900)), None);
    }

    #[test]
    fn the_smallest_sp_holds_the_value() {
        let smallest = |text: &str| smallest_sp(decimal(text)).map(|t| t.scale.exponent());
        assert_eq!(smallest("0"), Some(0));
        assert_eq!(smallest("0.5"), Some(0));
        assert_eq!(smallest("0.3"), Some(-1));
        assert_eq!(smallest("3.0"), Some(2));
        assert_eq!(smallest("4"), Some(3));
        assert_eq!(smallest("1"), Some(1));
        // Rounds up to 1 at B0, so needs B1.
        assert_eq!(smallest("0.99999"), Some(1));
    }

    #[test]
    fn the_error_is_relative() {
        let rounded = round(decimal("0.3"), false, sp(9)).unwrap();
        assert!((relative_error(3, 10, rounded) - 0.3125 / 0.3 + 1.0).abs() < 1e-12);
        assert_eq!(relative_error(15, 10, round(decimal("1.5"), false, sp(2)).unwrap()), 0.0);
    }

    fn converted(text: &str, from: &str, to: &str, ty: Ty) -> Result<i32, String> {
        let unit = |name| crate::units::Unit::term(name).unwrap();
        let literal = Literal {
            value: decimal(text),
            negative: false,
            unit: unit(from),
        };
        let num = Num::new(ty, unit(to));
        let mut diagnostics = Diagnostics::new();
        let span = Span::new(<syntax::FileId as syntax::index::Idx>::new(0), 0, 0);
        let value = typed(literal, num, span, &mut diagnostics).map_err(|_| "error".to_string())?;
        if !diagnostics.is_empty() {
            return Err("warned".to_string());
        }
        Ok(value.units())
    }

    #[test]
    fn literals_convert_exactly_to_their_place_s_unit() {
        // 2 s is 200 cs, and 1.5 ft is 0.4572 m.
        assert_eq!(converted("2", "s", "cs", Ty::INT), Ok(200));
        assert_eq!(
            converted("1.5", "ft", "m", sp(0)),
            round(decimal("0.4572"), false, sp(0))
                .map(Fixed::units)
                .ok_or_else(String::new)
        );
        // 15 ms is 1.5 cs, 2 at B14: rounding by a third warns.
        assert_eq!(converted("15", "ms", "cs", Ty::INT), Err("warned".to_string()));
        // 90 deg is a quarter revolution exactly, and 1 rev is 2π rad.
        assert_eq!(converted("90", "deg", "rev", sp(0)), Ok(1 << 12));
        assert_eq!(
            converted("1", "rev", "rad", sp(3)),
            round(decimal("6.283185307179586"), false, sp(3))
                .map(Fixed::units)
                .ok_or_else(String::new)
        );
        // 200 s is 20000 cs, beyond an int.
        assert_eq!(converted("200", "s", "cs", Ty::INT), Err("error".to_string()));
    }
}
