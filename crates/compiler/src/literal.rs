//! Number literals: an exact decimal, given the value of a fixed-point type (semantics 2.3). A
//! literal with a unit converts exactly to another unit of its dimension first, so `2s` in a `cs`
//! context is 200 cs. A literal the type can't hold exactly is an error unless it's written with
//! a `~`, which rounds it to the nearest value.

use std::fmt;

use agc::arith::{Fixed, Precision, Scale, Ty, fixed::decimal};
use syntax::{Code, Diagnostic, Diagnostics, ErrorReported, Span, ast::Decimal};

use crate::{
    types::{MAX_SCALE, Num, exact},
    units::{Factor, Unit, reduce},
};

/// A number literal as it's written, with the minus in front of it if there is one, and its unit:
/// `3`, `-0.25`, `1_200.0m`, `~0.1m/s`. It has no type until `typeck` gives it one from where
/// it's used.
#[derive(Debug, Clone, Copy, PartialEq, Eq)]
pub struct Literal {
    pub value: Decimal,
    pub negative: bool,
    pub unit: Unit,
    /// Written with a `~`: rounding it to its type is accepted.
    pub approx: bool,
}

impl fmt::Display for Literal {
    fn fmt(&self, f: &mut fmt::Formatter<'_>) -> fmt::Result {
        let sign = if self.negative { "-" } else { "" };
        let tilde = if self.approx { "~" } else { "" };
        write!(f, "{sign}{tilde}{}{}", self.value, self.unit)
    }
}

/// `literal` as a value of `num`, or the error that it doesn't fit or isn't exact. `num`'s unit is
/// the literal's or another of its dimension, which it's converted to exactly. A literal with a
/// `~` is rounded to the nearest value instead, with a warning if it didn't need to be. `span`
/// covers the minus and the `~`.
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
    let exact_value = is_exact(numerator, denominator, ty);
    let shown = |v: Fixed| format!("{}{}", exact(v), num.unit);
    if exact_value && literal.approx {
        diagnostics.warn(
            Diagnostic::warning(
                Code::UnneededTilde,
                format!("`{literal}` is exact as an `{num}`"),
                span,
                "`~` not needed",
            )
            .with_help(format!(
                "write `{}`",
                Literal {
                    approx: false,
                    ..literal
                }
            )),
        );
    } else if !exact_value && !literal.approx {
        // The value on the literal's other side, if the type (and its range) holds it: one unit
        // nearer zero if it rounded away from zero, one further otherwise.
        let away = if literal.negative { -1 } else { 1 };
        let step = if rounds_up(numerator, denominator, ty) { -away } else { away };
        let other = Fixed::from_units(ty, value.units() + step).filter(|&v| num.contains(v));
        let nearest = match other {
            Some(other) => {
                let (lo, hi) = if Fixed::compare(other, value).is_lt() {
                    (other, value)
                } else {
                    (value, other)
                };
                format!("the nearest values are {} and {}", shown(lo), shown(hi))
            }
            None => format!("the nearest value is {}", shown(value)),
        };
        let mut d = Diagnostic::error(
            Code::InexactLiteral,
            format!("`{literal}` isn't exact as an `{num}`: {nearest}"),
            span,
            "not exact",
        );
        if let Some(converted) = converted {
            d = d.with_note(converted);
        }
        let approx = Literal { approx: true, ..literal };
        return Err(diagnostics.emit(d.with_help(format!(
            "write `{approx}` to accept {}, or use a type with a finer scale",
            shown(value)
        ))));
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
    let units = units(numerator, denominator, shift_to_units(ty))?.rounded();
    let units = i32::try_from(units).ok()?;
    Fixed::from_units(ty, if negative { -units } else { units })
}

/// Whether `numerator / denominator` is a value of `ty`'s units.
fn is_exact(numerator: u128, denominator: u128, ty: Ty) -> bool {
    units(numerator, denominator, shift_to_units(ty)).is_some_and(|u| u.exact)
}

/// Whether `numerator / denominator` rounds up, away from zero, to a value of `ty`.
fn rounds_up(numerator: u128, denominator: u128, ty: Ty) -> bool {
    units(numerator, denominator, shift_to_units(ty)).is_some_and(|u| u.up)
}

/// The `sp` with the smallest scale that `value` fits, which a literal gets in `*` and `/` when
/// nothing else gives it a type: `sp<B0>` for zero. `None` if no scale within
/// [`MAX_SCALE`](crate::types::MAX_SCALE) holds it.
#[must_use]
pub fn smallest_sp(value: Decimal) -> Option<Ty> {
    smallest_sp_ratio(value.digits, 10u128.pow(value.frac_digits))
}

/// `numerator / denominator` rounded to the `sp` with the smallest scale that holds it: the
/// finest one-word constant for it, which a conversion between units multiplies by.
#[must_use]
pub fn nearest_sp(numerator: u128, denominator: u128) -> Option<Fixed> {
    round_ratio(numerator, denominator, false, smallest_sp_ratio(numerator, denominator)?)
}

fn smallest_sp_ratio(numerator: u128, denominator: u128) -> Option<Ty> {
    let fits = |k: i16| round_ratio(numerator, denominator, false, Ty::sp(Scale::new(k))).is_some();
    if numerator == 0 {
        return Some(Ty::sp(Scale::new(0)));
    }
    // An estimate from the logarithm, then exact steps either way.
    let exact = numerator as f64 / denominator as f64;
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

/// A non-negative value in units, as [`units`] works it out.
#[derive(Debug, Clone, Copy)]
struct Units {
    /// The whole number of units below it.
    floor: u128,
    /// Whether it is `floor` exactly.
    exact: bool,
    /// Whether it rounds up to `floor + 1`: its fraction is at least a half.
    up: bool,
}

impl Units {
    /// The nearest whole number, halves up.
    fn rounded(self) -> u128 {
        self.floor + u128::from(self.up)
    }
}

/// `numerator / denominator × 2^shift` in units. `None` if it rounds to at least
/// [`TOO_MANY_UNITS`]. `denominator` is below 2^127.
fn units(numerator: u128, denominator: u128, shift: i32) -> Option<Units> {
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
        Units {
            floor: units,
            exact: remainder == 0,
            up: remainder * 2 >= denominator,
        }
    } else {
        // Dividing by 2^t: the whole part shifted, rounded up when the bit just below the
        // point is set. The fraction below that can't reach the next half.
        let t = shift.unsigned_abs();
        let shifted = whole.checked_shr(t).unwrap_or(0);
        let half = whole.checked_shr(t - 1).unwrap_or(0) & 1;
        let below = if t >= 128 { whole } else { whole & ((1 << t) - 1) };
        Units {
            floor: shifted,
            exact: remainder == 0 && below == 0,
            up: half == 1,
        }
    };
    (units.rounded() < TOO_MANY_UNITS).then_some(units)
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
    fn a_factor_is_the_finest_sp_that_holds_it() {
        let nearest = |n, d| nearest_sp(n, d).map(|f| (f.ty().scale.exponent(), f.units()));
        // 1/100 at B-6: 10485.76 units, rounded up.
        assert_eq!(nearest(1, 100), Some((-6, 10486)));
        // 100 at B7 is exact: 12800 units.
        assert_eq!(nearest(100, 1), Some((7, 12800)));
        assert_eq!(nearest(1, 2), Some((0, 8192)));
    }

    /// `text` (with a `~` in front if it has one), in `from`, typed as a `ty` in `to`: its units,
    /// or the code of what it reported.
    fn converted(text: &str, from: &str, to: &str, ty: Ty) -> Result<i32, &'static str> {
        let unit = |name| crate::units::Unit::term(name).unwrap();
        let (approx, text) = match text.strip_prefix('~') {
            Some(text) => (true, text),
            None => (false, text),
        };
        let literal = Literal {
            value: decimal(text),
            negative: false,
            unit: unit(from),
            approx,
        };
        typed_units(literal, Num::new(ty, unit(to)))
    }

    fn typed_units(literal: Literal, num: Num) -> Result<i32, &'static str> {
        let mut diagnostics = Diagnostics::new();
        let span = Span::new(<syntax::FileId as syntax::index::Idx>::new(0), 0, 0);
        let value = typed(literal, num, span, &mut diagnostics);
        match (&*diagnostics, value) {
            ([], Ok(value)) => Ok(value.units()),
            ([d], _) => Err(d.code.as_str()),
            (list, value) => panic!("{list:?} and {value:?}"),
        }
    }

    fn plain(text: &str, ty: Ty) -> Result<i32, &'static str> {
        converted(text, "m", "m", ty)
    }

    #[test]
    fn literals_convert_exactly_to_their_place_s_unit() {
        // 2 s is 200 cs, and 1.5 ft is 0.4572 m, which an sp<B0> can only round.
        assert_eq!(converted("2", "s", "cs", Ty::INT), Ok(200));
        assert_eq!(converted("1.5", "ft", "m", sp(0)), Err("E0209"));
        assert_eq!(
            converted("~1.5", "ft", "m", sp(0)),
            Ok(round(decimal("0.4572"), false, sp(0)).unwrap().units())
        );
        // 15 ms is 1.5 cs, which an int can't hold: `~` rounds it to 2.
        assert_eq!(converted("15", "ms", "cs", Ty::INT), Err("E0209"));
        assert_eq!(converted("~15", "ms", "cs", Ty::INT), Ok(2));
        // 90 deg is a quarter revolution exactly, and 1 rev is 2π rad.
        assert_eq!(converted("90", "deg", "rev", sp(0)), Ok(1 << 12));
        assert_eq!(converted("~90", "deg", "rev", sp(0)), Err("W0003"));
        assert_eq!(
            converted("~1", "rev", "rad", sp(3)),
            Ok(round(decimal("6.283185307179586"), false, sp(3)).unwrap().units())
        );
        // 200 s is 20000 cs, beyond an int, with or without a `~`.
        assert_eq!(converted("200", "s", "cs", Ty::INT), Err("E0208"));
        assert_eq!(converted("~200", "s", "cs", Ty::INT), Err("E0208"));
    }

    #[test]
    fn only_exact_literals_need_no_tilde() {
        assert_eq!(plain("0.5", sp(0)), Ok(1 << 13));
        assert_eq!(plain("0.09375", sp(9)), Ok(3));
        assert_eq!(plain("0.1", sp(9)), Err("E0209"));
        assert_eq!(plain("~0.1", sp(9)), Ok(3));
        assert_eq!(plain("~0.09375", sp(9)), Err("W0003"));
        // A large scale's step is more than 1: 48 is 3 units at B18, 40 is 2.5.
        assert_eq!(plain("48", sp(18)), Ok(3));
        assert_eq!(plain("40", sp(18)), Err("E0209"));
        assert_eq!(plain("~40", sp(18)), Ok(3));
        // Below the smallest step.
        assert_eq!(plain("7", sp(200)), Err("E0209"));
        assert_eq!(plain("~7", sp(200)), Ok(0));
        assert_eq!(plain("2.5", Ty::INT), Err("E0209"));
        assert_eq!(plain("~0", Ty::INT), Err("W0003"));
    }

    /// The message of the one diagnostic typing `text` as `ty` reports.
    fn message(text: &str, negative: bool, ty: Ty) -> String {
        let literal = Literal {
            value: decimal(text),
            negative,
            unit: Unit::NONE,
            approx: false,
        };
        let mut diagnostics = Diagnostics::new();
        let span = Span::new(<syntax::FileId as syntax::index::Idx>::new(0), 0, 0);
        let _ = typed(literal, Num::plain(ty), span, &mut diagnostics);
        let [d] = &*diagnostics else { panic!("{diagnostics:?}") };
        format!("{} / {}", d.message, d.help.as_deref().unwrap_or(""))
    }

    #[test]
    fn an_inexact_literal_names_the_values_either_side() {
        assert_eq!(
            message("0.1", false, sp(9)),
            "`0.1` isn't exact as an `sp<B9>`: the nearest values are 0.09375 and 0.125 / \
             write `~0.1` to accept 0.09375, or use a type with a finer scale"
        );
        // Negative, rounding away from zero.
        assert_eq!(
            message("0.12", true, sp(9)),
            "`-0.12` isn't exact as an `sp<B9>`: the nearest values are -0.125 and -0.09375 / \
             write `-~0.12` to accept -0.125, or use a type with a finer scale"
        );
        // 511.98 rounds down: 512 is beyond an sp<B9>.
        assert_eq!(
            message("511.98", false, sp(9)),
            "`511.98` isn't exact as an `sp<B9>`: the nearest value is 511.96875 / \
             write `~511.98` to accept 511.96875, or use a type with a finer scale"
        );
    }
}
