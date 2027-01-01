//! Units of measure (semantics 2.2): a compile-time fact about a number, which generates no code.
//!
//! A [`Unit`] is a power of each named unit, so `m/s2` is m¹·s⁻² and `kg*m/s2` (what `N` names)
//! is kg¹·m¹·s⁻². It's a small `Copy` array, compared as a whole: `+`, `-`, comparisons and
//! implicit conversions need the same unit exactly, and `*` and `/` add and subtract powers.
//! Units of one dimension, such as `m` and `ft`, are different units: their [`Dims`] (powers of
//! length, time and mass) are the same, and converting between them multiplies by a [`Factor`].
//! Angles are dimensionless but keep their names, so `deg` and `rev` are different units too.
//!
//! Architecture 5.3 sketches a unit as dimensions plus a named unit. One vector over the named
//! units says the same, makes `m*ft` representable (it only fails where it meets `m2`), and needs
//! no table of which combinations have names.

use std::{
    fmt,
    ops::{Div, Mul},
};

/// The named units, in the order [`Unit`] stores their powers and prints them.
#[derive(Debug, Clone, Copy, PartialEq, Eq, Hash)]
pub enum Base {
    M,
    Ft,
    Nmi,
    Cs,
    Ms,
    S,
    Mct,
    Kg,
    Rev,
    Rad,
    Deg,
}

const BASES: [Base; 11] = [
    Base::M,
    Base::Ft,
    Base::Nmi,
    Base::Cs,
    Base::Ms,
    Base::S,
    Base::Mct,
    Base::Kg,
    Base::Rev,
    Base::Rad,
    Base::Deg,
];

impl Base {
    #[must_use]
    pub fn name(self) -> &'static str {
        match self {
            Base::M => "m",
            Base::Ft => "ft",
            Base::Nmi => "nmi",
            Base::Cs => "cs",
            Base::Ms => "ms",
            Base::S => "s",
            Base::Mct => "mct",
            Base::Kg => "kg",
            Base::Rev => "rev",
            Base::Rad => "rad",
            Base::Deg => "deg",
        }
    }

    fn index(self) -> usize {
        self as usize
    }

    /// What it measures.
    fn dims(self) -> Dims {
        match self {
            Base::M | Base::Ft | Base::Nmi => Dims::LENGTH,
            Base::Cs | Base::Ms | Base::S | Base::Mct => Dims::TIME,
            Base::Kg => Dims::MASS,
            Base::Rev | Base::Rad | Base::Deg => Dims::NONE,
        }
    }

    /// Its size in the dimension's coherent unit (m, s, kg or rad).
    fn factor(self) -> Factor {
        let ratio = |num, den| Factor { num, den, pi: 0 };
        match self {
            Base::M | Base::S | Base::Kg | Base::Rad => Factor::ONE,
            Base::Ft => ratio(381, 1250),
            Base::Nmi => ratio(1852, 1),
            Base::Cs => ratio(1, 100),
            Base::Ms => ratio(1, 1000),
            // A memory cycle is 11.71875 µs: 12/1.024 MHz.
            Base::Mct => ratio(3, 256_000),
            Base::Rev => Factor { num: 2, den: 1, pi: 1 },
            Base::Deg => Factor { num: 1, den: 180, pi: 1 },
        }
    }

    fn named(name: &str) -> Option<Base> {
        BASES.into_iter().find(|b| b.name() == name)
    }
}

/// A unit: the power of each named unit. [`Unit::NONE`] is a plain number's.
#[derive(Debug, Clone, Copy, PartialEq, Eq, Hash, Default)]
pub struct Unit([i8; BASES.len()]);

/// The largest power a unit may have of any named unit, written or computed, either way. Real
/// quantities stay within cubes; the limit keeps products far from overflowing.
pub const MAX_POWER: i8 = 9;

impl Unit {
    pub const NONE: Unit = Unit([0; BASES.len()]);

    #[must_use]
    pub fn base(base: Base) -> Unit {
        let mut powers = [0; BASES.len()];
        powers[base.index()] = 1;
        Unit(powers)
    }

    #[must_use]
    pub fn is_none(self) -> bool {
        self == Unit::NONE
    }

    /// `self` to the power `n`, or `None` if a power goes beyond [`MAX_POWER`].
    #[must_use]
    pub fn pow(self, n: i8) -> Option<Unit> {
        self.zip(Unit::NONE, |a, _| a.checked_mul(n))
    }

    /// What it measures. Angles are dimensionless, so `rad/s` measures what `Hz` does.
    #[must_use]
    pub fn dims(self) -> Dims {
        let mut dims = Dims::NONE;
        for base in BASES {
            let power = i16::from(self.0[base.index()]);
            let d = base.dims();
            dims.0[0] += d.0[0] * power;
            dims.0[1] += d.0[1] * power;
            dims.0[2] += d.0[2] * power;
        }
        dims
    }

    /// What a value in `self` is multiplied by to be in `to`, which must measure the same thing.
    /// `None` if they don't, or if the factor is too large to hold exactly.
    #[must_use]
    pub fn factor_to(self, to: Unit) -> Option<Factor> {
        if self.dims() != to.dims() {
            return None;
        }
        let mut factor = Factor::ONE;
        for base in BASES {
            let power = self.0[base.index()] - to.0[base.index()];
            factor = factor.times(base.factor().pow(power)?)?;
        }
        Some(factor)
    }

    /// Each power `f(a, b)` of `self`'s and `other`'s, or `None` if one is beyond [`MAX_POWER`].
    fn zip(self, other: Unit, f: impl Fn(i8, i8) -> Option<i8>) -> Option<Unit> {
        let mut powers = [0; BASES.len()];
        for (i, p) in powers.iter_mut().enumerate() {
            *p = f(self.0[i], other.0[i]).filter(|p| p.abs() <= MAX_POWER)?;
        }
        Some(Unit(powers))
    }

    /// The unit `text` names with its power, as one term of a written unit: `m`, `s2`, `N`, or
    /// `1`, which is [`Unit::NONE`]. `N` and `Hz` are names for `kg*m/s2` and `1/s`.
    pub fn term(text: &str) -> Result<Unit, UnitError> {
        if text == "1" {
            return Ok(Unit::NONE);
        }
        let name = text.trim_end_matches(|c: char| c.is_ascii_digit());
        let digits = &text[name.len()..];
        let power = if digits.is_empty() {
            1
        } else {
            match digits.parse::<i8>() {
                Ok(p) if (2..=MAX_POWER).contains(&p) && !digits.starts_with('0') => p,
                _ => return Err(UnitError::BadPower),
            }
        };
        let unit = match name {
            "N" => Unit::base(Base::Kg) * Unit::base(Base::M) / Unit::base(Base::S).pow(2).expect("s² is in range"),
            "Hz" => Unit::NONE / Unit::base(Base::S),
            _ => Some(Unit::base(Base::named(name).ok_or(UnitError::Unknown)?)),
        };
        unit.expect("the named units are in range")
            .pow(power)
            .ok_or(UnitError::TooLarge)
    }

    /// A whole unit as a type writes it and [`Unit`]'s `Display` prints it, `*` and `/` read
    /// left to right: `m/s2`, `kg*m/s2`. The empty text is [`Unit::NONE`]. Tools that read a
    /// report's units (the scenario generator) use it.
    pub fn parse(text: &str) -> Result<Unit, UnitError> {
        let mut unit = Unit::NONE;
        if text.is_empty() {
            return Ok(unit);
        }
        let mut op = '*';
        let mut rest = text;
        loop {
            let end = rest.find(['*', '/']).unwrap_or(rest.len());
            let term = Unit::term(&rest[..end])?;
            unit = if op == '*' { unit * term } else { unit / term }.ok_or(UnitError::TooLarge)?;
            if end == rest.len() {
                return Ok(unit);
            }
            op = rest.as_bytes()[end] as char;
            rest = &rest[end + 1..];
        }
    }
}

impl Mul for Unit {
    /// `None` if a power goes beyond [`MAX_POWER`].
    type Output = Option<Unit>;

    fn mul(self, rhs: Unit) -> Option<Unit> {
        self.zip(rhs, i8::checked_add)
    }
}

impl Div for Unit {
    /// `None` if a power goes beyond [`MAX_POWER`].
    type Output = Option<Unit>;

    fn div(self, rhs: Unit) -> Option<Unit> {
        self.zip(rhs, i8::checked_sub)
    }
}

impl Mul<Unit> for Option<Unit> {
    type Output = Option<Unit>;

    fn mul(self, rhs: Unit) -> Option<Unit> {
        self? * rhs
    }
}

impl Div<Unit> for Option<Unit> {
    type Output = Option<Unit>;

    fn div(self, rhs: Unit) -> Option<Unit> {
        self? / rhs
    }
}

/// As a type writes it: the named units with positive powers joined by `*`, then each with a
/// negative power after a `/`: `m/s2`, `kg*m/s2`, `1/s`. A plain number's unit prints as nothing.
impl fmt::Display for Unit {
    fn fmt(&self, f: &mut fmt::Formatter<'_>) -> fmt::Result {
        let term = |f: &mut fmt::Formatter<'_>, base: Base, power: i8| match power.unsigned_abs() {
            1 => f.write_str(base.name()),
            p => write!(f, "{}{p}", base.name()),
        };
        let mut first = true;
        for base in BASES.into_iter().filter(|b| self.0[b.index()] > 0) {
            if !first {
                f.write_str("*")?;
            }
            term(f, base, self.0[base.index()])?;
            first = false;
        }
        for base in BASES.into_iter().filter(|b| self.0[b.index()] < 0) {
            if first {
                f.write_str("1")?;
                first = false;
            }
            f.write_str("/")?;
            term(f, base, self.0[base.index()])?;
        }
        Ok(())
    }
}

/// Why a written unit isn't one.
#[derive(Debug, Clone, Copy, PartialEq, Eq)]
pub enum UnitError {
    /// A name that isn't one of the named units.
    Unknown,
    /// A power that isn't a number from 2 to [`MAX_POWER`] written after the name: `s0`, `s02`.
    BadPower,
    /// A power, written or the product's, beyond [`MAX_POWER`].
    TooLarge,
}

/// The powers of length, time and mass a unit measures.
#[derive(Debug, Clone, Copy, PartialEq, Eq)]
pub struct Dims([i16; 3]);

impl Dims {
    pub const NONE: Dims = Dims([0, 0, 0]);
    const LENGTH: Dims = Dims([1, 0, 0]);
    const TIME: Dims = Dims([0, 1, 0]);
    const MASS: Dims = Dims([0, 0, 1]);

    /// What it measures, for messages: "a length", "a speed".
    #[must_use]
    pub fn describe(self) -> String {
        let name = match self.0 {
            [0, 0, 0] => "dimensionless",
            [1, 0, 0] => "a length",
            [2, 0, 0] => "an area",
            [3, 0, 0] => "a volume",
            [0, 1, 0] => "a time",
            [0, 0, 1] => "a mass",
            [1, -1, 0] => "a speed",
            [1, -2, 0] => "an acceleration",
            [0, -1, 0] => "a rate (per time)",
            [1, -2, 1] => "a force",
            [0, -1, 1] => "a mass flow",
            [3, -2, 0] => "a gravitational parameter",
            _ => {
                let names = ["length", "time", "mass"];
                let parts: Vec<String> = names
                    .iter()
                    .zip(self.0)
                    .filter(|(_, p)| *p != 0)
                    .map(|(n, p)| if p == 1 { (*n).to_string() } else { format!("{n}^{p}") })
                    .collect();
                return format!("a quantity in {}", parts.join("·"));
            }
        };
        name.to_string()
    }
}

/// An exact conversion factor, `num / den × π^pi`, in lowest terms. π stays symbolic, so `deg`
/// to `rev` is exactly 1/360; only a factor with π left in it is approximate when it's used.
#[derive(Debug, Clone, Copy, PartialEq, Eq)]
pub struct Factor {
    pub num: u128,
    pub den: u128,
    pub pi: i8,
}

/// As it's written in a note: `1250/381`, `2π`, `π/180`, `1/π2`.
impl fmt::Display for Factor {
    fn fmt(&self, f: &mut fmt::Formatter<'_>) -> fmt::Result {
        let pi = |f: &mut fmt::Formatter<'_>, power: u8| match power {
            0 => Ok(()),
            1 => f.write_str("π"),
            n => write!(f, "π{n}"),
        };
        let up = u8::try_from(self.pi.max(0)).unwrap_or(0);
        let down = self.pi.min(0).unsigned_abs();
        match (self.num, up) {
            (1, 1..) => pi(f, up)?,
            (num, _) => {
                write!(f, "{num}")?;
                pi(f, up)?;
            }
        }
        if self.den != 1 || down > 0 {
            f.write_str("/")?;
            if self.den != 1 || down == 0 {
                write!(f, "{}", self.den)?;
            }
            pi(f, down)?;
        }
        Ok(())
    }
}

/// π as a fraction, 245850922 / 78256779, within 1e-16 of it: closer than a `dp` can tell.
pub const PI: (u128, u128) = (245_850_922, 78_256_779);

impl Factor {
    pub const ONE: Factor = Factor { num: 1, den: 1, pi: 0 };

    #[must_use]
    pub fn is_one(self) -> bool {
        self == Factor::ONE
    }

    /// The factor as a fraction, with π replaced by [`PI`]. `None` if that doesn't fit a `u128`.
    #[must_use]
    pub fn ratio(self) -> Option<(u128, u128)> {
        let (mut num, mut den) = (self.num, self.den);
        let (pn, pd) = if self.pi >= 0 { PI } else { (PI.1, PI.0) };
        for _ in 0..self.pi.unsigned_abs() {
            (num, den) = reduce(num.checked_mul(pn)?, den.checked_mul(pd)?);
        }
        Some((num, den))
    }

    fn times(self, other: Factor) -> Option<Factor> {
        // Cross-reduce first, so the products stay as small as they can.
        let (a, d) = reduce(self.num, other.den);
        let (c, b) = reduce(other.num, self.den);
        Some(Factor {
            num: a.checked_mul(c)?,
            den: b.checked_mul(d)?,
            pi: self.pi.checked_add(other.pi)?,
        })
    }

    fn pow(self, n: i8) -> Option<Factor> {
        let base = if n >= 0 {
            self
        } else {
            Factor {
                num: self.den,
                den: self.num,
                pi: -self.pi,
            }
        };
        (0..n.unsigned_abs()).try_fold(Factor::ONE, |f, _| f.times(base))
    }
}

fn gcd(mut a: u128, mut b: u128) -> u128 {
    while b != 0 {
        (a, b) = (b, a % b);
    }
    a
}

/// `a / b` in lowest terms.
#[must_use]
pub fn reduce(a: u128, b: u128) -> (u128, u128) {
    match gcd(a, b) {
        0 => (a, b),
        g => (a / g, b / g),
    }
}

#[cfg(test)]
mod tests {
    use super::*;

    fn unit(text: &str) -> Unit {
        Unit::parse(text).unwrap()
    }

    #[test]
    fn units_print_as_written() {
        for text in ["m", "m/s", "m/s2", "m*kg/s2", "1/s", "m3/s2", "rad/s", "ft*nmi/cs/mct"] {
            assert_eq!(unit(text).to_string(), text);
        }
        assert_eq!(Unit::NONE.to_string(), "");
        assert_eq!(unit("N").to_string(), "m*kg/s2");
        assert_eq!(unit("Hz"), unit("1/s"));
        assert_eq!(unit("kg*m/s2"), unit("N"));
        assert_eq!(unit("m/s/s"), unit("m/s2"));
        assert_eq!(unit("m/s*s"), unit("m"));
    }

    #[test]
    fn bad_terms_are_errors() {
        assert_eq!(Unit::term("mph"), Err(UnitError::Unknown));
        assert_eq!(Unit::term("s^2"), Err(UnitError::Unknown));
        assert_eq!(Unit::term("s0"), Err(UnitError::BadPower));
        assert_eq!(Unit::term("s1"), Err(UnitError::BadPower));
        assert_eq!(Unit::term("s02"), Err(UnitError::BadPower));
        assert_eq!(Unit::term("s10"), Err(UnitError::BadPower));
        assert_eq!(Unit::term("N9"), Err(UnitError::TooLarge));
        assert_eq!(unit("m9") * unit("m"), None);
    }

    #[test]
    fn dimensions_ignore_which_unit_and_angles() {
        assert_eq!(unit("ft").dims(), unit("m").dims());
        assert_eq!(unit("nmi/cs").dims(), unit("m/s").dims());
        assert_eq!(unit("rad/s").dims(), unit("Hz").dims());
        assert_eq!(unit("deg").dims(), Dims::NONE);
        assert_ne!(unit("m").dims(), unit("m/s").dims());
        assert_eq!(unit("m/s").dims().describe(), "a speed");
        assert_eq!(unit("m2/s").dims().describe(), "a quantity in length^2·time^-1");
    }

    #[test]
    fn factors_are_exact() {
        let factor = |from: &str, to: &str| unit(from).factor_to(unit(to));
        let shown = |from: &str, to: &str| factor(from, to).unwrap().to_string();
        assert_eq!(shown("m", "ft"), "1250/381");
        assert_eq!(shown("rev", "rad"), "2π");
        assert_eq!(shown("deg", "rad"), "π/180");
        assert_eq!(shown("rad", "rev"), "1/2π");
        assert_eq!(shown("rad2", "deg2"), "32400/π2");
        assert_eq!(shown("s", "cs"), "100");
        let ratio = |num, den| Some(Factor { num, den, pi: 0 });
        assert_eq!(factor("s", "cs"), ratio(100, 1));
        assert_eq!(factor("ms", "cs"), ratio(1, 10));
        assert_eq!(factor("ft", "m"), ratio(381, 1250));
        assert_eq!(factor("nmi/s", "ft/cs"), ratio(23150, 381)); // 1852 * 1250 / (381 * 100), reduced
        assert_eq!(factor("mct", "cs"), ratio(3, 2560));
        assert_eq!(factor("rev", "deg"), ratio(360, 1));
        assert_eq!(factor("m*rad", "m"), Some(Factor::ONE));
        assert_eq!(factor("m", "s"), None);
        let rev_rad = factor("rev", "rad").unwrap();
        assert_eq!(rev_rad, Factor { num: 2, den: 1, pi: 1 });
        let (num, den) = rev_rad.ratio().unwrap();
        assert!((num as f64 / den as f64 - std::f64::consts::TAU).abs() < 1e-15);
    }

    /// Every unit within powers of ±2 of three of the named units, in a fixed pseudo-random
    /// sample: enough to cover the corners without testing 5^11 units.
    fn sample() -> Vec<Unit> {
        let mut state = 0x2545_f491_4f6c_dd1du64;
        (0..2000)
            .map(|_| {
                let mut powers = [0i8; BASES.len()];
                for _ in 0..3 {
                    state ^= state << 13;
                    state ^= state >> 7;
                    state ^= state << 17;
                    let i = (state % BASES.len() as u64) as usize;
                    powers[i] = ((state >> 8) % 5) as i8 - 2;
                }
                Unit(powers)
            })
            .collect()
    }

    #[test]
    fn mul_then_div_is_the_identity() {
        let units = sample();
        for pair in units.windows(2) {
            let (a, b) = (pair[0], pair[1]);
            assert_eq!((a * b) / b, Some(a), "{a} * {b} / {b}");
            assert_eq!((a / b) * b, Some(a), "{a} / {b} * {b}");
            assert_eq!(a * b, b * a);
        }
    }

    #[test]
    fn printing_round_trips() {
        for u in sample() {
            let text = u.to_string();
            let parsed = if text.is_empty() { Unit::NONE } else { unit(&text) };
            assert_eq!(parsed, u, "{text}");
        }
    }
}
