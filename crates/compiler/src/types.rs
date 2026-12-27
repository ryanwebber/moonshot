//! Types, interned into a table so they compare by id.
//!
//! A value is a `bool` or a number: `sp<Bk>` or `dp<Bk>`, one word or two, with its scale in the
//! type (semantics 2.1) and its unit, if it has one (2.2). `int` is `sp<B14>` with no unit, not a
//! type of its own. The arithmetic on numbers is `agc::arith::fixed`'s, and so is a number's
//! representation, `agc::arith::Ty`; the unit is only the type checker's. `Ty::Unit` is the type
//! of a call to a sub that returns nothing, and `Error` the type of an expression that didn't
//! resolve. A number may also declare a narrower range than its representation holds (2.5).
//! Records and options will be more variants.

use std::{collections::HashMap, fmt};

use agc::arith::{self, Fixed, Precision, Scale, fixed::decimal};
use syntax::{define_id, index::IndexVec};

use crate::units::Unit;

define_id!(pub struct TyId, "ty");

impl TyId {
    /// The types every table has, at fixed ids, so passes can name them without the table.
    pub const UNIT: TyId = TyId(0);
    pub const ERROR: TyId = TyId(1);
    pub const INT: TyId = TyId(2);
    pub const BOOL: TyId = TyId(3);
    /// What `resolve` gives every expression, and a `let` without a type. `typeck` replaces each
    /// one, and the HIR verifier rejects any left.
    pub const UNKNOWN: TyId = TyId(4);
}

#[derive(Debug, Clone, Copy, PartialEq, Eq, Hash)]
pub enum Ty {
    /// No value: what a sub without a return type returns.
    Unit,
    /// The type of something that failed to resolve, whose error has been reported. Checks accept
    /// it wherever a type is expected, so one error doesn't cause others.
    Error,
    /// Not checked yet: see [`TyId::UNKNOWN`].
    Unknown,
    /// One word: +0 is false and +1 is true. Code that tests one treats −0 as false and any other
    /// word as true, but only those two are ever stored.
    Bool,
    /// `sp<Bk>` or `dp<Bk>`, with a unit or without.
    Num(Num),
}

/// A number type: how it's stored, what it measures, and the values it may hold.
#[derive(Debug, Clone, Copy, PartialEq, Eq, Hash)]
pub struct Num {
    pub repr: arith::Ty,
    pub unit: Unit,
    /// The range it declares (semantics 2.5), if narrower than its representation's.
    pub range: Option<Range>,
}

/// The values a ranged type holds, `in lo..hi`, inclusive: in units of its representation, so
/// exact. It's never the whole representation's range, which is no range at all.
#[derive(Debug, Clone, Copy, PartialEq, Eq, Hash)]
pub struct Range {
    lo: i32,
    hi: i32,
}

impl Range {
    #[must_use]
    pub fn lo(self) -> i32 {
        self.lo
    }

    #[must_use]
    pub fn hi(self) -> i32 {
        self.hi
    }
}

impl Num {
    /// A plain number: one with no unit and no range.
    #[must_use]
    pub fn plain(repr: arith::Ty) -> Num {
        Num::new(repr, Unit::NONE)
    }

    /// A number with no range.
    #[must_use]
    pub fn new(repr: arith::Ty, unit: Unit) -> Num {
        Num { repr, unit, range: None }
    }

    /// The type without its range: what arithmetic on it gives (semantics 2.5).
    #[must_use]
    pub fn base(self) -> Num {
        Num { range: None, ..self }
    }

    /// This type's base, holding only `lo` to `hi`, values of its representation.
    ///
    /// Panics if `lo > hi` or either isn't of the representation: resolve and typeck check them.
    #[must_use]
    pub fn in_range(self, lo: Fixed, hi: Fixed) -> Num {
        assert!(lo.ty() == self.repr && hi.ty() == self.repr && lo.units() <= hi.units());
        let max = self.repr.precision.max_units();
        let range = (lo.units() != -max || hi.units() != max).then_some(Range {
            lo: lo.units(),
            hi: hi.units(),
        });
        Num { range, ..self }
    }

    /// The least and greatest values this type holds.
    #[must_use]
    pub fn bounds(self) -> (Fixed, Fixed) {
        let max = self.repr.precision.max_units();
        let (lo, hi) = self.range.map_or((-max, max), |r| (r.lo, r.hi));
        let value = |units| Fixed::from_units(self.repr, units).expect("a range is within its representation");
        (value(lo), value(hi))
    }

    /// Whether `value` is one this type holds, exactly: bits below its scale count.
    #[must_use]
    pub fn contains(self, value: Fixed) -> bool {
        let (lo, hi) = self.bounds();
        Fixed::compare(lo, value).is_le() && Fixed::compare(value, hi).is_le()
    }

    /// Whether every value of `from` converts to this type implicitly (semantics 2.4): it's
    /// stored in a representation that holds it, in the same unit, and within this range.
    #[must_use]
    pub fn holds(self, from: Num) -> bool {
        let (lo, hi) = from.bounds();
        self.unit == from.unit && self.repr.holds(from.repr) && self.contains(lo) && self.contains(hi)
    }
}

impl fmt::Display for Num {
    fn fmt(&self, f: &mut fmt::Formatter<'_>) -> fmt::Result {
        let name = match self.repr.precision {
            Precision::Single => "sp",
            Precision::Double => "dp",
        };
        match (self.unit.is_none(), self.repr == arith::Ty::INT) {
            // The programmer writes `int`, so errors say it.
            (true, true) => f.write_str("int")?,
            (true, false) => write!(f, "{name}<{}>", self.repr.scale)?,
            (false, _) => write!(f, "{name}<{}, {}>", self.repr.scale, self.unit)?,
        }
        if self.range.is_some() {
            let (lo, hi) = self.bounds();
            write!(f, " in {}..{}", exact(lo), exact(hi))?;
        }
        Ok(())
    }
}

/// The largest scale a type may have, either way: B−1000 to B1000. Real quantities are within
/// B±64; the limit keeps the scales of products and quotients far from overflowing.
pub const MAX_SCALE: i16 = 1000;

impl Ty {
    /// `sp<B14>`: whole numbers from −16383 to 16383.
    pub const INT: Ty = Ty::Num(Num {
        repr: arith::Ty::INT,
        unit: Unit::NONE,
        range: None,
    });

    /// How many words a value of this type takes.
    #[must_use]
    pub fn words(self) -> u32 {
        match self {
            Ty::Unit | Ty::Error | Ty::Unknown => 0,
            Ty::Bool => 1,
            Ty::Num(n) => match n.repr.precision {
                Precision::Single => 1,
                Precision::Double => 2,
            },
        }
    }

    /// How a number of this type is stored, if it is one: all that code generation needs.
    #[must_use]
    pub fn num(self) -> Option<arith::Ty> {
        self.number().map(|n| n.repr)
    }

    /// The number type, with its unit, if this is one.
    #[must_use]
    pub fn number(self) -> Option<Num> {
        match self {
            Ty::Num(n) => Some(n),
            _ => None,
        }
    }
}

impl fmt::Display for Ty {
    fn fmt(&self, f: &mut fmt::Formatter<'_>) -> fmt::Result {
        match self {
            Ty::Unit => f.write_str("()"),
            Ty::Unknown => f.write_str("{unknown}"),
            Ty::Error => f.write_str("{error}"),
            Ty::Bool => f.write_str("bool"),
            Ty::Num(n) => write!(f, "{n}"),
        }
    }
}

/// `value` as an exact decimal, as the programmer would write it: `-0.5`, `7`.
#[must_use]
pub fn exact(value: Fixed) -> String {
    let (units, exponent) = value.exact();
    let mut digits = decimal(units, exponent);
    if digits.ends_with(".0") {
        digits.truncate(digits.len() - 2);
    }
    digits
}

/// The scale `k` of a type the programmer writes as `Bk`, if it is within [`MAX_SCALE`].
#[must_use]
pub fn scale_in_range(k: i64) -> Option<Scale> {
    let k = i16::try_from(k).ok()?;
    (k.abs() <= MAX_SCALE).then_some(Scale::new(k))
}

#[derive(Debug)]
pub struct Types {
    tys: IndexVec<TyId, Ty>,
    ids: HashMap<Ty, TyId>,
}

impl Default for Types {
    fn default() -> Self {
        Self::new()
    }
}

impl Types {
    #[must_use]
    pub fn new() -> Self {
        let mut types = Types {
            tys: IndexVec::new(),
            ids: HashMap::new(),
        };
        let fixed = [
            (TyId::UNIT, Ty::Unit),
            (TyId::ERROR, Ty::Error),
            (TyId::INT, Ty::INT),
            (TyId::BOOL, Ty::Bool),
            (TyId::UNKNOWN, Ty::Unknown),
        ];
        for (id, ty) in fixed {
            let interned = types.intern(ty);
            debug_assert_eq!(interned, id);
        }
        types
    }

    #[must_use]
    pub fn intern(&mut self, ty: Ty) -> TyId {
        *self.ids.entry(ty).or_insert_with(|| self.tys.push(ty))
    }

    /// The plain number type stored as `ty`.
    #[must_use]
    pub fn num(&mut self, ty: arith::Ty) -> TyId {
        self.intern(Ty::Num(Num::plain(ty)))
    }

    #[must_use]
    pub fn number(&mut self, num: Num) -> TyId {
        self.intern(Ty::Num(num))
    }

    #[must_use]
    pub fn get(&self, id: TyId) -> Ty {
        self.tys[id]
    }

    /// The type as the programmer writes it, for diagnostics and dumps.
    #[must_use]
    pub fn display(&self, id: TyId) -> impl fmt::Display + use<> {
        self.get(id)
    }
}

#[cfg(test)]
mod tests {
    use super::*;
    use crate::units::Base;

    #[test]
    fn interning_gives_one_id_per_type() {
        let mut types = Types::new();
        assert_eq!(types.intern(Ty::INT), TyId::INT);
        assert_eq!(types.num(arith::Ty::sp(Scale::INT)), TyId::INT);
        assert_eq!(types.intern(Ty::Bool), TyId::BOOL);
        assert_eq!(types.intern(Ty::Unit), TyId::UNIT);
        assert_eq!(types.get(TyId::ERROR), Ty::Error);
        assert_eq!(types.display(TyId::INT).to_string(), "int");
        assert_eq!(types.display(TyId::BOOL).to_string(), "bool");
    }

    #[test]
    fn numbers_print_as_written() {
        let mut types = Types::new();
        let sp = types.num(arith::Ty::sp(Scale::new(-3)));
        let dp = types.num(arith::Ty::dp(Scale::new(28)));
        assert_eq!(types.display(sp).to_string(), "sp<B-3>");
        assert_eq!(types.display(dp).to_string(), "dp<B28>");
        assert_eq!(types.get(dp).words(), 2);
        assert_eq!(types.get(TyId::INT).words(), 1);
    }

    #[test]
    fn units_are_part_of_the_type() {
        let mut types = Types::new();
        let speed = Unit::base(Base::M) / Unit::base(Base::S);
        let rate = types.number(Num::new(arith::Ty::sp(Scale::new(9)), speed.unwrap()));
        let seconds = types.number(Num::new(arith::Ty::INT, Unit::base(Base::S)));
        assert_eq!(types.display(rate).to_string(), "sp<B9, m/s>");
        assert_eq!(types.display(seconds).to_string(), "sp<B14, s>");
        assert_ne!(rate, types.num(arith::Ty::sp(Scale::new(9))));
        assert_ne!(seconds, TyId::INT);
    }

    #[test]
    fn ranges_narrow_a_type_and_print_exactly() {
        let int = Num::plain(arith::Ty::INT);
        let units = |ty, n| Fixed::from_units(ty, n).unwrap();
        let slot = int.in_range(units(arith::Ty::INT, 0), units(arith::Ty::INT, 7));
        assert_eq!(Ty::Num(slot).to_string(), "int in 0..7");
        assert!(int.holds(slot));
        assert!(!slot.holds(int));
        assert_eq!(slot.base(), int);
        // The whole representation is no range at all.
        let (lo, hi) = int.bounds();
        assert_eq!(int.in_range(lo, hi), int);
        // Ranges compare exactly across scales: 0.5 at B0 is 8192 units, 1 at B1.
        let half = Num::plain(arith::Ty::sp(Scale::new(0)));
        let to_half = half.in_range(units(half.repr, -8192), units(half.repr, 8192));
        assert_eq!(Ty::Num(to_half).to_string(), "sp<B0> in -0.5..0.5");
        let wide = Num::plain(arith::Ty::sp(Scale::new(1)));
        let one_half = wide.in_range(units(wide.repr, -4096), units(wide.repr, 4096));
        assert!(one_half.holds(to_half));
        assert!(!to_half.holds(one_half));
    }
}
