//! Types, interned into a table so they compare by id.
//!
//! A value is a `bool` or a number: `sp<Bk>` or `dp<Bk>`, one word or two, with its scale in the
//! type (semantics 2.1). `int` is `sp<B14>`, not a type of its own. The arithmetic on numbers is
//! `agc::arith::fixed`'s, and so is the number type, `agc::arith::Ty`. `Unit` is the type of a
//! call to a sub that returns nothing, and `Error` the type of an expression that didn't resolve.
//! Units, ranges, records and options will be more variants of `Ty`.

use std::{collections::HashMap, fmt};

use agc::arith::{self, Precision, Scale};
use syntax::{define_id, index::IndexVec};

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
    /// `sp<Bk>` or `dp<Bk>`.
    Num(arith::Ty),
}

/// The largest scale a type may have, either way: B−1000 to B1000. Real quantities are within
/// B±64; the limit keeps the scales of products and quotients far from overflowing.
pub const MAX_SCALE: i16 = 1000;

impl Ty {
    /// `sp<B14>`: whole numbers from −16383 to 16383.
    pub const INT: Ty = Ty::Num(arith::Ty::INT);

    /// How many words a value of this type takes.
    #[must_use]
    pub fn words(self) -> u32 {
        match self {
            Ty::Unit | Ty::Error | Ty::Unknown => 0,
            Ty::Bool => 1,
            Ty::Num(n) => match n.precision {
                Precision::Single => 1,
                Precision::Double => 2,
            },
        }
    }

    /// The number type, if this is one.
    #[must_use]
    pub fn num(self) -> Option<arith::Ty> {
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
            // The programmer writes `int`, so errors say it.
            Ty::Num(n) if *n == arith::Ty::INT => f.write_str("int"),
            Ty::Num(n) => write!(f, "{n}"),
        }
    }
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

    #[must_use]
    pub fn num(&mut self, ty: arith::Ty) -> TyId {
        self.intern(Ty::Num(ty))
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
}
