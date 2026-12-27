//! Types, interned into a table so they compare by id.
//!
//! So far there are two types of value: `int`, a single word at scale B14 with no unit, and
//! `bool`. `Unit` is the type of a call to a sub that returns nothing, and `Error` the type of an
//! expression that didn't resolve. Phase 1 adds fixed point, units, ranges, records and options
//! as more variants of `Ty`.

use std::{collections::HashMap, fmt};

use syntax::{define_id, index::IndexVec};

define_id!(pub struct TyId, "ty");

impl TyId {
    /// The types every table has, at fixed ids, so passes can name them without the table.
    pub const UNIT: TyId = TyId(0);
    pub const ERROR: TyId = TyId(1);
    pub const INT: TyId = TyId(2);
    pub const BOOL: TyId = TyId(3);
}

#[derive(Debug, Clone, Copy, PartialEq, Eq, Hash)]
pub enum Ty {
    /// No value: what a sub without a return type returns.
    Unit,
    /// The type of something that failed to resolve, whose error has been reported. Checks accept
    /// it wherever a type is expected, so one error doesn't cause others.
    Error,
    /// One word, scale B14, no unit: whole numbers from −16383 to 16383.
    Int,
    /// One word: +0 is false and +1 is true. Code that tests one treats −0 as false and any other
    /// word as true, but only those two are ever stored.
    Bool,
}

impl Ty {
    /// How many words a value of this type takes.
    #[must_use]
    pub fn words(self) -> u32 {
        match self {
            Ty::Unit | Ty::Error => 0,
            Ty::Int | Ty::Bool => 1,
        }
    }

    /// The type's name as the programmer writes it.
    #[must_use]
    pub fn from_source_name(name: &str) -> Option<Ty> {
        match name {
            "int" => Some(Ty::Int),
            "bool" => Some(Ty::Bool),
            _ => None,
        }
    }
}

impl fmt::Display for Ty {
    fn fmt(&self, f: &mut fmt::Formatter<'_>) -> fmt::Result {
        f.write_str(match self {
            Ty::Unit => "()",
            Ty::Error => "{error}",
            Ty::Int => "int",
            Ty::Bool => "bool",
        })
    }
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
            (TyId::INT, Ty::Int),
            (TyId::BOOL, Ty::Bool),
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
        assert_eq!(types.intern(Ty::Int), TyId::INT);
        assert_eq!(types.intern(Ty::Bool), TyId::BOOL);
        assert_eq!(types.intern(Ty::Unit), TyId::UNIT);
        assert_eq!(types.get(TyId::ERROR), Ty::Error);
        assert_eq!(types.display(TyId::INT).to_string(), "int");
        assert_eq!(types.display(TyId::BOOL).to_string(), "bool");
    }
}
