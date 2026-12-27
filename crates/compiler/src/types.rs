//! Types, interned into a table so they compare by id.
//!
//! Phase 0 has one type, `int` (written `WORD` today): a single word at scale B14, no unit.
//! Phase 1 adds fixed point, units, ranges, records and options as more variants of `Ty`.

use std::fmt;

use syntax::{define_id, index::IndexVec};

define_id!(pub struct TyId, "ty");

#[derive(Debug, Clone, Copy, PartialEq, Eq, Hash)]
pub enum Ty {
    /// One word, scale B14, no unit: whole numbers from −16383 to 16383.
    Int,
}

impl Ty {
    /// How many words a value of this type takes.
    pub fn words(self) -> u32 {
        match self {
            Ty::Int => 1,
        }
    }

    /// The type's name as the programmer writes it.
    pub fn from_source_name(name: &str) -> Option<Ty> {
        match name {
            "WORD" => Some(Ty::Int),
            _ => None,
        }
    }
}

impl fmt::Display for Ty {
    fn fmt(&self, f: &mut fmt::Formatter<'_>) -> fmt::Result {
        match self {
            Ty::Int => f.write_str("WORD"),
        }
    }
}

#[derive(Debug, Default)]
pub struct Types {
    tys: IndexVec<TyId, Ty>,
}

impl Types {
    pub fn intern(&mut self, ty: Ty) -> TyId {
        let found = self.tys.iter_enumerated().find(|(_, t)| **t == ty).map(|(id, _)| id);
        match found {
            Some(id) => id,
            None => self.tys.push(ty),
        }
    }

    /// The id of `ty`, which must already be interned.
    pub fn id(&self, ty: Ty) -> TyId {
        self.tys
            .iter_enumerated()
            .find(|(_, t)| **t == ty)
            .map(|(id, _)| id)
            .expect("type not interned")
    }

    pub fn get(&self, id: TyId) -> Ty {
        self.tys[id]
    }
}
