//! Interned names: one `Symbol` per distinct identifier, so names compare as integers.

use std::collections::HashMap;

use syntax::{define_id, index::IndexVec};

define_id!(pub struct Symbol, "sym");

#[derive(Default)]
pub struct Interner {
    names: IndexVec<Symbol, String>,
    ids: HashMap<String, Symbol>,
}

impl Interner {
    pub fn intern(&mut self, name: &str) -> Symbol {
        if let Some(&id) = self.ids.get(name) {
            return id;
        }
        let id = self.names.push(name.to_string());
        self.ids.insert(name.to_string(), id);
        id
    }

    #[must_use]
    pub fn get(&self, symbol: Symbol) -> &str {
        &self.names[symbol]
    }
}
