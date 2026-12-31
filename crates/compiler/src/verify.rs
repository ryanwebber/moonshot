//! What the IR verifiers report. Each layer checks the invariants the later passes rely on, and
//! a broken one is a compiler bug in the pass that built it, never an error in the program.

use std::fmt;

use crate::{
    hir::FnId,
    lir::InstanceId,
    mir::{BlockId, BodyId},
};

/// Where a broken invariant is: a body in one of the layers, or `None` for the program as a
/// whole (its `main`, its jobs).
#[derive(Debug, Clone, Copy, PartialEq, Eq)]
pub enum Where {
    Hir(Option<FnId>),
    Mir(Option<BodyId>),
    Lir(Option<InstanceId>),
}

#[derive(Debug, Clone, PartialEq, Eq)]
pub struct VerifyError {
    pub body: Where,
    pub block: Option<BlockId>,
    pub what: String,
}

impl VerifyError {
    pub fn new(body: Where, what: impl Into<String>) -> Self {
        Self {
            body,
            block: None,
            what: what.into(),
        }
    }

    #[must_use]
    pub fn in_block(mut self, block: BlockId) -> Self {
        self.block = Some(block);
        self
    }
}

impl fmt::Display for VerifyError {
    fn fmt(&self, f: &mut fmt::Formatter<'_>) -> fmt::Result {
        let (layer, body) = match self.body {
            Where::Hir(id) => ("HIR", id.map(|id| id.to_string())),
            Where::Mir(id) => ("MIR", id.map(|id| id.to_string())),
            Where::Lir(id) => ("LIR", id.map(|id| id.to_string())),
        };
        write!(f, "{layer}")?;
        if let Some(body) = body {
            write!(f, " {body}")?;
        }
        if let Some(block) = self.block {
            write!(f, " {block}")?;
        }
        write!(f, ": {}", self.what)
    }
}

/// Runs a verifier in debug builds and tests, and panics with everything it found. Release
/// builds skip it: `check` is never called.
pub fn verified(check: impl FnOnce() -> Vec<VerifyError>) {
    if cfg!(debug_assertions) {
        let errors = check();
        if !errors.is_empty() {
            let list: Vec<String> = errors.iter().map(ToString::to_string).collect();
            panic!("compiler bug:\n  {}", list.join("\n  "));
        }
    }
}

pub mod overlay;
pub mod tc_trap;

#[cfg(test)]
mod tests;
