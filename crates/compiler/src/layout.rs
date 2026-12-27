//! Layout: where everything goes. Each body gets an entry label and a static workspace in
//! erasable memory; constants go in one pool in fixed memory.
//!
//! A workspace is the return address (+0), the return value (+1), then the MIR slots in order,
//! parameters first. There's no overlay yet: every body's workspace is its own.

use syntax::index::{Idx, IndexVec};

use crate::{
    hir::{FnId, FnKind},
    lir::{FrameSlot, Lir},
};

/// The label of the constant pool.
pub const CONSTS: &str = "CONSTS";

pub struct Layout {
    pub entries: IndexVec<FnId, String>,
    pub workspaces: IndexVec<FnId, Workspace>,
}

pub struct Workspace {
    pub label: String,
    pub words: u32,
}

impl Layout {
    pub fn new(lir: &Lir) -> Self {
        let mut entries = IndexVec::new();
        let mut workspaces = IndexVec::new();
        for (id, body) in lir.bodies.iter_enumerated() {
            // yaYUL labels are at most 8 characters: a letter and seven hex digits.
            let prefix = match body.kind {
                FnKind::State => 'S',
                FnKind::Sub => 'F',
            };
            entries.push(format!("{prefix}{:07X}", id.index()));
            workspaces.push(Workspace {
                label: format!("W{:07X}", id.index()),
                words: Self::offset(FrameSlot::ReturnValue) + 1 + body.slots as u32,
            });
        }
        Layout { entries, workspaces }
    }

    /// A slot's offset in its body's workspace.
    pub fn offset(slot: FrameSlot) -> u32 {
        match slot {
            FrameSlot::ReturnAddress => 0,
            FrameSlot::ReturnValue => 1,
            FrameSlot::Mir(s) => 2 + s.index() as u32,
        }
    }
}
