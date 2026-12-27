//! Layout: where everything goes. Each body gets an entry label and a static workspace in
//! erasable memory; constants go in one pool in fixed memory.
//!
//! A sub's workspace is its return address (+0), its return value (+1), then its MIR slots in
//! order, parameters first. A state's is just its MIR slots, since it's never called. There's no overlay yet: every body's workspace is its own.

use syntax::index::{Idx, IndexVec};

use crate::{
    hir::FnKind,
    lir::{FrameSlot, InstanceId, Lir},
    mir::SlotId,
};

/// The label of the constant pool.
pub const CONSTS: &str = "CONSTS";

pub struct Layout {
    pub entries: IndexVec<InstanceId, String>,
    pub workspaces: IndexVec<InstanceId, Workspace>,
}

pub struct Workspace {
    pub kind: FnKind,
    pub label: String,
    pub words: u32,
}

impl Layout {
    pub fn new(lir: &Lir) -> Self {
        let mut entries = IndexVec::new();
        let mut workspaces = IndexVec::new();
        for (id, body) in lir.instances.iter_enumerated() {
            // yaYUL labels are at most 8 characters: a letter and seven hex digits.
            let prefix = match body.kind {
                FnKind::State => 'S',
                FnKind::Sub => 'F',
            };
            entries.push(format!("{prefix}{:07X}", id.index()));
            workspaces.push(Workspace {
                kind: body.kind,
                label: format!("W{:07X}", id.index()),
                words: Self::offset(body.kind, FrameSlot::Mir(SlotId::new(0))) + body.slots as u32,
            });
        }
        Layout { entries, workspaces }
    }

    /// A slot's offset in its body's workspace.
    pub fn offset(kind: FnKind, slot: FrameSlot) -> u32 {
        let frame = match kind {
            FnKind::Sub => 2,
            FnKind::State => 0,
        };
        match slot {
            FrameSlot::ReturnAddress => 0,
            FrameSlot::ReturnValue => 1,
            FrameSlot::Mir(s) => frame + s.index() as u32,
        }
    }
}
