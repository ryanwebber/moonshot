//! Layout: where everything goes. Each body instance gets an entry label and a static workspace in
//! erasable memory; constants go in one pool in fixed memory.
//!
//! A sub's workspace is its return address, its return value (if it has one), then its MIR slots
//! in order, parameters first, then the scratch words lowering uses. A state's is just its slots and
//! scratch, since it's never called. Each part takes as many words as its type needs. There's no
//! overlay yet: every workspace is its own.

use std::collections::HashMap;

use agc::arith::Words;
use syntax::index::{Idx, IndexVec};

use crate::{
    lir::{ConstId, Frame, FrameSlot, InstanceId, Item, Label, Lir, SlotRef},
    mir::{BodyKind, SlotId},
};

/// The label of the constant pool.
pub const CONSTS: &str = "CONSTS";
/// The label of the commit routines' CADRs.
pub const CADRS: &str = "CADRS";

pub struct Layout {
    pub entries: IndexVec<InstanceId, String>,
    /// The name of each block and local label something jumps to, numbered through the program.
    /// Labels at one place share a name.
    pub labels: HashMap<Label, String>,
    pub workspaces: IndexVec<InstanceId, Workspace>,
    /// Each constant's offset in the pool: a pair takes two words.
    pub consts: IndexVec<ConstId, u32>,
    /// Each commit routine's CADR's offset from `CADRS`.
    pub cadrs: HashMap<Label, u32>,
}

#[derive(Debug, Clone, PartialEq, Eq)]
pub struct Workspace {
    pub label: String,
    /// The return address's offset, for a sub.
    pub ret_address: Option<u32>,
    /// The return value's offset, for a sub that returns one.
    pub ret_value: Option<u32>,
    /// Each MIR slot's offset.
    pub slots: IndexVec<SlotId, u32>,
    /// The scratch words' offset, if the frame has any.
    pub scratch: Option<u32>,
    /// Each committed copy's offset.
    pub committed: HashMap<SlotId, u32>,
    pub words: u32,
}

impl Workspace {
    /// Offsets as a running sum of the frame's parts.
    #[must_use]
    pub fn new(label: String, frame: &Frame) -> Self {
        let mut next = 0;
        let mut place = |words: u32| {
            let at = next;
            next += words;
            at
        };
        let (ret_address, ret_value) = match frame.header {
            Some(header) => {
                let ra = place(1);
                let rv = (header.ret_words > 0).then(|| place(u32::from(header.ret_words)));
                (Some(ra), rv)
            }
            None => (None, None),
        };
        let slots = frame.slots.iter().map(|s| place(u32::from(s.words))).collect();
        let scratch = (frame.scratch > 0).then(|| place(u32::from(frame.scratch)));
        let committed = frame
            .committed
            .iter()
            .map(|&s| (s, place(u32::from(frame.slots[s].words))))
            .collect();
        Workspace {
            label,
            ret_address,
            ret_value,
            slots,
            scratch,
            committed,
            words: next,
        }
    }

    /// A slot's offset. The LIR verifier has checked the slot is in the frame.
    #[must_use]
    pub fn offset(&self, slot: FrameSlot) -> u32 {
        let offset = match slot {
            FrameSlot::ReturnAddress => self.ret_address,
            FrameSlot::ReturnValue => self.ret_value,
            FrameSlot::Mir(s) => self.slots.get(s).copied(),
            FrameSlot::Scratch => self.scratch,
            FrameSlot::Committed(s) => self.committed.get(&s).copied(),
        };
        offset.unwrap_or_else(|| panic!("compiler bug: {slot:?} isn't in {}", self.label))
    }
}

impl Layout {
    #[must_use]
    pub fn new(lir: &Lir) -> Self {
        let mut entries = IndexVec::new();
        let mut workspaces = IndexVec::new();
        let mut labels = HashMap::new();
        let mut named = 0;
        let mut checkpoints = 0;
        for (id, body) in lir.instances.iter_enumerated() {
            // yaYUL labels are at most 8 characters: a letter and seven hex digits.
            let prefix = match body.kind {
                BodyKind::State => 'S',
                BodyKind::Init => 'I',
                BodyKind::Sub => 'F',
            };
            entries.push(format!("{prefix}{:07X}", id.index()));
            workspaces.push(Workspace::new(format!("W{:07X}", id.index()), &body.frame));
            // Labels with no instruction between them mark one place, so they share a name:
            // yaYUL takes one label a line.
            let mut here: Option<String> = None;
            for item in &body.items {
                match item {
                    Item::Label(Label::Entry(_)) => here = Some(entries[id].clone()),
                    // Nothing jumps to a commit routine but `COMMIT`, which follows its CADR.
                    Item::Label(label @ Label::Commit(_)) => {
                        let name = format!("C{:07X}", id.index());
                        labels.insert(*label, name.clone());
                        here = Some(name);
                    }
                    Item::Label(label @ (Label::Block(..) | Label::Local(..) | Label::YieldCommit(..) | Label::Resume(..))) => {
                        let name = here.get_or_insert_with(|| {
                            named += 1;
                            format!("L{:07X}", named - 1)
                        });
                        labels.insert(*label, name.clone());
                    }
                    // Only restart tests stop at a checkpoint: its names are numbered on their own,
                    // so the other labels' names don't depend on them.
                    Item::Label(label @ Label::Checkpoint(..)) => {
                        let name = here.get_or_insert_with(|| {
                            checkpoints += 1;
                            format!("P{:07X}", checkpoints - 1)
                        });
                        labels.insert(*label, name.clone());
                    }
                    Item::Label(Label::Start(_)) => {}
                    Item::Insn { .. } | Item::Data(_) => here = None,
                }
            }
        }
        let mut next = 0;
        let consts = lir
            .consts
            .iter()
            .map(|words| {
                let at = next;
                next += match words {
                    Words::Single(_) => 1,
                    Words::Double(_) => 2,
                };
                at
            })
            .collect();
        let cadrs = lir.cadrs().into_iter().zip(0..).collect();
        Layout {
            entries,
            labels,
            workspaces,
            consts,
            cadrs,
        }
    }

    /// A label's name in the assembly.
    #[must_use]
    pub fn name(&self, label: &Label) -> String {
        match label {
            Label::Entry(f) => self.entries[*f].clone(),
            Label::Block(..)
            | Label::Local(..)
            | Label::Commit(..)
            | Label::YieldCommit(..)
            | Label::Resume(..)
            | Label::Checkpoint(..) => self.labels[label].clone(),
            Label::Start(start) => start.name().to_string(),
        }
    }

    /// Where a word of a frame is: its workspace's label and its offset there.
    #[must_use]
    pub fn place(&self, slot: SlotRef) -> (&str, u32) {
        let ws = &self.workspaces[slot.instance];
        (&ws.label, ws.offset(slot.slot) + u32::from(slot.word))
    }
}

#[cfg(test)]
mod tests {
    use super::*;
    use crate::lir::{CallHeader, FrameSlotInfo, SlotUse};

    fn frame(header: Option<CallHeader>, words: &[u8]) -> Frame {
        Frame {
            header,
            scratch: 0,
            committed: Vec::new(),
            slots: words
                .iter()
                .map(|&words| FrameSlotInfo {
                    words,
                    what: SlotUse::Temp,
                })
                .collect(),
        }
    }

    fn slot(i: usize) -> FrameSlot {
        FrameSlot::Mir(SlotId::new(i))
    }

    #[test]
    fn a_sub_has_its_return_address_and_value_first() {
        let ws = Workspace::new("W".into(), &frame(Some(CallHeader { ret_words: 1 }), &[1, 1]));
        assert_eq!(ws.offset(FrameSlot::ReturnAddress), 0);
        assert_eq!(ws.offset(FrameSlot::ReturnValue), 1);
        assert_eq!((ws.offset(slot(0)), ws.offset(slot(1))), (2, 3));
        assert_eq!(ws.words, 4);
    }

    #[test]
    fn a_sub_with_no_value_has_no_return_value_word() {
        let ws = Workspace::new("W".into(), &frame(Some(CallHeader { ret_words: 0 }), &[1]));
        assert_eq!(ws.ret_value, None);
        assert_eq!(ws.offset(slot(0)), 1);
        assert_eq!(ws.words, 2);
    }

    #[test]
    fn a_state_has_no_header() {
        let ws = Workspace::new("W".into(), &frame(None, &[1, 1]));
        assert_eq!(ws.ret_address, None);
        assert_eq!(ws.offset(slot(0)), 0);
        assert_eq!(ws.words, 2);
    }

    #[test]
    fn offsets_are_a_running_sum_of_sizes() {
        let ws = Workspace::new("W".into(), &frame(Some(CallHeader { ret_words: 2 }), &[2, 1, 2]));
        assert_eq!(ws.offset(FrameSlot::ReturnValue), 1);
        assert_eq!((ws.offset(slot(0)), ws.offset(slot(1)), ws.offset(slot(2))), (3, 5, 6));
        assert_eq!(ws.words, 8);
    }

    #[test]
    #[should_panic(expected = "isn't in")]
    fn a_state_has_no_return_address() {
        let _ = Workspace::new("W".into(), &frame(None, &[1])).offset(FrameSlot::ReturnAddress);
    }
}
