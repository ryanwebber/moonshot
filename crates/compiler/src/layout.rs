//! Layout: where everything goes. Each body instance gets an entry label and a static workspace in
//! erasable memory; each bank of fixed memory a program's code is in gets its pools, of the
//! constants, save routines' CADRs and far pairs its code names (crate::banks).
//!
//! A sub's workspace is its return address, its return value (if it has one), then its MIR slots
//! in order, parameters first, then the scratch words lowering uses. A state's is just its slots and
//! scratch, since it's never called. Each part takes as many words as its type needs. There's no
//! overlay yet: every workspace is its own.
//!
//! All of it goes in the program's unswitched erasable, after the template's test words and the
//! scheduler's words: [`Erasable`] counts it, and more than fits is an error (E0818).

use std::collections::HashMap;

use agc::arith::Words;
use syntax::index::{Idx, IndexVec};

use crate::{
    banks::{Bank, Placement},
    lir::{ConstId, Context, Frame, FrameSlot, InstanceId, Item, Label, Lir, SlotRef, Writer},
    mir::{BodyKind, SlotId},
    symbol::Symbol,
};

/// A job's slot: its core set, 16 words (docs/runtime.md section 2).
pub const SLOT_WORDS: u32 = 16;

/// A task's timer entry: due time, armed word, link and restart count (runtime/sched/timers.agc).
pub const TASK_WORDS: u32 = 5;

/// What a program takes of its unswitched erasable ([`agc::runtime::PROGRAM_ERASABLE`]), in the
/// order the template allocates it.
#[derive(Debug, Clone, Copy, PartialEq, Eq)]
pub struct Erasable {
    /// The template's words for tests: `ASSRTVAL`, `TESTW0` to `TESTW15`, `TESTEND` and
    /// `TESTFAIL`.
    pub tests: u32,
    /// The scheduler's words: each job's resume word, save-pending word, restart count, slot and
    /// staged requests, each task's timer entry, the tasks' staged requests, and the interrupt
    /// context's save-pending word.
    pub scheduler: u32,
    /// Every state's and sub's workspace, arms' and waits' too.
    pub workspaces: u32,
    /// Each module-level `var`, and its writer's working copy of it.
    pub vars: u32,
}

/// Whose part of [`Erasable`] a [`RootErasable`] is: a job's, or the tasks', which share the
/// interrupt context.
#[derive(Debug, Clone, PartialEq, Eq)]
pub enum RootName {
    Job(Symbol),
    Tasks(Vec<Symbol>),
}

/// One context's part of [`Erasable`]: what a job's row and code take, or what the tasks' rows and
/// their shared code do. The rest is the program's: the test words, the interrupt context's
/// save-pending word and the `var`s themselves.
#[derive(Debug, Clone, PartialEq, Eq)]
pub struct RootErasable {
    pub root: RootName,
    /// The workspaces of its copies of states and subs.
    pub workspaces: u32,
    /// A job's resume word, save-pending word, restart count, slot and staged requests; the
    /// tasks' timer entries and staged requests.
    pub scheduler: u32,
    /// Its working copies of the `var`s it writes.
    pub copies: u32,
}

impl RootErasable {
    #[must_use]
    pub fn total(&self) -> u32 {
        self.workspaces + self.scheduler + self.copies
    }
}

impl Erasable {
    /// The template's test words (program.agc.in; a test below checks the count).
    pub const TESTS: u32 = 19;
    /// The words there are.
    pub const AVAILABLE: u32 = (agc::runtime::PROGRAM_ERASABLE.end - agc::runtime::PROGRAM_ERASABLE.start) as u32;

    #[must_use]
    pub fn of(lir: &Lir) -> Self {
        Erasable {
            tests: Self::TESTS,
            scheduler: 1 + Self::by_root(lir).iter().map(|root| root.scheduler).sum::<u32>(),
            workspaces: lir.instances.iter().map(|body| body.frame.words()).sum(),
            vars: lir
                .globals
                .iter()
                .map(|g| u32::from(g.words) * (1 + u32::from(g.writer.is_some())))
                .sum(),
        }
    }

    #[must_use]
    pub fn total(&self) -> u32 {
        self.tests + self.scheduler + self.vars + self.workspaces
    }

    /// Each job's part, in job table order, then the tasks', if there are tasks.
    #[must_use]
    pub fn by_root(lir: &Lir) -> Vec<RootErasable> {
        let workspaces = |context| {
            lir.instances
                .iter()
                .filter(|body| body.context == context)
                .map(|body| body.frame.words())
                .sum()
        };
        let copies = |of: &dyn Fn(Writer) -> bool| {
            lir.globals
                .iter()
                .filter(|g| g.writer.is_some_and(of))
                .map(|g| u32::from(g.words))
                .sum()
        };
        let jobs = lir.jobs.iter().map(|job| RootErasable {
            root: RootName::Job(job.name),
            workspaces: workspaces(Context::Job(job.row)),
            scheduler: 3 + SLOT_WORDS + lir.staging_words(&job.staging),
            copies: copies(&|w| w == Writer::Job(job.row)),
        });
        let tasks = (!lir.tasks.is_empty()).then(|| RootErasable {
            root: RootName::Tasks(lir.tasks.iter().map(|task| task.name).collect()),
            workspaces: workspaces(Context::Interrupt),
            scheduler: TASK_WORDS * u32::try_from(lir.tasks.len()).expect("a few tasks") + lir.staging_words(&lir.interrupt),
            copies: copies(&|w| matches!(w, Writer::Task(_))),
        });
        jobs.chain(tasks).collect()
    }

    /// The first instance whose workspace doesn't fit, if one doesn't: workspaces go in instance
    /// order after the rest.
    #[must_use]
    pub fn first_past_the_end(lir: &Lir) -> Option<InstanceId> {
        let before = Self::of(lir);
        let mut used = before.tests + before.scheduler + before.vars;
        lir.instances.iter_enumerated().find_map(|(id, body)| {
            used += body.frame.words();
            (used > Self::AVAILABLE).then_some(id)
        })
    }
}

/// A bank's pools, after its code: what each entry's offset is from the pool's label.
#[derive(Debug, Clone, Default)]
pub struct Pools {
    /// Each constant's offset from `CONSTSnn`: a pair takes two words.
    pub consts: HashMap<ConstId, u32>,
    /// Each save routine's CADR's offset from `CADRSnn`.
    pub cadrs: HashMap<Label, u32>,
    /// Each far pair's offset from `FARSnn`, two words a pair.
    pub fars: HashMap<InstanceId, u32>,
}

/// The label of bank `bank`'s pool `pool` (`CONSTS`, `CADRS` or `FARS`): `CONSTS05`.
#[must_use]
pub fn pool_label(pool: &str, bank: Bank) -> String {
    format!("{pool}{bank:02o}")
}

pub struct Layout {
    pub entries: IndexVec<InstanceId, String>,
    /// The name of each block and local label something jumps to, numbered through the program.
    /// Labels at one place share a name.
    pub labels: HashMap<Label, String>,
    pub workspaces: IndexVec<InstanceId, Workspace>,
    /// Each bank's pools, by the bank's number.
    pub pools: HashMap<Bank, Pools>,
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
                let ra = place(u32::from(header.ret_address_words()));
                let rv = (header.ret_words > 0).then(|| place(u32::from(header.ret_words)));
                (Some(ra), rv)
            }
            None => (None, None),
        };
        let slots = frame.slots.iter().map(|s| place(u32::from(s.words))).collect();
        let scratch = (frame.scratch > 0).then(|| place(u32::from(frame.scratch)));
        Workspace {
            label,
            ret_address,
            ret_value,
            slots,
            scratch,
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
        };
        offset.unwrap_or_else(|| panic!("compiler bug: {slot:?} isn't in {}", self.label))
    }
}

impl Layout {
    #[must_use]
    pub fn new(lir: &Lir, placement: &Placement) -> Self {
        let mut entries = IndexVec::new();
        let mut workspaces = IndexVec::new();
        let mut labels = HashMap::new();
        let mut named = 0;
        let mut checkpoints = 0;
        let mut saves = 0;
        for (id, body) in lir.instances.iter_enumerated() {
            // yaYUL labels are at most 8 characters: a letter and seven hex digits.
            let prefix = match body.kind {
                BodyKind::State => 'S',
                BodyKind::Sub => 'F',
                BodyKind::Run => 'R',
            };
            entries.push(format!("{prefix}{:07X}", id.index()));
            workspaces.push(Workspace::new(format!("W{:07X}", id.index()), &body.frame));
            // Labels with no instruction between them mark one place, so they share a name:
            // yaYUL takes one label a line.
            let mut here: Option<String> = None;
            for item in &body.items {
                match item {
                    Item::Label(Label::Entry(_)) => here = Some(entries[id].clone()),
                    // Nothing jumps to a save routine but `SAVE`, which follows its CADR.
                    Item::Label(label @ Label::Save(..)) => {
                        saves += 1;
                        let name = format!("V{:07X}", saves - 1);
                        labels.insert(*label, name.clone());
                        here = Some(name);
                    }
                    Item::Label(label @ (Label::Block(..) | Label::Local(..))) => {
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
                    Item::Insn { .. } | Item::Data(_) => here = None,
                }
            }
        }
        let pools = placement
            .banks
            .iter()
            .map(|code| {
                let mut next = 0;
                let consts = code
                    .consts
                    .iter()
                    .map(|&k| {
                        let at = next;
                        next += match lir.consts[k] {
                            Words::Single(_) => 1,
                            Words::Double(_) => 2,
                        };
                        (k, at)
                    })
                    .collect();
                let cadrs = code.cadrs.iter().copied().zip(0..).collect();
                let fars = code.fars.iter().copied().zip((0..).step_by(2)).collect();
                (code.bank, Pools { consts, cadrs, fars })
            })
            .collect();
        Layout {
            entries,
            labels,
            workspaces,
            pools,
        }
    }

    /// A label's name in the assembly.
    #[must_use]
    pub fn name(&self, label: &Label) -> String {
        match label {
            Label::Entry(f) => self.entries[*f].clone(),
            Label::Block(..) | Label::Local(..) | Label::Save(..) | Label::Checkpoint(..) => self.labels[label].clone(),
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
        let ws = Workspace::new(
            "W".into(),
            &frame(
                Some(CallHeader {
                    ret_words: 1,
                    far: false,
                }),
                &[1, 1],
            ),
        );
        assert_eq!(ws.offset(FrameSlot::ReturnAddress), 0);
        assert_eq!(ws.offset(FrameSlot::ReturnValue), 1);
        assert_eq!((ws.offset(slot(0)), ws.offset(slot(1))), (2, 3));
        assert_eq!(ws.words, 4);
    }

    #[test]
    fn a_sub_with_no_value_has_no_return_value_word() {
        let ws = Workspace::new(
            "W".into(),
            &frame(
                Some(CallHeader {
                    ret_words: 0,
                    far: false,
                }),
                &[1],
            ),
        );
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
        let ws = Workspace::new(
            "W".into(),
            &frame(
                Some(CallHeader {
                    ret_words: 2,
                    far: false,
                }),
                &[2, 1, 2],
            ),
        );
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
