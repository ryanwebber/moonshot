//! Layout: where everything goes. Each body instance gets an entry label and a static workspace in
//! erasable memory; each bank of fixed memory a program's code is in gets its pools, of the
//! constants, save routines' CADRs and far pairs its code names (crate::banks).
//!
//! A sub's workspace is its return address, its return value (if it has one), then its MIR slots
//! in order, parameters first, then the scratch words lowering uses. A state's is just its slots and
//! scratch, since it's never called. Each part takes as many words as its type needs.
//!
//! Every workspace's parts are in one pool, `FRAMES`, each at its own offset there ([`Frames`]),
//! so that parts that never hold a value at once can share words: the overlay allocator
//! ([`overlay`]) gives the offsets, and the overlay verifier (crate::verify::overlay) checks them
//! in every build.
//!
//! It goes in the program's unswitched erasable, after the template's test words and the
//! scheduler's words: [`Erasable`] counts it, and more than fits is an error (E0818). While it
//! doesn't fit, jobs' own workspaces move to the switched banks' pools, `FRAMESn` for En
//! ([`Frames::laid_out`]).

pub mod overlay;

use std::collections::{BTreeMap, BTreeSet, HashMap};

use agc::arith::Words;
use syntax::index::{Idx, IndexVec};

use crate::{
    banks::{Bank, Placement},
    lir::{ConstId, Context, Frame, FrameSlot, InstanceId, Item, Label, Lir, Row, SlotRef, Writer},
    mir::{BodyKind, SlotId},
    symbol::Symbol,
};

/// A basic-code job's slot: `LOC`, `BANKSET` and its wake entry, 6 words (docs/runtime.md, the
/// job table). It switches only at a state entry or a loop head, holding nothing in A, L, Q or
/// `MPAC`.
pub const SLOT_WORDS: u32 = 6;

/// The slot of a job that calls the interpreter ([`Lir::slot_words`]), which can switch between
/// any two interpretive ops: the rest of the core set (`MPAC`, the push-down pointer) and its
/// 43-word work area, where `FIXLOC` points while it runs.
pub const INTERP_SLOT_WORDS: u32 = 59;

/// A task's timer entry: due time, armed word, link and restart count (runtime/sched/timers.agc).
pub const TASK_WORDS: u32 = 5;

/// `SPSIN`'s temporaries, `TEMK` and `SQ` (`crate::emit::SPSIN_ERASABLE`).
pub const SPSIN_ERASABLE: u32 = 2;

/// What a program takes of its unswitched erasable ([`agc::runtime::PROGRAM_ERASABLE`]), in the
/// order the template allocates it.
#[derive(Debug, Clone, PartialEq, Eq)]
pub struct Erasable {
    /// The test words the program's code names ([`Lir::test_words`]): none in a program that
    /// uses no `$tests`.
    pub tests: u32,
    /// `SPSIN`'s temporaries, `TEMK` and `SQ`, in a program that calls it ([`Lir::calls_spsin`]).
    pub spsin: u32,
    /// The scheduler's words: each job's resume word, save-pending word, restart count, slot and
    /// staged requests, each task's timer entry, the tasks' staged requests, the interrupt
    /// context's save-pending word, the select's two row masks, `SELTODO` and `SELSTOP`, and the ready
    /// word, `RDYW`.
    pub scheduler: u32,
    /// Every state's and sub's workspace, arms' and waits' too: the words of `FRAMES`.
    pub workspaces: u32,
    /// What the workspaces would take with no overlay: the sum of their sizes.
    pub unshared: u32,
    /// Each module-level `var`, and its writer's working copy of it.
    pub vars: u32,
    /// The words of each switched bank's workspaces, which unswitched erasable doesn't hold.
    pub switched: BTreeMap<u8, u32>,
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
    /// The switched bank its states' and subs' workspaces are in, if they're in one.
    pub ebank: Option<u8>,
    /// The words of `FRAMES` its copies of states and subs take.
    pub workspaces: u32,
    /// The words its states (or the tasks' `run`s) take, and what they'd take with no overlay.
    pub states: (u32, u32),
    /// The words its subs take, and what they'd take with no overlay.
    pub subs: (u32, u32),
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

/// What a program's jobs take of `FRAMES` (rule 5): the words their workspaces cover, what
/// those workspaces would take with no overlay, and how many of the words other programs' jobs
/// also take, which programs that never run together save.
#[derive(Debug, Clone, PartialEq, Eq)]
pub struct ProgramErasable {
    pub program: Symbol,
    pub jobs: Vec<Symbol>,
    pub workspaces: u32,
    /// The sum of its jobs' workspaces' sizes.
    pub unshared: u32,
    pub shared: u32,
}

impl Erasable {
    /// The words there are.
    pub const AVAILABLE: u32 = (agc::runtime::PROGRAM_ERASABLE.end - agc::runtime::PROGRAM_ERASABLE.start) as u32;

    #[must_use]
    pub fn of(lir: &Lir, frames: &Frames) -> Self {
        Erasable {
            tests: lir.test_words().words(),
            spsin: if lir.calls_spsin() { SPSIN_ERASABLE } else { 0 },
            scheduler: 2
                + 2 * u32::try_from(lir.select_words()).expect("a few words")
                + Self::by_root(lir, frames).iter().map(|root| root.scheduler).sum::<u32>(),
            workspaces: frames.words,
            switched: frames.switched.clone(),
            unshared: lir.instances.iter().map(|body| body.frame.words()).sum(),
            vars: lir.globals.iter().map(|g| u32::from(g.words) * (1 + u32::from(g.copy))).sum(),
        }
    }

    #[must_use]
    pub fn total(&self) -> u32 {
        self.tests + self.spsin + self.scheduler + self.vars + self.workspaces
    }

    /// What [`Erasable::total`] would be with no overlay.
    #[must_use]
    pub fn unshared_total(&self) -> u32 {
        self.total() - self.workspaces + self.unshared
    }

    /// Each job's part, in job table order, then the tasks', if there are tasks.
    #[must_use]
    pub fn by_root(lir: &Lir, frames: &Frames) -> Vec<RootErasable> {
        // The distinct words of `FRAMES` the bodies `which` picks take, and the sum of their sizes.
        let words = |which: &dyn Fn(InstanceId, &crate::lir::LirBody) -> bool| {
            let bodies = || lir.instances.iter_enumerated().filter(|&(id, body)| which(id, body));
            let words: BTreeSet<(Option<u8>, u32)> = bodies().flat_map(|(id, _)| frames.workspaces[id].keys()).collect();
            let unshared = bodies().map(|(_, body)| body.frame.words()).sum();
            (u32::try_from(words.len()).expect("a pool's worth"), unshared)
        };
        // A shared sub's workspace counts in each job that calls it.
        let runs_in = lir.runs_in();
        let runs = |id: InstanceId, context: Context| runs_in[id].contains(&context);
        let workspaces = |context| words(&|id, _| runs(id, context)).0;
        let states = |context| words(&|id, body| runs(id, context) && body.kind != BodyKind::Sub);
        let subs = |context| words(&|id, body| runs(id, context) && body.kind == BodyKind::Sub);
        let copies = |of: &dyn Fn(Writer) -> bool| {
            lir.globals
                .iter()
                .filter(|g| g.copy && g.writers.first().is_some_and(|&w| of(w)))
                .map(|g| u32::from(g.words))
                .sum()
        };
        let jobs = lir.jobs.iter().map(|job| RootErasable {
            root: RootName::Job(job.name),
            ebank: frames.ebanks.get(&job.row).copied(),
            workspaces: workspaces(Context::Job(job.row)),
            states: states(Context::Job(job.row)),
            subs: subs(Context::Job(job.row)),
            scheduler: 3 + lir.slot_words(job.row) + lir.staging_words(&job.staging),
            copies: copies(&|w| w == Writer::Job(job.row)),
        });
        let tasks = (!lir.tasks.is_empty()).then(|| RootErasable {
            root: RootName::Tasks(lir.tasks.iter().map(|task| task.name).collect()),
            ebank: None,
            workspaces: workspaces(Context::Interrupt),
            states: states(Context::Interrupt),
            subs: subs(Context::Interrupt),
            scheduler: TASK_WORDS * u32::try_from(lir.tasks.len()).expect("a few tasks") + lir.staging_words(&lir.interrupt),
            copies: copies(&|w| matches!(w, Writer::Task(_))),
        });
        jobs.chain(tasks).collect()
    }

    /// Each program that lists a job, in row order.
    #[must_use]
    pub fn by_program(lir: &Lir, frames: &Frames) -> Vec<ProgramErasable> {
        let runs_in = lir.runs_in();
        let of_jobs = |id: InstanceId, jobs: &dyn Fn(crate::lir::Row) -> bool| {
            runs_in[id].iter().any(|c| matches!(*c, Context::Job(row) if jobs(row)))
        };
        let words = |jobs: &dyn Fn(crate::lir::Row) -> bool| -> BTreeSet<(Option<u8>, u32)> {
            lir.instances
                .iter_enumerated()
                .filter(|&(id, _)| of_jobs(id, jobs))
                .flat_map(|(id, _)| frames.workspaces[id].keys())
                .collect()
        };
        lir.programs
            .iter()
            .filter(|p| !p.jobs.is_empty())
            .map(|p| {
                // Words shared with other programs' jobs, the overlay across programs (rule 5);
                // what it shares with a job in no program, `MAIN`, is rule 3's.
                let listed = |row| lir.programs.iter().any(|q| q.jobs.contains(&row));
                let own = words(&|row| p.jobs.contains(&row));
                let others = words(&|row| !p.jobs.contains(&row) && listed(row));
                ProgramErasable {
                    program: p.name,
                    jobs: p
                        .jobs
                        .iter()
                        .map(|&row| {
                            let job = lir.jobs.iter().find(|job| job.row == row);
                            job.expect("a job's row: the overlay verifier refuses a program listing another")
                                .name
                        })
                        .collect(),
                    workspaces: u32::try_from(own.len()).expect("a pool's worth"),
                    unshared: lir
                        .instances
                        .iter_enumerated()
                        .filter(|&(id, _)| of_jobs(id, &|row| p.jobs.contains(&row)))
                        .map(|(_, body)| body.frame.words())
                        .sum(),
                    shared: u32::try_from(own.intersection(&others).count()).expect("a pool's worth"),
                }
            })
            .collect()
    }

    /// The instance whose workspace is the first not to fit, if one doesn't: the one with the
    /// lowest word past the end. `FRAMES` goes after the rest.
    #[must_use]
    pub fn first_past_the_end(lir: &Lir, frames: &Frames) -> Option<InstanceId> {
        let before = Self::of(lir, frames);
        let room = Self::AVAILABLE.saturating_sub(before.tests + before.spsin + before.scheduler + before.vars);
        frames
            .workspaces
            .iter_enumerated()
            .filter(|(_, ws)| ws.ebank.is_none())
            .filter_map(|(id, ws)| ws.words().filter(|&w| w >= room).min().map(|w| (w, id)))
            .min()
            .map(|(_, id)| id)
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
    pub frames: Frames,
    /// Each bank's pools, by the bank's number.
    pub pools: HashMap<Bank, Pools>,
}

/// The label of the pool of every unswitched workspace's words.
pub const FRAMES: &str = "FRAMES";

/// The label of a pool: [`FRAMES`], or `FRAMESn` for the switched bank E*n*.
#[must_use]
pub fn pool_label_of(ebank: Option<u8>) -> String {
    match ebank {
        None => FRAMES.to_string(),
        Some(bank) => format!("{FRAMES}{bank}"),
    }
}

/// Where each instance's workspace is: in unswitched `FRAMES`, or in the pool of the switched bank
/// its job is in (proposal memory, 4.6), and how many words each pool takes.
#[derive(Debug, Clone, PartialEq, Eq)]
pub struct Frames {
    pub workspaces: IndexVec<InstanceId, Workspace>,
    /// The words of `FRAMES`, in unswitched erasable.
    pub words: u32,
    /// The switched bank of each job whose own workspaces are in one: all its states' and subs'.
    pub ebanks: BTreeMap<Row, u8>,
    /// The words of each switched bank's pool, `FRAMESn` for E*n*.
    pub switched: BTreeMap<u8, u32>,
}

impl Frames {
    /// Each workspace after the last, in instance order: nothing shares a word.
    #[must_use]
    pub fn sequential(lir: &Lir) -> Self {
        let mut words = 0;
        let workspaces = lir
            .instances
            .iter()
            .map(|body| {
                let ws = Workspace::new(words, &body.frame);
                words += body.frame.words();
                ws
            })
            .collect();
        Frames {
            workspaces,
            words,
            ebanks: BTreeMap::new(),
            switched: BTreeMap::new(),
        }
    }

    /// The overlay (crate::layout::overlay), with jobs' own workspaces moved to switched banks
    /// while unswitched erasable is short (proposal memory, 4.6): the switchable job that takes
    /// the most unswitched words first, to the first bank it fits in, until the rest fits or no
    /// job can move. With `spread`, for tests, every job that can goes in one, the next bank
    /// round in turn, so that switched erasable runs in every program test.
    #[must_use]
    pub fn laid_out(
        lir: &Lir,
        captures: &std::collections::HashSet<(crate::mir::BodyId, SlotId)>,
        spread: bool,
        mutation: Option<overlay::Mutation>,
    ) -> Self {
        let overlay = |ebanks: &BTreeMap<Row, u8>| Frames::overlaid(lir, captures, ebanks, mutation);
        let banks: Vec<u8> = agc::runtime::SWITCHED_ERASABLE.iter().map(|&(bank, _, _)| bank).collect();
        let mut ebanks = BTreeMap::new();
        let mut frames = overlay(&ebanks);
        // Moves `row` to the first of `banks` from `from` on whose pool it fits in.
        let move_job = |row: Row, from: usize, ebanks: &mut BTreeMap<Row, u8>, frames: &mut Frames| {
            for k in 0..banks.len() {
                ebanks.insert(row, banks[(from + k) % banks.len()]);
                let moved = overlay(ebanks);
                if moved.overfull().is_empty() {
                    *frames = moved;
                    return;
                }
            }
            ebanks.remove(&row);
        };
        let mut candidates = overlay::switchable(lir);
        if spread {
            for (k, &row) in candidates.iter().enumerate() {
                move_job(row, k, &mut ebanks, &mut frames);
            }
            return frames;
        }
        while Erasable::first_past_the_end(lir, &frames).is_some() {
            let unswitched = |row: Row| {
                let words: BTreeSet<u32> = lir
                    .instances
                    .iter_enumerated()
                    .filter(|(id, body)| body.context == Context::Job(row) && frames.workspaces[*id].ebank.is_none())
                    .flat_map(|(id, _)| frames.workspaces[id].words())
                    .collect();
                words.len()
            };
            // Largest first; the lowest row on ties.
            let Some(k) = (0..candidates.len()).max_by_key(|&k| (unswitched(candidates[k]), std::cmp::Reverse(k))) else {
                break;
            };
            if unswitched(candidates[k]) == 0 {
                break;
            }
            let row = candidates.remove(k);
            move_job(row, 0, &mut ebanks, &mut frames);
        }
        frames
    }

    /// The words of the switched bank `ebank` the program has (agc::runtime::SWITCHED_ERASABLE).
    #[must_use]
    pub fn switched_capacity(ebank: u8) -> u32 {
        let bank = agc::runtime::SWITCHED_ERASABLE.iter().find(|&&(bank, _, _)| bank == ebank);
        bank.unwrap_or_else(|| panic!("compiler bug: E{ebank} isn't a switched bank"))
            .2
    }

    /// The switched banks whose pools hold more than the bank has.
    #[must_use]
    pub fn overfull(&self) -> Vec<u8> {
        self.switched
            .iter()
            .filter(|&(&bank, &words)| words > Self::switched_capacity(bank))
            .map(|(&bank, _)| bank)
            .collect()
    }
}

/// A workspace: the offset in `FRAMES` of each part of a frame, and the frame's sizes.
#[derive(Debug, Clone, PartialEq, Eq)]
pub struct Workspace {
    /// The switched bank it's in, or `None` for unswitched `FRAMES`: its offsets are in that pool.
    pub ebank: Option<u8>,
    /// The return address's offset, for a sub.
    pub ret_address: Option<u32>,
    /// The return value's offset, for a sub that returns one.
    pub ret_value: Option<u32>,
    /// Each MIR slot's offset.
    pub slots: IndexVec<SlotId, u32>,
    /// The scratch words' offset, if the frame has any.
    pub scratch: Option<u32>,
    /// Each part's offset, as in [`Workspace::offset`], and its words.
    pub parts: Vec<(FrameSlot, u32, u8)>,
}

impl Workspace {
    /// Offsets as a running sum of the frame's parts, from `base`.
    #[must_use]
    pub fn new(base: u32, frame: &Frame) -> Self {
        let mut next = base;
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
        let mut ws = Workspace {
            ebank: None,
            ret_address,
            ret_value,
            slots,
            scratch,
            parts: Vec::new(),
        };
        ws.parts = frame_parts(frame)
            .map(|(slot, words)| (slot, ws.offset(slot), words))
            .collect();
        ws
    }

    /// Gives `slot` the words from `offset` on.
    pub fn move_part(&mut self, slot: FrameSlot, offset: u32) {
        match slot {
            FrameSlot::ReturnAddress => self.ret_address = Some(offset),
            FrameSlot::ReturnValue => self.ret_value = Some(offset),
            FrameSlot::Mir(s) => self.slots[s] = offset,
            FrameSlot::Scratch => self.scratch = Some(offset),
        }
        for part in &mut self.parts {
            if part.0 == slot {
                part.1 = offset;
            }
        }
    }

    /// The words of its pool it takes.
    pub fn words(&self) -> impl Iterator<Item = u32> + '_ {
        self.parts.iter().flat_map(|&(_, at, words)| at..at + u32::from(words))
    }

    /// The words it takes, each with its pool's bank: words of two pools are never one word.
    pub fn keys(&self) -> impl Iterator<Item = (Option<u8>, u32)> + '_ {
        self.words().map(|w| (self.ebank, w))
    }

    /// The label of its pool: `FRAMES`, or `FRAMES4` for E4.
    #[must_use]
    pub fn pool(&self) -> String {
        pool_label_of(self.ebank)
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
        offset.unwrap_or_else(|| panic!("compiler bug: {slot:?} isn't in the frame"))
    }
}

/// A frame's parts in order, with their words: the return address and value, the MIR slots
/// (those of no words too: an arm's parameters read in place), the scratch words.
pub fn frame_parts(frame: &Frame) -> impl Iterator<Item = (FrameSlot, u8)> + '_ {
    let header = frame.header.into_iter().flat_map(|h| {
        let rv = (h.ret_words > 0).then_some((FrameSlot::ReturnValue, h.ret_words));
        [Some((FrameSlot::ReturnAddress, h.ret_address_words())), rv]
            .into_iter()
            .flatten()
    });
    let slots = frame.slots.iter_enumerated().map(|(s, info)| (FrameSlot::Mir(s), info.words));
    let scratch = (frame.scratch > 0).then_some((FrameSlot::Scratch, frame.scratch));
    header.chain(slots).chain(scratch)
}

impl Layout {
    #[must_use]
    pub fn new(lir: &Lir, placement: &Placement, frames: Frames) -> Self {
        let mut entries = IndexVec::new();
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
                    Item::Insn { .. } | Item::Data(_) | Item::Cadr(_) | Item::Interp(_) => here = None,
                    Item::Fits => {}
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
            frames,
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

    /// Where a word of a frame is: its offset in `FRAMES`.
    #[must_use]
    pub fn place(&self, slot: SlotRef) -> u32 {
        self.frames.workspaces[slot.instance].offset(slot.slot) + u32::from(slot.word)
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
            0,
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
        assert_eq!(ws.words().count(), 4);
    }

    #[test]
    fn a_sub_with_no_value_has_no_return_value_word() {
        let ws = Workspace::new(
            0,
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
        assert_eq!(ws.words().count(), 2);
    }

    #[test]
    fn a_state_has_no_header() {
        let ws = Workspace::new(0, &frame(None, &[1, 1]));
        assert_eq!(ws.ret_address, None);
        assert_eq!(ws.offset(slot(0)), 0);
        assert_eq!(ws.words().count(), 2);
    }

    #[test]
    fn offsets_are_a_running_sum_of_sizes() {
        let ws = Workspace::new(
            0,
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
        assert_eq!(ws.words().count(), 8);
    }

    #[test]
    #[should_panic(expected = "isn't in")]
    fn a_state_has_no_return_address() {
        let _ = Workspace::new(0, &frame(None, &[1])).offset(FrameSlot::ReturnAddress);
    }
}
