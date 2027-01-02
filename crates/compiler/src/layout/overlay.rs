//! The overlay allocator (proposal memory, 4.2): gives the workspace parts of one context offsets
//! that share words where its rules say no two of them can hold a value at once. It works from the
//! bodies' names, the call graph and, within a sub, where each slot's uses fall, not from
//! liveness: the overlay verifier (crate::verify::overlay) works out liveness itself and checks
//! the result.
//!
//! Within a context, two parts interfere, and get words of their own, when:
//! - they are of one body: a state's parameters are restart-live through its body and its saves,
//!   so nothing in it takes their words. Its locals and temporaries, and a sub's or a task's, are
//!   the exception: the items between a slot's first and last use, widened over each loop they
//!   meet, hold all its values, so two whose spans don't meet share words (rule 1b). A restart
//!   resumes a state at its entry, before every span, or reruns a save routine, whose slots get
//!   no span; a task runs again from its start;
//! - their bodies are on one call chain (rule 2): a sub runs while every body that calls it,
//!   directly or not, holds its values, and the call graph is acyclic (E0105), so the
//!   workspaces stack;
//! - one body's code names the other's part: a save routine writes the target state's parameters
//!   from the old state's words, which a restart in it reads again (save inputs, rule 1);
//! - one is a capture: a caller's slot an arm reads in place (or the pending return it hands on),
//!   which stays live while the wait, the arm and whatever they reach run. A capture gets words
//!   of its own in its context.
//!
//! So a job's states share one union (rule 1), and so do subs no chain joins. The interrupt
//! context, which every task shares, is one context: its tasks run one at a time to their end,
//! and overlay as a job's states do.
//!
//! Parts of different contexts interfere unless the rules below let them share:
//! - a task's part never shares a job's (rule 4): an interrupt can come between any two of a
//!   job's instructions;
//! - two jobs can share words if they never run together (rule 5): both are in programs and no
//!   program lists both. A select stops the rows the new program doesn't list before the save
//!   that applies it returns, and a start of a job the selected program doesn't list is refused,
//!   while a job in no program can run in any. An ended row's workspace holds nothing a start
//!   reads, since a job begins at its start state, which has no parameters. A capture is the
//!   exception, and shares with no other job: an exit's dispatch picks its arm by a word the
//!   verifier doesn't follow, so to it every arm of a shared state with exits (`wait_until`) is
//!   reachable from each of its callers, the start too, and the captures those arms read look
//!   live at the job's start;
//! - two jobs that run together can share the parts of yield-free subs (rule 3): a sub that
//!   nothing it reaches yields, saves or captures holds values only between its call and its
//!   return, and lowering copies the arguments in right before the call and the result out right
//!   after, so no switch to another job falls while they're held. A parameter read by reference
//!   has no words: it is the caller's, a part of the caller's job.
//!
//! - a shared sub (`Context::Shared`, one copy for every job that calls it, yield-free by
//!   construction) is a part of each job that calls it: within a calling job, its parts interfere
//!   as within that job's context; against another job's part, as a yield-free sub's of each of
//!   its other callers (rule 3, and captures and rule 5 as above). Its parts never share with
//!   each other's across contexts, since it is one context.
//!
//! A job whose words another context's code names (a task's `$core::*` on a job's word, say)
//! shares nothing with other jobs.
//!
//! Parts take offsets greedily, largest first and yield-free subs' last, each the lowest offset
//! clear of every part it interferes with that is placed already (architecture 5.8):
//! deterministic, in body and instance order on ties.

use std::collections::{BTreeMap, BTreeSet, HashMap, HashSet};

use agc::{isa::Op, runtime::Symbol};
use syntax::index::IndexVec;

use super::{Frames, Workspace, frame_parts};
use crate::{
    lir::{Context, FrameSlot, InstanceId, Item, Label, Lir, Operand, ProgramRow, Row, SlotUse},
    mir::{BodyId, BodyKind, Mir, SlotId},
};

/// A rule broken on purpose, for tests (memory.md 5): the layout is wrong in that one way, so the
/// overlay verifier must reject it and, with the verifier off, the program must fail at run time.
#[derive(Debug, Clone, Copy, PartialEq, Eq)]
pub enum Mutation {
    /// Each state's first temporary takes its first parameter's words (the restart rule).
    ParamToTemporary,
    /// In each save routine, the first parameter it writes takes the words of an old state's slot
    /// it reads after (save inputs).
    SaveInputToTarget,
    /// Each context's first capture shares its words with the first temporary of a sub in that
    /// context (captures).
    CaptureToSub,
    /// Tasks' parts don't interfere with jobs' (rule 4).
    TaskOverJob,
    /// Two jobs both in programs share words, captures too, as if no program listed both (rule 5).
    JobOverJob,
    /// Every job part counts as a yield-free sub's, so jobs that run together share words their
    /// yields hold (rule 3).
    YieldLiveOverJob,
    /// A shared sub's parts interfere with a calling job's only on a call chain, as if no other job
    /// called it while this one may switch away.
    SharedOverJob,
    /// No call chain makes two bodies interfere, so each sub can take its callers' words, on every
    /// chain at once (rule 2).
    CalleeOverCaller,
    /// One body's parts don't interfere with each other, so its temporaries share (rule 1).
    TemporaryOverTemporary,
}

/// What the allocator needs from MIR: the slots arms read in place (crate::mir::Body::in_place).
#[must_use]
pub fn captures(mir: &Mir) -> HashSet<(BodyId, SlotId)> {
    mir.bodies
        .iter()
        .flat_map(|body| body.in_place.iter().map(|at| (at.body, at.slot)))
        .collect()
}

/// A part to place: a word count, and what it interferes with.
struct Part {
    instance: InstanceId,
    slot: FrameSlot,
    words: u32,
    pinned: bool,
    /// A yield-free sub's: it holds a value only between a call and its return (rule 3).
    transient: bool,
}

impl Frames {
    /// The overlay of `lir`'s workspaces, by the rules above; `captures` from [`captures`].
    #[must_use]
    pub fn overlaid(
        lir: &Lir,
        captures: &HashSet<(BodyId, SlotId)>,
        ebanks: &BTreeMap<Row, u8>,
        mutation: Option<Mutation>,
    ) -> Self {
        let ebank = |id: InstanceId| match lir.instances[id].context {
            Context::Job(row) => ebanks.get(&row).copied(),
            Context::Interrupt | Context::Shared => None,
        };
        let reach = reach(lir);
        let on_chain = |a: InstanceId, b: InstanceId| match mutation {
            Some(Mutation::TemporaryOverTemporary) if a == b => false,
            Some(Mutation::CalleeOverCaller) => a == b,
            _ => a == b || reach[a].contains(&b) || reach[b].contains(&a),
        };
        let named = named(lir);
        let context = |id: InstanceId| lir.instances[id].context;
        let crossing: HashSet<InstanceId> = named
            .iter()
            .filter(|&&(owner, _, namer)| crosses(context(owner), context(namer)))
            .flat_map(|&(owner, _, namer)| [owner, namer])
            .collect();
        let runs_in = lir.runs_in();
        let transient = transient(lir, &reach, captures, &crossing);
        let spans = spans(lir, &named);
        // Rule 1b: two of one body's locals or temporaries whose spans don't meet.
        let apart = |p: &Part, q: &Part| {
            p.instance == q.instance
                && match (spans.get(&(p.instance, p.slot)), spans.get(&(q.instance, q.slot))) {
                    (Some(a), Some(b)) => a.1 < b.0 || b.1 < a.0,
                    _ => false,
                }
        };
        let mut contexts: BTreeMap<Context, Vec<Part>> = BTreeMap::new();
        for (id, body) in lir.instances.iter_enumerated() {
            for (slot, words) in frame_parts(&body.frame).filter(|&(_, words)| words > 0) {
                let pinned =
                    body.kind == BodyKind::State && matches!(slot, FrameSlot::Mir(s) if captures.contains(&(body.body, s)));
                contexts.entry(body.context).or_default().push(Part {
                    instance: id,
                    slot,
                    words: u32::from(words),
                    pinned,
                    transient: transient[id] || mutation == Some(Mutation::YieldLiveOverJob),
                });
            }
        }
        let together = together(lir, &named, mutation);
        // A capture shares with no other job (rule 5); the mutation drops that too.
        let capture_apart = |p: &Part, q: &Part| (p.pinned || q.pinned) && mutation != Some(Mutation::JobOverJob);
        // Words of two pools are never one word.
        let interferes = |p: &Part, q: &Part| {
            ebank(p.instance) == ebank(q.instance)
                && match (context(p.instance), context(q.instance)) {
                    (a, b) if a == b => {
                        p.pinned
                            || q.pinned
                            || (on_chain(p.instance, q.instance) && !apart(p, q))
                            || named.contains(&(p.instance, p.slot, q.instance))
                            || named.contains(&(q.instance, q.slot, p.instance))
                    }
                    (Context::Job(a), Context::Job(b)) => {
                        (together(a, b) || capture_apart(p, q)) && !(p.transient && q.transient)
                    }
                    (Context::Shared, Context::Job(x)) | (Context::Job(x), Context::Shared) => {
                        let (s, q) = if context(p.instance) == Context::Shared {
                            (p, q)
                        } else {
                            (q, p)
                        };
                        // In `x`'s own calls, as within a context; while another job calls it,
                        // as between jobs, every caller's copy a part of that job's.
                        on_chain(s.instance, q.instance)
                            || named.contains(&(p.instance, p.slot, q.instance))
                            || named.contains(&(q.instance, q.slot, p.instance))
                            // The mutation drops it only for the sub's own callers, so that what
                            // it breaks is a job that calls it, not one that never runs it.
                            || (mutation != Some(Mutation::SharedOverJob)
                                || !runs_in[s.instance].contains(&Context::Job(x)))
                                && runs_in[s.instance].iter().any(|&c| match c {
                                    Context::Job(y) if y != x => (together(x, y) || q.pinned) && !q.transient,
                                    _ => false,
                                })
                    }
                    (Context::Interrupt, _) | (_, Context::Interrupt) => mutation != Some(Mutation::TaskOverJob),
                    (Context::Shared, Context::Shared) => unreachable!("one context"),
                }
        };

        let mut parts: Vec<&Part> = contexts.values().flatten().collect();
        // Biggest first, transients last, into the gaps the rest leave; each sub's copies one
        // after another, so the copies of a yield-free sub land on the same words.
        parts.sort_by_key(|p| {
            (
                p.transient,
                std::cmp::Reverse(p.words),
                lir.instances[p.instance].body,
                p.instance,
            )
        });
        let mut workspaces: IndexVec<InstanceId, Workspace> = lir
            .instances
            .iter_enumerated()
            .map(|(id, body)| Workspace {
                ebank: ebank(id),
                ..Workspace::new(0, &body.frame)
            })
            .collect();
        let mut placed: Vec<(&Part, u32)> = Vec::new();
        let mut words = 0;
        // Every bank a job is in has a pool, even an empty one: its resume table names it.
        let mut switched: BTreeMap<u8, u32> = ebanks.values().map(|&bank| (bank, 0)).collect();
        for part in parts {
            let at = lowest_clear(
                part.words,
                placed
                    .iter()
                    .filter(|(other, _)| interferes(part, other))
                    .map(|&(other, at)| (at, at + other.words)),
            );
            workspaces[part.instance].move_part(part.slot, at);
            placed.push((part, at));
            let top = match ebank(part.instance) {
                None => &mut words,
                Some(bank) => switched.entry(bank).or_default(),
            };
            *top = (*top).max(at + part.words);
        }
        let mut frames = Frames {
            workspaces,
            words,
            ebanks: ebanks.clone(),
            switched,
        };
        if let Some(mutation) = mutation {
            mutate(lir, &mut frames, &contexts, mutation);
        }
        frames
    }
}

/// The items from the first use to the last of each local and temporary of a body (rule 1b),
/// widened over every loop it meets: on a path from a write to a read, the code between the two
/// and any loop the path goes round, so no value of the slot lives outside the span. Two
/// temporaries whose spans don't meet never hold a value at once.
///
/// A state's and a task's code restarts too: at the body's entry, where a path to a temporary's
/// read passes its write, or at a save routine's top while its save is pending, rerunning the
/// routine. So a slot a save routine names gets no span, and the routines, which are entered by
/// `TC SAVE` and return past it, touch no slot that has one. A part another body's code names
/// (a slot a callee reads by reference) gets no span, and nor does one whose words the verifier
/// finds live at the body's start or at a restart's resume point
/// ([`live_at_starts`](crate::verify::overlay::live_at_starts)): some path reads it before the
/// span begins, as an exchange's old value into a register that `LIMIT` may read. The poison's
/// writes at the entry (`LirBody::poisoned`) aren't uses: they go where the words hold nothing
/// yet.
fn spans(lir: &Lir, named: &HashSet<(InstanceId, FrameSlot, InstanceId)>) -> HashMap<(InstanceId, FrameSlot), (usize, usize)> {
    let mut spans = HashMap::new();
    let Some(live) = crate::verify::overlay::live_at_starts(lir) else {
        return spans;
    };
    for (id, body) in lir.instances.iter_enumerated() {
        let at: HashMap<Label, usize> = body
            .items
            .iter()
            .enumerate()
            .filter_map(|(i, item)| match item {
                Item::Label(label) => Some((*label, i)),
                _ => None,
            })
            .collect();
        // Each backward jump, as the items it goes round. A save's CADR isn't a jump: its routine
        // touches no spanned slot.
        let loops: Vec<(usize, usize)> = body
            .items
            .iter()
            .enumerate()
            .filter_map(|(i, item)| {
                match item {
                    Item::Insn {
                        operand: Operand::Label(label),
                        ..
                    } => Some(label),
                    Item::Cadr(label) if !matches!(label, Label::Save(..)) => Some(label),
                    _ => None,
                }
                .and_then(|label| at.get(label))
                .filter(|&&to| to <= i)
                .map(|&to| (to, i))
            })
            .collect();
        let mut of: HashMap<FrameSlot, (usize, usize)> = HashMap::new();
        let mut saved: HashSet<FrameSlot> = HashSet::new();
        let mut in_save = false;
        for (i, item) in body.items.iter().enumerate() {
            match item {
                Item::Label(Label::Save(..)) => in_save = true,
                Item::Label(Label::Entry(_) | Label::Block(..) | Label::Checkpoint(..)) => in_save = false,
                _ => {}
            }
            if body.poisoned.contains(&i) {
                continue;
            }
            let operands: Vec<&Operand> = match item {
                Item::Insn { operand, .. } => vec![operand],
                Item::Interp(region) => region.ops.iter().filter_map(|op| op.operand()).collect(),
                _ => continue,
            };
            for operand in operands {
                if let Operand::Slot(slot) = operand
                    && slot.instance == id
                {
                    if in_save {
                        saved.insert(slot.slot);
                    }
                    of.entry(slot.slot).and_modify(|span| span.1 = i).or_insert((i, i));
                }
            }
        }
        for (slot, mut span) in of {
            let FrameSlot::Mir(s) = slot else { continue };
            let local = !matches!(body.frame.slots[s].what, SlotUse::Param(_));
            if !local
                || saved.contains(&slot)
                || live.contains(&(id, slot))
                || named.iter().any(|&(owner, part, _)| owner == id && part == slot)
            {
                continue;
            }
            while let Some(&(to, from)) = loops
                .iter()
                .find(|&&(to, from)| to <= span.1 && from >= span.0 && (to < span.0 || from > span.1))
            {
                span = (span.0.min(to), span.1.max(from));
            }
            spans.insert((id, slot), span);
        }
    }
    spans
}

/// (part, the body naming it) for each part another body's code names.
fn named(lir: &Lir) -> HashSet<(InstanceId, FrameSlot, InstanceId)> {
    let mut named = HashSet::new();
    for (id, body) in lir.instances.iter_enumerated() {
        for item in &body.items {
            if let Item::Insn {
                operand: Operand::Slot(at),
                ..
            } = item
                && at.instance != id
            {
                named.insert((at.instance, at.slot, id));
            }
        }
    }
    named
}

/// The jobs whose own workspaces can go in a switched bank (proposal memory, 4.6), in row order:
/// those no other context's code names a word of, and whose code names no other context's. Every
/// other context runs with another `EBANK`: a task in E3, another job in its own.
#[must_use]
pub fn switchable(lir: &Lir) -> Vec<Row> {
    let context = |id: InstanceId| lir.instances[id].context;
    let crossing: HashSet<Context> = named(lir)
        .into_iter()
        .filter(|&(owner, _, namer)| crosses(context(owner), context(namer)))
        .flat_map(|(owner, _, namer)| [context(owner), context(namer)])
        .collect();
    lir.jobs
        .iter()
        .map(|job| job.row)
        .filter(|&row| !crossing.contains(&Context::Job(row)))
        .collect()
}

/// Whether code of one context naming a part of the other crosses between contexts: unless
/// they're one, or a job's and the shared subs', whose code runs in the job that calls them.
pub(crate) fn crosses(a: Context, b: Context) -> bool {
    match (a, b) {
        (Context::Job(_), Context::Shared) | (Context::Shared, Context::Job(_)) => false,
        (a, b) => a != b,
    }
}

/// The lowest offset from 0 where `words` words clear every one of the ranges `taken`.
fn lowest_clear(words: u32, taken: impl Iterator<Item = (u32, u32)>) -> u32 {
    let taken: BTreeSet<(u32, u32)> = taken.collect();
    let mut at = 0;
    for &(from, to) in &taken {
        if from >= at + words {
            break;
        }
        at = at.max(to);
    }
    at
}

/// Whether two job rows can run at once (rule 5): unless both are in programs and no program
/// lists both. A job whose part another context's code names, or whose code names another's,
/// runs with every job, whatever the programs: the other can touch the word while any job runs.
fn together(
    lir: &Lir,
    named: &HashSet<(InstanceId, FrameSlot, InstanceId)>,
    mutation: Option<Mutation>,
) -> impl Fn(Row, Row) -> bool {
    let programs =
        |row: Row| -> BTreeSet<ProgramRow> { lir.programs.iter().filter(|p| p.jobs.contains(&row)).map(|p| p.row).collect() };
    let rows: BTreeMap<Row, BTreeSet<ProgramRow>> = lir.jobs.iter().map(|job| (job.row, programs(job.row))).collect();
    let context = |id: InstanceId| lir.instances[id].context;
    let naming: HashSet<Context> = named
        .iter()
        .map(|&(owner, _, namer)| (context(owner), context(namer)))
        .filter(|&(a, b)| crosses(a, b))
        .flat_map(|(a, b)| [a, b])
        .collect();
    let listed_together = mutation != Some(Mutation::JobOverJob);
    move |a: Row, b: Row| {
        let (pa, pb) = (&rows[&a], &rows[&b]);
        a == b
            || pa.is_empty()
            || pb.is_empty()
            || (listed_together && !pa.is_disjoint(pb))
            || naming.contains(&Context::Job(a))
            || naming.contains(&Context::Job(b))
    }
}

/// The yield-free subs (rule 3, 4.4): neither a sub nor anything it calls yields, sleeps or has a
/// restart point, and none of them has a capture or a part another context names. A caller
/// copies the arguments in just before its `TC` and the result out just after, so every word of
/// such a sub's workspace holds a value only while no other job can run, and a GOJAM in it
/// resumes its job where the call is made again.
fn transient(
    lir: &Lir,
    reach: &IndexVec<InstanceId, BTreeSet<InstanceId>>,
    captures: &HashSet<(BodyId, SlotId)>,
    crossing: &HashSet<InstanceId>,
) -> IndexVec<InstanceId, bool> {
    let alone = |id: InstanceId| {
        let body = &lir.instances[id];
        body.kind == BodyKind::Sub
            && matches!(body.context, Context::Job(_) | Context::Shared)
            && !crossing.contains(&id)
            && !captures.iter().any(|&(b, _)| b == body.body)
            && !body.items.iter().any(|item| match item {
                Item::Label(label) => matches!(label, Label::Checkpoint(..) | Label::Save(..)),
                Item::Insn {
                    op: Op::Tc,
                    operand: Operand::Runtime(symbol),
                    ..
                } => matches!(symbol, Symbol::Chang1 | Symbol::Sleepjob | Symbol::Jobsleep | Symbol::Intpret),
                _ => false,
            })
    };
    lir.instances
        .ids()
        .map(|id| alone(id) && reach[id].iter().all(|&callee| alone(callee)))
        .collect()
}

/// The subs each body calls, directly or not.
fn reach(lir: &Lir) -> IndexVec<InstanceId, BTreeSet<InstanceId>> {
    let callees = |id: InstanceId| -> BTreeSet<InstanceId> {
        lir.instances[id]
            .items
            .iter()
            .filter_map(|item| match item {
                Item::Insn {
                    op: Op::Tc,
                    operand: Operand::Label(Label::Entry(t)),
                    ..
                }
                | Item::Insn {
                    operand: Operand::Far(t),
                    ..
                } => Some(*t),
                _ => None,
            })
            .filter(|&t| lir.instances[t].kind == BodyKind::Sub)
            .collect()
    };
    fn visit(
        id: InstanceId,
        callees: &dyn Fn(InstanceId) -> BTreeSet<InstanceId>,
        reach: &mut IndexVec<InstanceId, Option<BTreeSet<InstanceId>>>,
    ) {
        if reach[id].is_some() {
            return;
        }
        // Recursion is an error before lowering, so this never meets itself.
        reach[id] = Some(BTreeSet::new());
        let mut all = BTreeSet::new();
        for callee in callees(id) {
            visit(callee, callees, reach);
            all.insert(callee);
            all.extend(reach[callee].iter().flatten().copied());
        }
        reach[id] = Some(all);
    }
    let mut reach: IndexVec<InstanceId, Option<BTreeSet<InstanceId>>> = lir.instances.iter().map(|_| None).collect();
    for id in lir.instances.ids() {
        visit(id, &callees, &mut reach);
    }
    reach.iter().map(|r| r.clone().unwrap_or_default()).collect()
}

fn mutate(lir: &Lir, frames: &mut Frames, contexts: &BTreeMap<Context, Vec<Part>>, mutation: Mutation) {
    let first_temp = |id: InstanceId| {
        lir.instances[id]
            .frame
            .slots
            .iter_enumerated()
            .find(|(_, info)| info.words > 0 && !matches!(info.what, SlotUse::Param(_)))
            .map(|(s, _)| FrameSlot::Mir(s))
    };
    match mutation {
        Mutation::ParamToTemporary => {
            for (id, body) in lir.instances.iter_enumerated() {
                let param = body
                    .frame
                    .slots
                    .iter_enumerated()
                    .find(|(_, info)| info.words > 0 && matches!(info.what, SlotUse::Param(_)));
                if body.kind == BodyKind::State
                    && let (Some((param, _)), Some(temp)) = (param, first_temp(id))
                {
                    let at = frames.workspaces[id].offset(FrameSlot::Mir(param));
                    frames.workspaces[id].move_part(temp, at);
                }
            }
        }
        Mutation::SaveInputToTarget => {
            for (id, body) in lir.instances.iter_enumerated() {
                let mut in_save = false;
                let mut written: Option<(InstanceId, FrameSlot)> = None;
                for item in &body.items {
                    match item {
                        Item::Label(Label::Save(..)) => {
                            in_save = true;
                            written = None;
                        }
                        Item::Label(Label::Entry(_) | Label::Checkpoint(..) | Label::Block(..)) => in_save = false,
                        Item::Insn {
                            op,
                            operand: Operand::Slot(at),
                            ..
                        } if in_save => {
                            if at.instance != id && matches!(op, Op::Xch | Op::Ts | Op::Dxch) {
                                written.get_or_insert((at.instance, at.slot));
                            } else if at.instance == id
                                && let Some((target, param)) = written
                            {
                                let source = frames.workspaces[id].offset(at.slot);
                                frames.workspaces[target].move_part(param, source);
                                in_save = false;
                            }
                        }
                        _ => {}
                    }
                }
            }
        }
        Mutation::CaptureToSub => {
            for parts in contexts.values() {
                let capture = parts.iter().find(|p| p.pinned);
                let sub = parts
                    .iter()
                    .filter(|p| lir.instances[p.instance].kind == BodyKind::Sub)
                    .find_map(|p| first_temp(p.instance).map(|t| (p.instance, t)));
                if let (Some(capture), Some((sub, temp))) = (capture, sub) {
                    let at = frames.workspaces[capture.instance].offset(capture.slot);
                    frames.workspaces[sub].move_part(temp, at);
                }
            }
        }
        Mutation::TaskOverJob
        | Mutation::JobOverJob
        | Mutation::YieldLiveOverJob
        | Mutation::SharedOverJob
        | Mutation::CalleeOverCaller
        | Mutation::TemporaryOverTemporary => {}
    }
}

#[cfg(test)]
mod tests;
