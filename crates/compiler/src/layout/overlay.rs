//! The overlay allocator (proposal memory, 4.2): gives the workspace parts of one context offsets
//! that share words where its rules say no two of them can hold a value at once. It works from the
//! bodies' names and the call graph, not from liveness: the overlay verifier
//! (crate::verify::overlay) works out liveness itself and checks the result.
//!
//! Within a context, two parts interfere, and get words of their own, when:
//! - they are of one body: a state's parameters are restart-live through its body and its saves,
//!   so nothing in it takes their words, and its temporaries keep theirs too;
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
//! and overlay as a job's states do. Each context has a region of its own (rule 4; rules 3 and 5,
//! across jobs, are step 4m-3).
//!
//! Parts take offsets greedily, largest first, each the lowest offset clear of every part it
//! interferes with that is placed already (architecture 5.8): deterministic, in instance order on
//! ties.

use std::collections::{BTreeMap, BTreeSet, HashSet};

use agc::isa::Op;
use syntax::index::IndexVec;

use super::{Frames, Workspace, frame_parts};
use crate::{
    lir::{Context, FrameSlot, InstanceId, Item, Label, Lir, Operand, SlotUse},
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
    /// The interrupt context's region starts where the first job's does (rule 4).
    TaskOverJob,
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
}

impl Frames {
    /// The overlay of `lir`'s workspaces, by the rules above; `captures` from [`captures`].
    #[must_use]
    pub fn overlaid(lir: &Lir, captures: &HashSet<(BodyId, SlotId)>, mutation: Option<Mutation>) -> Self {
        let reach = reach(lir);
        let on_chain = |a: InstanceId, b: InstanceId| a == b || reach[a].contains(&b) || reach[b].contains(&a);
        // (part, the body naming it) for each part another body's code names.
        let mut named: HashSet<(InstanceId, FrameSlot, InstanceId)> = HashSet::new();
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
                });
            }
        }
        let interferes = |p: &Part, q: &Part| {
            p.pinned
                || q.pinned
                || on_chain(p.instance, q.instance)
                || named.contains(&(p.instance, p.slot, q.instance))
                || named.contains(&(q.instance, q.slot, p.instance))
        };

        let mut workspaces: IndexVec<InstanceId, Workspace> =
            lir.instances.iter().map(|body| Workspace::new(0, &body.frame)).collect();
        let mut base = 0;
        let mut bases = BTreeMap::new();
        for (&context, parts) in &mut contexts {
            parts.sort_by_key(|p| std::cmp::Reverse(p.words));
            let mut placed: Vec<(usize, u32)> = Vec::new();
            let mut end = 0;
            for (i, part) in parts.iter().enumerate() {
                let taken: BTreeSet<(u32, u32)> = placed
                    .iter()
                    .filter(|&&(j, _)| interferes(part, &parts[j]))
                    .map(|&(j, at)| (at, at + parts[j].words))
                    .collect();
                let mut at = 0;
                for &(from, to) in &taken {
                    if from >= at + part.words {
                        break;
                    }
                    at = at.max(to);
                }
                placed.push((i, at));
                end = end.max(at + part.words);
            }
            let base_here = if mutation == Some(Mutation::TaskOverJob) && context == Context::Interrupt {
                bases.values().copied().next().unwrap_or(base)
            } else {
                base
            };
            bases.insert(context, base_here);
            for (i, at) in placed {
                workspaces[parts[i].instance].move_part(parts[i].slot, base_here + at);
            }
            base = base.max(base_here + end);
        }
        let mut frames = Frames { workspaces, words: base };
        if let Some(mutation) = mutation {
            mutate(lir, &mut frames, &contexts, mutation);
        }
        frames
    }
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
        Mutation::TaskOverJob => {}
    }
}

#[cfg(test)]
mod tests;
