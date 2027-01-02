//! The overlay verifier (proposal memory, 4.3): checks, from the final LIR and the offsets of
//! [`Frames`] alone, that no two workspace words that share a word of `FRAMES` ever hold a value
//! at once, counting what a restart reads. It knows nothing of how the allocator chose the
//! offsets, so a mistake in the allocator's rules shows here as a broken program, not a pass.
//!
//! It follows every path the code can take. Each state and each task's `run` is one piece of
//! the graph; each call of a sub gets its own copy of the sub, which returns only to its caller,
//! so a value live in one caller isn't live in another's call. A save routine is entered from the
//! `TC SAVE` that names its CADR and returns, at `SWRETURN`, past that call.
//!
//! A restart can come between any two instructions. It resumes the job at the point its resume
//! word holds or, in a save routine (whose save is pending), runs the routine again from the top;
//! a task runs again from its start. So what the place a restart would resume reads is live at
//! every instruction a restart there can interrupt, as if each had an edge to it. A forward pass
//! works out where those are: the restart point is the state's own entry until its save commits
//! another (`TS` of the resume word), and the save routine's entry while the save is pending.
//!
//! Liveness then runs backwards over the A, L and Q registers and every workspace word, with
//! exchanges as copies: `XCH x` needs what x held only if A is read after it. Two words that share
//! an offset interfere if both are live at one instruction, or one is written where the other is
//! live after. That is within one context; across two, the pieces of the graph run interleaved:
//! - a task can interrupt a job anywhere, so a task's word and a job's never share;
//! - two jobs both in programs, which no program lists both of, never run together; their words
//!   may share if neither is live at its job's start, the only place a job can begin;
//! - two other jobs switch only where one yields (`CHANG1`, `SLEEPJOB`, `JOBSLEEP`) or restarts,
//!   so their words may share if neither is live across a switch: after a yield, or where a
//!   restart resumes. A job whose words another context's code touches is never let share with
//!   another job;
//! - a shared sub's word (one copy for every job that calls it) must not be live across a switch,
//!   and shares a job's word as each of the sub's other calling jobs would.
//!
//! Apart from the overlay, it checks that no register is held across a job switch or into a
//! restart, which a basic-code job's slot doesn't keep (proposal memory, 4.5).
//!
//! What a call into the runtime reads and writes, and whether it returns, is in
//! runtime/interface.moon ([`interface()`](crate::interface::interface)).

use std::collections::{BTreeSet, HashMap, HashSet};

use agc::{Word, arith::Words, isa::Op, runtime::Symbol};
use syntax::index::IndexVec;

use super::{VerifyError, Where};
use crate::{
    interface::{Behaviour, Reg, interface},
    layout::{Frames, frame_parts, overlay::crosses, pool_label_of},
    lir::{
        Context, FrameSlot, InstanceId, Item, Label, Lir, Operand, Row, SlotRef, SlotUse,
        flow::{self, Edge, NodeId, entry_of},
    },
    mir::BodyKind,
};

/// Checks `frames` against `lir`'s code.
pub fn check(lir: &Lir, frames: &Frames) -> Result<(), Vec<VerifyError>> {
    let owners = Owners::new(lir, frames);
    let graph = Graph::build(lir, &owners)?;
    let restarts = restarts(lir, &graph);
    let live = liveness(&graph, &owners, &restarts);
    let mut errors = interference(lir, &graph, &owners, &live, &restarts);
    errors.extend(switches(lir, &graph, &restarts));
    errors.extend(banked(lir, frames));
    if errors.is_empty() { Ok(()) } else { Err(errors) }
}

/// Nothing in A, L or Q is held across a job switch or into a restart (proposal memory, 4.5).
/// A yield gives the registers to other jobs (`CHANG1` keeps none of them), and a dispatch, a
/// restart or a new start enters with them holding whatever ran before; so code reads a register
/// only where every path to it has written it since. That is what lets a basic-code job's slot
/// keep only `LOC` and `BANKSET`. An exchange needs no value in the register: what it brings in
/// is the word's. `MPAC` isn't tracked: no code the compiler emits names it, and when some does
/// it joins A, L and Q here.
fn switches(lir: &Lir, graph: &Graph, restarts: &[BTreeSet<NodeId>]) -> Vec<VerifyError> {
    const NONE: u8 = 0;
    let bits = |regs: &[usize]| regs.iter().filter(|&&r| r < REGISTERS).fold(NONE, |b, &r| b | 1 << r);
    let mut entries: BTreeSet<NodeId> = graph.roots.values().copied().collect();
    for (i, node) in graph.nodes.iter().enumerate() {
        entries.extend(restarts[i].iter().chain(&node.to_start));
    }
    // The registers each node finds written on every path to it; `None` where none reaches yet.
    let mut written: Vec<Option<u8>> = vec![None; graph.nodes.len()];
    let mut work: Vec<NodeId> = entries.iter().copied().collect();
    for &n in &entries {
        written[n] = Some(NONE);
    }
    let after = |i: NodeId, written: &[Option<u8>]| {
        let node = &graph.nodes[i];
        if node.yields {
            return NONE;
        }
        let swapped: Vec<usize> = node.swaps.iter().map(|&(r, _)| r).collect();
        written[i].unwrap_or(NONE) | bits(&node.writes) | bits(&swapped)
    };
    while let Some(i) = work.pop() {
        let out = after(i, &written);
        for &(s, _) in &graph.nodes[i].succ {
            let new = if entries.contains(&s) {
                NONE
            } else {
                written[s].map_or(out, |w| w & out)
            };
            if written[s] != Some(new) {
                written[s] = Some(new);
                work.push(s);
            }
        }
    }
    let mut errors = Vec::new();
    for (i, node) in graph.nodes.iter().enumerate() {
        let Some(w) = written[i] else { continue };
        let unset: Vec<&str> = [A, L, Q]
            .into_iter()
            .filter(|&r| bits(&node.reads) & !w & (1 << r) != 0)
            .map(|r| ["A", "L", "Q"][r])
            .collect();
        if !unset.is_empty() {
            let Item::Insn { op, operand, .. } = &lir.instances[node.instance].items[node.item] else {
                unreachable!("only instructions are nodes")
            };
            errors.push(VerifyError::new(
                Where::Lir(Some(node.instance)),
                format!(
                    "`{op} {operand}` reads {}, which a job switch or a restart may have lost on the way here",
                    unset.join(" and ")
                ),
            ));
        }
    }
    errors
}

/// A word in a switched bank is reached only with `EBANK` set to it (proposal memory, 4.6): its
/// job's code runs with its bank, and dispatch, interrupts and `REDOSAVS` keep it, but no other
/// context's does. So every workspace in a switched bank must be its job's own, and only its
/// job's code may name it.
fn banked(lir: &Lir, frames: &Frames) -> Vec<VerifyError> {
    let mut errors = Vec::new();
    for (id, body) in lir.instances.iter_enumerated() {
        let ebank = |id: InstanceId| frames.workspaces[id].ebank;
        let own = match body.context {
            Context::Job(row) => frames.ebanks.get(&row).copied(),
            Context::Interrupt | Context::Shared => None,
        };
        if ebank(id) != own {
            errors.push(VerifyError::new(
                Where::Lir(Some(id)),
                format!(
                    "its workspace is in {}, but its context's are in {}",
                    pool_label_of(ebank(id)),
                    pool_label_of(own)
                ),
            ));
        }
        for item in &body.items {
            if let Item::Insn {
                operand: Operand::Slot(at),
                ..
            } = item
                && let Some(bank) = ebank(at.instance)
                && lir.instances[at.instance].context != body.context
            {
                errors.push(VerifyError::new(
                    Where::Lir(Some(id)),
                    format!("it names {}, in E{bank}, from another context", Operand::Slot(*at)),
                ));
            }
        }
    }
    errors
}

/// A request mask's bits are below the sign bit, so a mask is never negative.
const _: () = assert!(crate::lir::REQUEST_BITS < 15);

/// The value [`poison`] writes: `52525`, outside every ranged type's range (`int`'s maximum is
/// `37777`), with its bits alternating so that a word read as half of a pair shows too.
pub const POISON: u16 = 0o52525;

/// Poisons the workspaces, for tests (memory.md 5): each body's entry (past a sub's prologue)
/// writes [`POISON`] over each word of its frame that holds no input, so that a word read before
/// this body writes it reads as poison at once, not as what another owner sharing it left there.
/// A sub's inputs are its parameters; a state's, what is live at its entry (its parameters, and
/// what a restart there may read). Any other word live at a sub's entry is read before it is
/// written, and is poisoned too. The allocator doesn't count the poison as uses of the words
/// ([`LirBody::poisoned`](crate::lir::LirBody::poisoned)), so a poisoned build shares words as
/// the flight build does: the poison goes only where the words hold nothing yet. It runs before
/// the banks are placed, which its code counts towards. A program the overlay verifier can't
/// follow is left as it is: [`check`] reports it.
pub fn poison(lir: &mut Lir) {
    let frames = Frames::sequential(lir);
    let owners = Owners::new(lir, &frames);
    let Ok(graph) = Graph::build(lir, &owners) else { return };
    let restarts = restarts(lir, &graph);
    let live = liveness(&graph, &owners, &restarts);
    // Where each body's poison goes, and what is live there in any copy of it.
    let at = |body: &crate::lir::LirBody| usize::from(body.kind == BodyKind::Sub) + 1;
    let mut needed: IndexVec<InstanceId, Option<Set>> = lir.instances.iter().map(|_| None).collect();
    for (i, node) in graph.nodes.iter().enumerate() {
        let body = &lir.instances[node.instance];
        let first = body.items[at(body)..]
            .iter()
            .position(|item| matches!(item, Item::Insn { .. }))
            .map(|p| p + at(body));
        if Some(node.item) == first {
            needed[node.instance]
                .get_or_insert_with(|| Set::new(owners.len()))
                .union(&live.ins[i]);
        }
    }
    let value = Words::Single(Word::from_bits(POISON));
    let found = lir.consts.iter_enumerated().find(|&(_, &k)| k == value).map(|(k, _)| k);
    let poison = found.unwrap_or_else(|| lir.consts.push(value));
    for id in lir.instances.ids() {
        // A body whose entry needs A (none does) would lose it to `CAF`.
        let Some(live) = needed[id].as_ref().filter(|live| !live.has(A)) else {
            continue;
        };
        let body = &mut lir.instances[id];
        let span = body.span;
        let mut code = Vec::new();
        let param = |slot| matches!(slot, FrameSlot::Mir(s) if matches!(body.frame.slots[s].what, SlotUse::Param(_)));
        for (part, words) in frame_parts(&body.frame).filter(|&(slot, _)| slot != FrameSlot::ReturnAddress) {
            for word in 0..words {
                let slot = SlotRef {
                    instance: id,
                    slot: part,
                    word,
                };
                let input = |o| live.has(o) && (body.kind != BodyKind::Sub || param(part));
                if owners.of_slot(slot, 0).is_some_and(|o| !input(o)) {
                    code.push(Item::Insn {
                        op: Op::Caf,
                        operand: Operand::Const(poison),
                        span,
                    });
                    code.push(Item::Insn {
                        op: Op::Ts,
                        operand: Operand::Slot(slot),
                        span,
                    });
                }
            }
        }
        let at = at(body);
        body.poisoned = at..at + code.len();
        body.items.splice(at..at, code);
    }
}

/// The parts whose words this liveness finds live where a body starts (past its poison) or where
/// a restart resumes: words some path reads before it writes them, as the verifier sees it. An
/// exchange reads the word into a register, and a register read on only some paths (`LIMIT`'s L,
/// when A is ±0) keeps it live. The overlay gives these no span ([`crate::layout`]'s rule 1b);
/// `None` when the verifier can't follow the program, which [`check`] reports. The poison's
/// writes are left out, so a poisoned build gets what the flight build does.
pub(crate) fn live_at_starts(lir: &Lir) -> Option<HashSet<(InstanceId, FrameSlot)>> {
    let frames = Frames::sequential(lir);
    let owners = Owners::new(lir, &frames);
    let mut graph = Graph::build(lir, &owners).ok()?;
    for node in &mut graph.nodes {
        if lir.instances[node.instance].poisoned.contains(&node.item) {
            node.reads.clear();
            node.writes.clear();
            node.swaps.clear();
        }
    }
    let restarts = restarts(lir, &graph);
    let live = liveness(&graph, &owners, &restarts);
    let mut starts: HashSet<NodeId> = restarts.iter().flatten().copied().collect();
    starts.extend(graph.nodes.iter().filter_map(|node| node.to_start));
    // The first node of each body, in item order, past its poison.
    let mut first: HashMap<InstanceId, (usize, NodeId)> = HashMap::new();
    for (i, node) in graph.nodes.iter().enumerate() {
        if !lir.instances[node.instance].poisoned.contains(&node.item) {
            let at = first.entry(node.instance).or_insert((node.item, i));
            if node.item < at.0 {
                *at = (node.item, i);
            }
        }
    }
    starts.extend(first.values().map(|&(_, i)| i));
    let mut parts = HashSet::new();
    for s in starts {
        for (w, &(instance, slot, _, _)) in owners.words.iter().enumerate() {
            if live.ins[s].has(REGISTERS + w) {
                parts.insert((instance, slot));
            }
        }
    }
    Some(parts)
}

/// A word of a workspace pool: its switched bank, or `None` for `FRAMES`, and its offset there.
#[derive(Debug, Clone, Copy, PartialEq, Eq, Hash)]
struct Address(Option<u8>, u32);

impl std::fmt::Display for Address {
    fn fmt(&self, f: &mut std::fmt::Formatter<'_>) -> std::fmt::Result {
        write!(f, "{} + {}", crate::layout::pool_label_of(self.0), self.1)
    }
}

// The registers, the first owners.
const A: usize = 0;
const L: usize = 1;
const Q: usize = 2;
const REGISTERS: usize = 3;

/// What liveness tracks: the registers, then each word of each workspace part, with its offset in
/// `FRAMES`.
struct Owners {
    first: HashMap<(InstanceId, FrameSlot), usize>,
    /// Each word's part, word and offset, from [`REGISTERS`] on.
    words: Vec<(InstanceId, FrameSlot, u8, Address)>,
    contexts: Vec<crate::lir::Context>,
}

impl Owners {
    fn new(lir: &Lir, frames: &Frames) -> Self {
        let mut first = HashMap::new();
        let mut words = Vec::new();
        let mut contexts = Vec::new();
        for (id, body) in lir.instances.iter_enumerated() {
            let ws = &frames.workspaces[id];
            for (slot, n) in frame_parts(&body.frame) {
                first.insert((id, slot), REGISTERS + words.len());
                for w in 0..n {
                    words.push((id, slot, w, Address(ws.ebank, ws.offset(slot) + u32::from(w))));
                    contexts.push(body.context);
                }
            }
        }
        Owners { first, words, contexts }
    }

    fn len(&self) -> usize {
        REGISTERS + self.words.len()
    }

    fn of_slot(&self, slot: SlotRef, plus: u8) -> Option<usize> {
        let first = *self.first.get(&(slot.instance, slot.slot))?;
        let at = first + usize::from(slot.word + plus);
        // A part of no words (an arm's parameter, read in place) has no owner; nothing names it.
        (at < self.len() && self.words[at - REGISTERS].0 == slot.instance && self.words[at - REGISTERS].1 == slot.slot)
            .then_some(at)
    }

    /// The owners an operand names: its word, and the next for a double-word `op`.
    fn of(&self, op: Op, operand: &Operand) -> [Option<usize>; 2] {
        match operand {
            Operand::Slot(slot) => [
                self.of_slot(*slot, 0),
                if op.is_double() { self.of_slot(*slot, 1) } else { None },
            ],
            Operand::L => [Some(L), None],
            _ => [None, None],
        }
    }

    fn name(&self, owner: usize) -> String {
        match owner {
            A => "A".to_string(),
            L => "L".to_string(),
            Q => "Q".to_string(),
            _ => {
                let (instance, slot, word, _) = self.words[owner - REGISTERS];
                Operand::Slot(SlotRef { instance, slot, word }).to_string()
            }
        }
    }

    fn address(&self, owner: usize) -> Option<Address> {
        owner.checked_sub(REGISTERS).map(|w| self.words[w].3)
    }
}

/// A set of owners.
#[derive(Clone, PartialEq, Eq)]
struct Set(Vec<u64>);

impl Set {
    fn new(n: usize) -> Self {
        Set(vec![0; n.div_ceil(64)])
    }

    fn has(&self, i: usize) -> bool {
        self.0[i / 64] & (1 << (i % 64)) != 0
    }

    fn add(&mut self, i: usize) {
        self.0[i / 64] |= 1 << (i % 64);
    }

    fn remove(&mut self, i: usize) {
        self.0[i / 64] &= !(1 << (i % 64));
    }

    fn union(&mut self, other: &Set) {
        for (a, b) in self.0.iter_mut().zip(&other.0) {
            *a |= b;
        }
    }

    /// Adds `other`'s workspace words, not its registers: a restart clears them.
    fn union_words(&mut self, other: &Set) {
        for (i, (a, b)) in self.0.iter_mut().zip(&other.0).enumerate() {
            *a |= if i == 0 { b & !((1 << REGISTERS) - 1) } else { *b };
        }
    }
}
/// An instruction in one copy of its body, with what the verifier tracks of it.
struct Node {
    instance: InstanceId,
    item: usize,
    succ: Vec<(NodeId, Edge)>,
    reads: Vec<usize>,
    writes: Vec<usize>,
    /// Exchanges, as copies both ways.
    swaps: Vec<(usize, usize)>,
    /// A yield: `TC CHANG1`, `TC SLEEPJOB` or `TC JOBSLEEP`.
    yields: bool,
    /// For `TS` of a resume word: the restart points the save commits.
    commits: Option<BTreeSet<NodeId>>,
    /// For `TC OWNWORD`: the job's start, where it may send the job.
    to_start: Option<NodeId>,
}

struct Graph {
    nodes: Vec<Node>,
    /// Each state's and `run`'s entry.
    roots: HashMap<InstanceId, NodeId>,
}

impl Graph {
    /// [`flow::Graph`]'s, with each instruction's reads, writes and exchanges.
    fn build(lir: &Lir, owners: &Owners) -> Result<Graph, Vec<VerifyError>> {
        let flow = flow::Graph::build(lir, interface())?;
        let mut errors = Vec::new();
        let nodes = flow
            .nodes
            .into_iter()
            .map(|node| {
                let mut node = Node {
                    instance: node.instance,
                    item: node.item,
                    succ: node.succ,
                    reads: Vec::new(),
                    writes: Vec::new(),
                    swaps: Vec::new(),
                    yields: false,
                    commits: node.commits,
                    to_start: node.to_start,
                };
                effects(lir, owners, &mut node, &mut errors);
                node
            })
            .collect();
        if !errors.is_empty() {
            return Err(errors);
        }
        Ok(Graph {
            nodes,
            roots: flow.roots,
        })
    }
}

fn reg(r: Reg) -> usize {
    match r {
        Reg::A => A,
        Reg::L => L,
    }
}

/// What `node`'s instruction reads, writes and exchanges.
fn effects(lir: &Lir, owners: &Owners, node: &mut Node, errors: &mut Vec<VerifyError>) {
    let instance = node.instance;
    let Item::Insn { op, operand, .. } = &lir.instances[instance].items[node.item] else {
        unreachable!("only instructions are nodes")
    };
    let (op, operand) = (*op, operand);
    let [m, m2] = owners.of(op, operand);
    let mut fail = |what: String| errors.push(VerifyError::new(Where::Lir(Some(instance)), what));
    // A workspace word with no owner would be one liveness doesn't track: refused.
    if let Operand::Slot(_) = operand {
        if m.is_none() {
            fail(format!("`{op:?} {operand}` names no word of a workspace"));
        } else if op.is_double() && m2.is_none() {
            fail(format!("`{op:?} {operand}` names a workspace word with no second word"));
        }
    }
    let both = |a: Option<usize>, b: Option<usize>| a.into_iter().chain(b).collect::<Vec<_>>();
    match op {
        Op::Ad | Op::Su | Op::Mask => {
            node.reads = both(Some(A), m);
            node.writes = vec![A];
        }
        Op::Ads => {
            node.reads = both(Some(A), m);
            node.writes = both(Some(A), m);
        }
        Op::Ca | Op::Cae | Op::Caf | Op::Cs => {
            node.reads = both(m, None);
            node.writes = vec![A];
        }
        Op::Dca | Op::Dcs => {
            node.reads = both(m, m2);
            node.writes = vec![A, L];
        }
        Op::Das => {
            node.reads = [Some(A), Some(L), m, m2].into_iter().flatten().collect();
            node.writes = node.reads.clone();
        }
        Op::Mp => {
            node.reads = both(Some(A), m);
            node.writes = vec![A, L];
        }
        Op::Dv => {
            node.reads = [Some(A), Some(L), m].into_iter().flatten().collect();
            node.writes = vec![A, L];
        }
        Op::Bzf | Op::Bzmf => node.reads = vec![A],
        // It changes only the address of the instruction after it.
        Op::Index => node.reads = both(m, None),
        Op::Noop | Op::Inhint | Op::Relint => {}
        Op::Xch | Op::Lxch | Op::Qxch => {
            let r = match op {
                Op::Xch => A,
                Op::Lxch => L,
                _ => Q,
            };
            match m {
                Some(m) => node.swaps.push((r, m)),
                // Into a word that isn't a workspace's (a test word, `ASSRTVAL`): the
                // register goes out, and comes back with what liveness doesn't track.
                None => {
                    node.reads = vec![r];
                    node.writes = vec![r];
                }
            }
        }
        Op::Dxch if *operand == Operand::Runtime(Symbol::Fbank) => {
            // A transfer to another bank, to the pair a `DCA` just loaded.
            node.reads = vec![A, L];
            node.writes = vec![A, L];
        }
        Op::Dxch => match (m, m2) {
            (Some(m), Some(m2)) => node.swaps.extend([(A, m), (L, m2)]),
            _ => {
                node.reads = vec![A, L];
                node.writes = vec![A, L];
            }
        },
        Op::Ts => {
            node.reads = vec![A];
            node.writes = both(m, None);
        }
        Op::Ccs => {
            node.reads = both(m, None);
            node.writes = vec![A];
        }
        Op::Tc | Op::Tcf | Op::Return => {}
    }
    match (op, operand) {
        (Op::Tc, Operand::Label(Label::Entry(_))) => node.writes.push(Q),
        (Op::Tc, Operand::Runtime(Symbol::Save)) => {
            node.reads.push(A);
            node.writes.push(Q);
        }
        (Op::Tc, Operand::Runtime(Symbol::Intpret)) => {
            // The region after it: each op reads the words at its operand (a `dp`'s, a
            // vector's or a `mat`'s), each store writes its own. The job can give way between
            // any two ops, so the call is a yield too.
            node.writes.extend([A, L, Q]);
            node.yields = true;
            let Some(Item::Interp(region)) = lir.instances[instance].items.get(node.item + 1) else {
                unreachable!("the LIR verifier puts a region after each `TC INTPRET`")
            };
            for i in &region.ops {
                let Some(Operand::Slot(slot)) = i.operand() else { continue };
                let words: Vec<Option<usize>> = (0..i.words()).map(|k| owners.of_slot(*slot, k)).collect();
                if words.iter().any(Option::is_none) {
                    fail(format!("`{i}` names no {} words of a workspace", i.words()));
                }
                let words = words.into_iter().flatten();
                if i.stores() {
                    node.writes.extend(words)
                } else {
                    node.reads.extend(words)
                }
            }
        }
        (Op::Tc, Operand::Runtime(s)) => {
            node.writes.push(Q);
            if let Some(c) = interface().call(*s) {
                node.reads.extend(c.reads.iter().map(|&r| reg(r)));
                node.writes.extend(c.writes.iter().map(|&r| reg(r)));
                node.yields = matches!(c.behaviour, Behaviour::Yields(_) | Behaviour::Sleeps(_));
            }
        }
        (Op::Return, _) => node.reads.push(Q),
        _ => {}
    }
}

/// Where a restart at each node resumes (the forward pass): the restart points of the job, the
/// routine while its save is pending, or the task's start.
fn restarts(lir: &Lir, graph: &Graph) -> Vec<BTreeSet<NodeId>> {
    // Each node's (restart points, what its save has committed).
    let mut tags: Vec<(BTreeSet<NodeId>, BTreeSet<NodeId>)> = vec![Default::default(); graph.nodes.len()];
    let mut work = Vec::new();
    let mut seed = |id: InstanceId, tags: &mut Vec<(BTreeSet<NodeId>, BTreeSet<NodeId>)>| {
        if let Some(&n) = graph.roots.get(&id) {
            tags[n].0.insert(n);
            work.push(n);
        }
    };
    for job in &lir.jobs {
        for (_, label) in job.resume.iter() {
            seed(entry_of(label), &mut tags);
        }
    }
    for task in &lir.tasks {
        seed(task.run, &mut tags);
    }
    let mut queued: HashSet<NodeId> = work.iter().copied().collect();
    while let Some(n) = work.pop() {
        queued.remove(&n);
        let (restart, mut commit) = tags[n].clone();
        if let Some(c) = &graph.nodes[n].commits {
            commit = c.clone();
        }
        for &(s, edge) in &graph.nodes[n].succ {
            let (r, c) = match edge {
                Edge::Next | Edge::Jump | Edge::Skip(_) | Edge::NotTaken | Edge::Call(_) => (restart.clone(), commit.clone()),
                // The save is pending: a restart runs the routine again. Until it commits a
                // point, the job's are the ones before.
                Edge::Save | Edge::Pending => (BTreeSet::from([s]), restart.clone()),
                Edge::Saved | Edge::Cleared => (commit.clone(), commit.clone()),
            };
            let tag = &mut tags[s];
            let before = (tag.0.len(), tag.1.len());
            tag.0.extend(r);
            tag.1.extend(c);
            if (tag.0.len(), tag.1.len()) != before && queued.insert(s) {
                work.push(s);
            }
        }
    }
    tags.into_iter().map(|(restart, _)| restart).collect()
}

struct Live {
    ins: Vec<Set>,
    outs: Vec<Set>,
}

fn liveness(graph: &Graph, owners: &Owners, restarts: &[BTreeSet<NodeId>]) -> Live {
    let n = graph.nodes.len();
    let mut preds: Vec<Vec<NodeId>> = vec![Vec::new(); n];
    for (i, node) in graph.nodes.iter().enumerate() {
        for &(s, _) in &node.succ {
            preds[s].push(i);
        }
        for &r in restarts[i].iter().chain(&node.to_start) {
            preds[r].push(i);
        }
    }
    let empty = Set::new(owners.len());
    let mut live = Live {
        ins: vec![empty.clone(); n],
        outs: vec![empty; n],
    };
    let mut work: Vec<NodeId> = (0..n).collect();
    let mut queued = vec![true; n];
    while let Some(i) = work.pop() {
        queued[i] = false;
        let node = &graph.nodes[i];
        let mut out = Set::new(owners.len());
        for &(s, _) in &node.succ {
            out.union(&live.ins[s]);
        }
        // A restart here, or a new start, finds the workspace as this leaves it.
        let mut resumed = Set::new(owners.len());
        for &r in restarts[i].iter().chain(&node.to_start) {
            resumed.union_words(&live.ins[r]);
        }
        out.union(&resumed);
        let mut inn = out.clone();
        for &(x, y) in &node.swaps {
            let (x_out, y_out) = (out.has(x), out.has(y));
            inn.remove(x);
            inn.remove(y);
            if y_out {
                inn.add(x);
            }
            if x_out {
                inn.add(y);
            }
        }
        for &w in &node.writes {
            inn.remove(w);
        }
        for &r in &node.reads {
            inn.add(r);
        }
        // Or one before it does.
        inn.union(&resumed);
        live.outs[i] = out;
        if inn != live.ins[i] {
            live.ins[i] = inn;
            for &p in &preds[i] {
                if !queued[p] {
                    queued[p] = true;
                    work.push(p);
                }
            }
        }
    }
    live
}

/// Whether two jobs never run at once: both are in programs, no program lists both, and no code
/// of either touches a word of another context or has its own touched from one.
fn apart<'a>(lir: &'a Lir, graph: &Graph, owners: &Owners) -> (impl Fn(Row, Row) -> bool + 'a, HashSet<Context>) {
    let mut crossing = HashSet::new();
    for node in &graph.nodes {
        let here = lir.instances[node.instance].context;
        let swapped = node.swaps.iter().flat_map(|&(x, y)| [x, y]);
        for owner in node.reads.iter().chain(&node.writes).copied().chain(swapped) {
            if let Some(&there) = owner.checked_sub(REGISTERS).and_then(|w| owners.contexts.get(w))
                && crosses(here, there)
            {
                crossing.insert(here);
                crossing.insert(there);
            }
        }
    }
    let crossed = crossing.clone();
    let apart = move |a: Row, b: Row| {
        let listing = |row: Row| lir.programs.iter().filter(move |p| p.jobs.contains(&row)).map(|p| p.row);
        a != b
            && listing(a).next().is_some()
            && listing(b).next().is_some()
            && !listing(a).any(|p| listing(b).any(|q| q == p))
            && !crossed.contains(&Context::Job(a))
            && !crossed.contains(&Context::Job(b))
    };
    (apart, crossing)
}

fn interference(lir: &Lir, graph: &Graph, owners: &Owners, live: &Live, restarts: &[BTreeSet<NodeId>]) -> Vec<VerifyError> {
    let mut sharing: HashMap<Address, Vec<usize>> = HashMap::new();
    for owner in REGISTERS..owners.len() {
        sharing.entry(owners.address(owner).expect("a word")).or_default().push(owner);
    }
    sharing.retain(|_, owners| owners.len() > 1);
    let mut errors = Vec::new();
    let mut reported = HashSet::new();
    // Words of different contexts share only if they're two jobs', and either the jobs never run
    // together and neither word is live at its job's start, or neither word holds a value while
    // another job can run. An interrupt can come between any two instructions, but jobs switch
    // only at yields; a select stops the jobs the program it selects doesn't list, and a job that
    // starts again begins at its start.
    let (apart, crossing) = apart(lir, graph, owners);
    // Each job's start, where a job a select stopped begins again: one whose start can't be found
    // is refused, as is a program listing a row that's no job's.
    let mut starts = HashMap::new();
    for job in &lir.jobs {
        match graph.roots.get(&entry_of(job.resume.start())) {
            Some(&n) => {
                starts.insert(job.row, n);
            }
            None => errors.push(VerifyError::new(Where::Lir(None), format!("{}'s start has no code", job.row))),
        }
    }
    for program in &lir.programs {
        for row in program.jobs.iter().filter(|row| !lir.jobs.iter().any(|job| job.row == **row)) {
            errors.push(VerifyError::new(
                Where::Lir(None),
                format!("{} lists {row}, which is no job's", program.row),
            ));
        }
    }
    let at_start = |owner: usize, row: Row| starts.get(&row).map(|&n| live.ins[n].has(owner));
    // What's live where a job switch leaves its job, past a yield or at a restart point.
    let mut switch_live = Set::new(owners.len());
    for (i, node) in graph.nodes.iter().enumerate() {
        if node.yields {
            // An interpreter call gives way between its ops, before it has read them all.
            switch_live.union(&live.outs[i]);
            switch_live.union(&live.ins[i]);
        }
        for &r in restarts[i].iter().chain(&node.to_start) {
            switch_live.union(&live.ins[r]);
        }
    }
    // A shared sub's word holds a value only during a call, which no other job's code comes
    // into: one job's yield in it would let another job call it.
    for owner in REGISTERS..owners.len() {
        if owners.contexts[owner - REGISTERS] == Context::Shared && switch_live.has(owner) {
            errors.push(VerifyError::new(
                Where::Lir(Some(owners.words[owner - REGISTERS].0)),
                format!("{} is a shared sub's, but it's live across a switch", owners.name(owner)),
            ));
        }
    }
    let runs_in = lir.runs_in();
    // Why a shared sub's word can't share with `v`, a word of job `x`, if it can't: while
    // another job `y` calls the sub, `x` either is stopped, and begins again at its start, or
    // may be anywhere it can switch away from.
    let shared_with = |w: usize, v: usize, x: Row| {
        runs_in[owners.words[w - REGISTERS].0].iter().find_map(|&c| {
            let Context::Job(y) = c else { return None };
            if y == x {
                None
            } else if apart(x, y) {
                match at_start(v, x) {
                    Some(false) => None,
                    Some(true) => Some(format!("{} is live at {x}'s start", owners.name(v))),
                    None => Some(format!("{x} has no start")),
                }
            } else if !crossing.contains(&Context::Job(x)) && !crossing.contains(&Context::Job(y)) {
                switch_live.has(v).then(|| {
                    format!(
                        "{x} and {y}, which calls it, can run at once, and {} is live across a switch",
                        owners.name(v)
                    )
                })
            } else {
                Some(format!("{x} and {y}, which calls it, can run at once"))
            }
        })
    };
    for group in sharing.values() {
        for (i, &a) in group.iter().enumerate() {
            for &b in &group[i + 1..] {
                let (ca, cb) = (owners.contexts[a - REGISTERS], owners.contexts[b - REGISTERS]);
                if ca == cb {
                    continue;
                }
                let why = match (ca, cb) {
                    (Context::Shared, Context::Job(x)) => match shared_with(a, b, x) {
                        Some(why) => why,
                        None => continue,
                    },
                    (Context::Job(x), Context::Shared) => match shared_with(b, a, x) {
                        Some(why) => why,
                        None => continue,
                    },
                    (Context::Job(ra), Context::Job(rb)) if apart(ra, rb) => {
                        match [(a, ra), (b, rb)]
                            .into_iter()
                            .find(|&(w, row)| at_start(w, row) != Some(false))
                        {
                            Some((w, row)) if at_start(w, row).is_some() => {
                                format!("{} is live at {row}'s start", owners.name(w))
                            }
                            Some((_, row)) => format!("{row} has no start"),
                            None => continue,
                        }
                    }
                    (Context::Job(_), Context::Job(_)) if !crossing.contains(&ca) && !crossing.contains(&cb) => {
                        match [a, b].into_iter().find(|&w| switch_live.has(w)) {
                            Some(w) => format!(
                                "{ca} and {cb} can run at once, and {} is live across a switch",
                                owners.name(w)
                            ),
                            None => continue,
                        }
                    }
                    _ => format!("{ca} and {cb} can run at once"),
                };
                if reported.insert((a, b)) {
                    errors.push(VerifyError::new(
                        Where::Lir(Some(owners.words[a - REGISTERS].0)),
                        format!(
                            "{} and {} share {}, but {why}",
                            owners.name(a),
                            owners.name(b),
                            owners.address(a).expect("a word")
                        ),
                    ));
                }
            }
        }
    }
    let mut report = |a: usize, b: usize, at: &Node, what: &str, errors: &mut Vec<VerifyError>| {
        let (a, b) = (a.min(b), a.max(b));
        if !reported.insert((a, b)) {
            return;
        }
        let insn = match &lir.instances[at.instance].items[at.item] {
            Item::Insn { op, operand, .. } => format!("{op} {operand}"),
            _ => unreachable!("only instructions are nodes"),
        };
        let address = owners.address(a).expect("a word");
        errors.push(VerifyError::new(
            Where::Lir(Some(at.instance)),
            format!(
                "{} and {} share {address}, but {what} at `{insn}`",
                owners.name(a),
                owners.name(b)
            ),
        ));
    };
    if sharing.is_empty() {
        return errors;
    }
    for (i, node) in graph.nodes.iter().enumerate() {
        let written = node.writes.iter().chain(node.swaps.iter().map(|(_, m)| m));
        for &w in written {
            let Some(group) = owners.address(w).and_then(|a| sharing.get(&a)) else {
                continue;
            };
            for &o in group {
                if o != w && live.outs[i].has(o) {
                    report(
                        w,
                        o,
                        node,
                        &format!("{} is written while {} is live", owners.name(w), owners.name(o)),
                        &mut errors,
                    );
                }
            }
        }
        for group in sharing.values() {
            for set in [&live.ins[i], &live.outs[i]] {
                let mut held = group.iter().filter(|&&o| set.has(o));
                if let (Some(&a), Some(&b)) = (held.next(), held.next()) {
                    report(a, b, node, "both are live", &mut errors);
                }
            }
        }
    }
    errors
}

#[cfg(test)]
mod tests;
