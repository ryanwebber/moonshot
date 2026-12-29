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
//! live after.
//!
//! What a call into the runtime reads, writes and whether it returns is the runtime's contract
//! ([`call`]), from runtime/interface.moon and the code in runtime/.

use std::{
    collections::{BTreeSet, HashMap, HashSet},
    fmt,
};

use agc::{Word, arith::Words, isa::Op, runtime::Symbol};
use syntax::index::IndexVec;

use super::{VerifyError, Where};
use crate::{
    layout::{Frames, frame_parts},
    lir::{FrameSlot, InstanceId, Item, Label, Lir, Operand, Row, SlotRef},
    mir::BodyKind,
};

/// What a workspace word holds across, from least to most: the classes of memory.md 4.1.
#[derive(Debug, Clone, Copy, PartialEq, Eq, PartialOrd, Ord, Hash)]
pub enum Class {
    /// Live only between instructions with no yield, restart or save between.
    Transient,
    /// Live across a yield: another job runs while it holds its value.
    YieldLive,
    /// Live at a save routine's entry: what the routine copies, which a restart in it reads again.
    SaveInput,
    /// Live at a state's entry or a task's start, where a restart resumes.
    RestartLive,
}

impl fmt::Display for Class {
    fn fmt(&self, f: &mut fmt::Formatter<'_>) -> fmt::Result {
        f.write_str(match self {
            Class::Transient => "transient",
            Class::YieldLive => "yield-live",
            Class::SaveInput => "save input",
            Class::RestartLive => "restart-live",
        })
    }
}

/// Each workspace part's class: the most any of its words needs. A part no code reaches has none.
#[derive(Debug, Clone, Default, PartialEq, Eq)]
pub struct Classes {
    pub of: HashMap<(InstanceId, FrameSlot), Class>,
}

impl Classes {
    #[must_use]
    pub fn get(&self, instance: InstanceId, slot: FrameSlot) -> Option<Class> {
        self.of.get(&(instance, slot)).copied()
    }
}

/// Checks `frames` against `lir`'s code; on success, what each part holds across.
pub fn check(lir: &Lir, frames: &Frames) -> Result<Classes, Vec<VerifyError>> {
    let owners = Owners::new(lir, frames);
    let graph = Graph::build(lir, &owners)?;
    let restarts = restarts(lir, &graph);
    let live = liveness(&graph, &owners, &restarts);
    let errors = interference(lir, &graph, &owners, &live);
    if !errors.is_empty() {
        return Err(errors);
    }
    Ok(classes(&graph, &owners, &live))
}

/// The value [`poison`] writes: `52525`, outside every ranged type's range (`int`'s maximum is
/// `37777`), with its bits alternating so that a word read as half of a pair shows too.
pub const POISON: u16 = 0o52525;

/// Poisons the workspaces, for tests (memory.md 5): each body's entry (past a sub's prologue)
/// writes [`POISON`] over each word of its frame that isn't live there, so that a word another
/// owner sharing it still needed reads as poison at once. It runs before the banks are placed,
/// which its code counts towards. A program the overlay verifier can't follow is left as it is:
/// [`check`] reports it.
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
        for (slot, words) in frame_parts(&body.frame).filter(|&(slot, _)| slot != FrameSlot::ReturnAddress) {
            for word in 0..words {
                let slot = SlotRef {
                    instance: id,
                    slot,
                    word,
                };
                if owners.of_slot(slot, 0).is_some_and(|o| !live.has(o)) {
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
        body.items.splice(at..at, code);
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
    words: Vec<(InstanceId, FrameSlot, u8, u32)>,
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
                    words.push((id, slot, w, ws.offset(slot) + u32::from(w)));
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

    fn address(&self, owner: usize) -> Option<u32> {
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

    fn iter(&self) -> impl Iterator<Item = usize> + '_ {
        self.0
            .iter()
            .enumerate()
            .flat_map(|(i, &bits)| (0..64).filter(move |b| bits & (1 << b) != 0).map(move |b| i * 64 + b))
    }
}

/// What a call into the runtime does, as far as the code around it can tell (memory.md 4.3,
/// the runtime contract).
struct Call {
    /// Whether it returns, past the data that follows the call.
    returns: bool,
    /// The registers it reads.
    reads: &'static [usize],
    /// The registers it always writes, so what they held before is dead.
    writes: &'static [usize],
    /// Whether another job may run before it returns.
    yields: bool,
}

/// The contract of `TC symbol`. `None` for a symbol that isn't code.
fn call(symbol: Symbol) -> Option<Call> {
    let returns = |reads, writes| {
        Some(Call {
            returns: true,
            reads,
            writes,
            yields: false,
        })
    };
    let ends = Some(Call {
        returns: false,
        reads: &[],
        writes: &[],
        yields: false,
    });
    match symbol {
        // The test template's end, the restarts and aborts, and the ends of a job or task.
        Symbol::Exit | Symbol::Bailout | Symbol::Poodoo | Symbol::Gojam | Symbol::Abtgo => ends,
        Symbol::Endofjob | Symbol::Taskover | Symbol::Taskend => ends,
        // Its return is the save's: [`Graph::build`] follows it.
        Symbol::Swreturn => ends,
        // Calls whose arguments are the data after them.
        Symbol::Ownword | Symbol::Jobstart | Symbol::Jobstop | Symbol::Taskdsrm => returns(&[], &[]),
        Symbol::Chkfail | Symbol::Alarm | Symbol::Abtstage => returns(&[], &[]),
        Symbol::Engineon | Symbol::Enginoff | Symbol::T5stop => returns(&[], &[]),
        // A due time or a period in A and L.
        Symbol::Taskarm | Symbol::Taskat | Symbol::Tasknext => returns(&[A, L], &[]),
        // A yield loses A and L (and Q, as every call does).
        Symbol::Sleepjob => Some(Call {
            returns: true,
            reads: &[A, L],
            writes: &[A, L],
            yields: true,
        }),
        Symbol::Chang1 => Some(Call {
            returns: true,
            reads: &[],
            writes: &[A, L],
            yields: true,
        }),
        // The routine's CADR, the selected row, the period.
        Symbol::Save | Symbol::Selectp | Symbol::T5start => returns(&[A], &[]),
        Symbol::Agree => returns(&[A, L], &[A, L]),
        Symbol::Limit => returns(&[A], &[A]),
        Symbol::Clocknow => returns(&[], &[A, L]),
        Symbol::Assrtval | Symbol::Failreg | Symbol::Newjob | Symbol::Tasknxt | Symbol::Testend | Symbol::Fbank => None,
    }
}

type NodeId = usize;

/// How control goes from one instruction to the next.
#[derive(Debug, Clone, Copy, PartialEq, Eq)]
enum Edge {
    Flow,
    /// `TC SAVE` into the routine: the save is pending.
    Save,
    /// `SWRETURN` back past the call: the save is done.
    Saved,
}

/// An instruction in one copy of its body.
struct Node {
    instance: InstanceId,
    item: usize,
    succ: Vec<(NodeId, Edge)>,
    reads: Vec<usize>,
    writes: Vec<usize>,
    /// Exchanges, as copies both ways.
    swaps: Vec<(usize, usize)>,
    /// A yield: `TC CHANG1` or `TC SLEEPJOB`.
    yields: bool,
    /// For `TS` of a resume word: the restart points the save commits.
    commits: Option<BTreeSet<NodeId>>,
    /// For `TC OWNWORD`: the job's start, where it may send the job.
    to_start: Option<NodeId>,
}

/// A body's code: where each item is, in words from its entry.
struct Code {
    at: Vec<u32>,
    by_word: HashMap<u32, usize>,
    labels: HashMap<Label, usize>,
}

impl Code {
    fn new(items: &[Item]) -> Self {
        let mut at = Vec::with_capacity(items.len());
        let mut by_word = HashMap::new();
        let mut labels = HashMap::new();
        let mut word = 0;
        let mut pending = Vec::new();
        for (i, item) in items.iter().enumerate() {
            at.push(word);
            match item {
                Item::Label(label) => pending.push(*label),
                Item::Insn { op, .. } => {
                    by_word.insert(word, i);
                    word += if op.is_extended() { 2 } else { 1 };
                }
                Item::Data(_) => word += 1,
            }
            if !matches!(item, Item::Label(_)) {
                for label in pending.drain(..) {
                    labels.insert(label, i);
                }
            }
        }
        Code { at, by_word, labels }
    }
}

/// A copy of a body: a state's or `run`'s one, or a sub's for one call.
struct Copy {
    instance: InstanceId,
    /// Where a sub's return goes.
    ret: Option<NodeId>,
    depth: usize,
}

struct Graph {
    nodes: Vec<Node>,
    /// Each state's and `run`'s entry.
    roots: HashMap<InstanceId, NodeId>,
    /// Each save routine's entry, in each copy that calls it.
    routines: BTreeSet<NodeId>,
}

impl Graph {
    fn build(lir: &Lir, owners: &Owners) -> Result<Graph, Vec<VerifyError>> {
        let codes: IndexVec<InstanceId, Code> = lir.instances.iter().map(|b| Code::new(&b.items)).collect();
        let mut b = Builder {
            lir,
            owners,
            codes: &codes,
            copies: Vec::new(),
            ids: HashMap::new(),
            nodes: Vec::new(),
            work: Vec::new(),
            saves: HashMap::new(),
            routines: BTreeSet::new(),
            roots: HashMap::new(),
            errors: Vec::new(),
        };
        let mut roots = HashMap::new();
        for (id, body) in lir.instances.iter_enumerated() {
            if body.kind != BodyKind::Sub {
                let copy = b.copy(id, None, 0);
                if let Some(entry) = b.at(copy, Label::Entry(id)) {
                    roots.insert(id, entry);
                }
            }
        }
        b.roots = roots;
        while let Some(n) = b.work.pop() {
            b.edges(n);
        }
        if !b.errors.is_empty() {
            return Err(b.errors);
        }
        Ok(Graph {
            nodes: b.nodes.into_iter().map(|(_, n)| n).collect(),
            roots: b.roots,
            routines: b.routines,
        })
    }
}

struct Builder<'a> {
    lir: &'a Lir,
    owners: &'a Owners,
    codes: &'a IndexVec<InstanceId, Code>,
    copies: Vec<Copy>,
    ids: HashMap<(usize, usize), NodeId>,
    /// Each node with its copy.
    nodes: Vec<(usize, Node)>,
    work: Vec<NodeId>,
    /// Each save routine's return, by its label, in the copy of the body that has it.
    saves: HashMap<(usize, Label), NodeId>,
    routines: BTreeSet<NodeId>,
    /// Each state's and `run`'s entry, made before any edge.
    roots: HashMap<InstanceId, NodeId>,
    errors: Vec<VerifyError>,
}

impl Builder<'_> {
    fn copy(&mut self, instance: InstanceId, ret: Option<NodeId>, depth: usize) -> usize {
        self.copies.push(Copy { instance, ret, depth });
        self.copies.len() - 1
    }

    fn fail(&mut self, instance: InstanceId, what: String) {
        self.errors.push(VerifyError::new(Where::Lir(Some(instance)), what));
    }

    /// The node of item `item` of copy `copy`.
    fn node(&mut self, copy: usize, item: usize) -> NodeId {
        if let Some(&n) = self.ids.get(&(copy, item)) {
            return n;
        }
        let instance = self.copies[copy].instance;
        let n = self.nodes.len();
        self.nodes.push((
            copy,
            Node {
                instance,
                item,
                succ: Vec::new(),
                reads: Vec::new(),
                writes: Vec::new(),
                swaps: Vec::new(),
                yields: false,
                commits: None,
                to_start: None,
            },
        ));
        self.ids.insert((copy, item), n);
        self.work.push(n);
        n
    }

    fn at(&mut self, copy: usize, label: Label) -> Option<NodeId> {
        let instance = self.copies[copy].instance;
        let item = *self.codes[instance].labels.get(&label)?;
        Some(self.node(copy, item))
    }

    /// The instruction after item `item`, past any labels and data.
    fn next(&mut self, copy: usize, item: usize) -> Option<NodeId> {
        let items = &self.lir.instances[self.copies[copy].instance].items;
        let next = (item + 1..items.len()).find(|&i| matches!(items[i], Item::Insn { .. }))?;
        Some(self.node(copy, next))
    }

    /// The instruction `words` words past the start of item `item`. A skip into the middle of an
    /// extended instruction would run its second word as another instruction; lowering never
    /// lets one happen (a skip that can happen lands on a `TCF` or a call), so there is none.
    fn skip(&mut self, copy: usize, item: usize, words: u32) -> Option<NodeId> {
        let code = &self.codes[self.copies[copy].instance];
        let target = *code.by_word.get(&(code.at[item] + words))?;
        Some(self.node(copy, target))
    }

    /// The instruction before item `item`, if nothing but labels is between.
    fn prev(&self, instance: InstanceId, item: usize) -> Option<(Op, &Operand)> {
        let items = &self.lir.instances[instance].items;
        items[..item].iter().rev().find_map(|i| match i {
            Item::Label(_) => None,
            Item::Insn { op, operand, .. } => Some(Some((*op, operand))),
            Item::Data(_) => Some(None),
        })?
    }

    /// Enters `callee`: a sub gets a copy for this call, which returns to `ret`; a state or `run`
    /// is the one copy.
    fn enter(&mut self, n: NodeId, copy: usize, callee: InstanceId, ret: Option<NodeId>) -> Option<NodeId> {
        let instance = self.copies[copy].instance;
        let Some(body) = self.lir.instances.get(callee) else {
            self.fail(instance, format!("goes to {callee}, which isn't an instance"));
            return None;
        };
        match (body.kind, ret) {
            (BodyKind::Sub, Some(ret)) => {
                let depth = self.copies[copy].depth + 1;
                if depth > self.lir.instances.len() {
                    self.fail(instance, format!("calls {callee}, which calls itself"));
                    return None;
                }
                let c = self.copy(callee, Some(ret), depth);
                self.at(c, Label::Entry(callee))
            }
            (BodyKind::Sub, None) => {
                self.fail(instance, format!("goes to the sub {callee} without a return"));
                None
            }
            (_, Some(_)) => {
                self.fail(instance, format!("calls {callee}, which isn't a sub"));
                None
            }
            (_, None) => {
                let _ = n;
                self.roots.get(&callee).copied()
            }
        }
    }

    fn edges(&mut self, n: NodeId) {
        let (copy, item) = (self.nodes[n].0, self.nodes[n].1.item);
        let instance = self.copies[copy].instance;
        let Item::Insn { op, operand, .. } = &self.lir.instances[instance].items[item] else {
            unreachable!("only instructions are nodes")
        };
        let (op, operand) = (*op, operand.clone());
        let [m, m2] = self.owners.of(op, &operand);
        let mut node = Node {
            instance,
            item,
            succ: Vec::new(),
            reads: Vec::new(),
            writes: Vec::new(),
            swaps: Vec::new(),
            yields: false,
            commits: None,
            to_start: None,
        };
        let flow = |node: &mut Node, to: Option<NodeId>| {
            if let Some(to) = to {
                node.succ.push((to, Edge::Flow));
            }
        };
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
            Op::Dxch if operand == Operand::Runtime(Symbol::Fbank) => {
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

        // Where it goes.
        let next = |b: &mut Self| b.next(copy, item);
        match (op, &operand) {
            (Op::Tcf, Operand::Label(Label::Entry(callee))) => {
                let to = self.enter(n, copy, *callee, None);
                flow(&mut node, to);
            }
            (Op::Tcf | Op::Bzf | Op::Bzmf, Operand::Label(label)) => {
                let to = self.at(copy, *label);
                flow(&mut node, to);
                if op != Op::Tcf {
                    let to = next(self);
                    flow(&mut node, to);
                }
            }
            (Op::Tcf, Operand::Runtime(Symbol::Swreturn)) => {
                // The routine this is the end of: the last before it.
                let routine = self.lir.instances[instance].items[..item].iter().rev().find_map(|i| match i {
                    Item::Label(label @ Label::Save(..)) => Some(*label),
                    _ => None,
                });
                match routine.and_then(|r| self.saves.get(&(copy, r)).copied()) {
                    Some(ret) => node.succ.push((ret, Edge::Saved)),
                    None => self.fail(
                        instance,
                        "`TCF SWRETURN` outside a save routine that `TC SAVE` enters".to_string(),
                    ),
                }
            }
            (Op::Tcf, Operand::Runtime(s)) => {
                if call(*s).is_none_or(|c| c.returns) {
                    self.fail(instance, format!("`TCF {s}`, which isn't an end"));
                }
            }
            (Op::Tc, Operand::Label(Label::Entry(callee))) => {
                node.writes.push(Q);
                let ret = next(self);
                let to = self.enter(n, copy, *callee, ret);
                flow(&mut node, to);
            }
            (Op::Tc, Operand::Runtime(Symbol::Save)) => {
                node.reads.push(A);
                node.writes.push(Q);
                let routine = match self.prev(instance, item) {
                    Some((Op::Caf, Operand::Cadr(label))) => Some(*label),
                    _ => None,
                };
                let ret = next(self);
                match (routine, ret) {
                    (Some(routine), Some(ret)) => {
                        if self.saves.insert((copy, routine), ret).is_some_and(|r| r != ret) {
                            self.fail(instance, format!("two saves call {routine}"));
                        }
                        if let Some(entry) = self.at(copy, routine) {
                            self.routines.insert(entry);
                            node.succ.push((entry, Edge::Save));
                        }
                    }
                    _ => self.fail(
                        instance,
                        "`TC SAVE` that doesn't follow `CAF` of a routine's CADR".to_string(),
                    ),
                }
            }
            (Op::Tc, Operand::Runtime(s)) => {
                node.writes.push(Q);
                match call(*s) {
                    Some(c) => {
                        node.reads.extend(c.reads);
                        node.writes.extend(c.writes);
                        node.yields = c.yields;
                        if c.returns {
                            let to = next(self);
                            flow(&mut node, to);
                        }
                    }
                    None => self.fail(instance, format!("`TC {s}`, which isn't code")),
                }
                if *s == Symbol::Ownword {
                    let job = self.job(instance, item);
                    node.to_start = job.and_then(|job| self.roots.get(&entry_of(job.resume.start())).copied());
                }
            }
            (Op::Tc, _) => self.fail(instance, format!("`TC {operand}`, which is neither a sub nor the runtime")),
            (Op::Return, _) => {
                node.reads.push(Q);
                match self.copies[copy].ret {
                    Some(ret) => flow(&mut node, Some(ret)),
                    None => self.fail(instance, "returns, but isn't a sub's call".to_string()),
                }
            }
            (Op::Dxch, Operand::Runtime(Symbol::Fbank)) => match self.prev(instance, item) {
                Some((Op::Dca, Operand::Far(callee))) => {
                    let callee = *callee;
                    let ret = match self.lir.instances.get(callee).map(|b| b.kind) {
                        Some(BodyKind::Sub) => next(self),
                        _ => None,
                    };
                    let to = self.enter(n, copy, callee, ret);
                    flow(&mut node, to);
                }
                Some((
                    Op::Dca,
                    Operand::Slot(SlotRef {
                        instance: whose,
                        slot: FrameSlot::ReturnAddress,
                        ..
                    }),
                )) if *whose == instance => match self.copies[copy].ret {
                    Some(ret) => flow(&mut node, Some(ret)),
                    None => self.fail(instance, "returns to another bank, but isn't a sub's call".to_string()),
                },
                _ => self.fail(
                    instance,
                    "`DXCH FBANK` after neither a far pair nor its own return address".to_string(),
                ),
            },
            (Op::Ccs, operand) => {
                // A request word and `NEWJOB` are never negative: `CCS` goes on to the next word
                // or skips one.
                let words: &[u32] = if matches!(operand, Operand::Request { .. } | Operand::Runtime(Symbol::Newjob)) {
                    &[1, 2]
                } else {
                    &[1, 2, 3, 4]
                };
                for &w in words {
                    let to = self.skip(copy, item, w);
                    flow(&mut node, to);
                }
            }
            (Op::Ts, operand) => {
                // On overflow `TS` skips the next word. A that the instruction just before (with
                // no label between, where another path could come in) loaded from memory holds
                // 15 bits, so can't have overflowed.
                let to = next(self);
                flow(&mut node, to);
                let loaded = matches!(
                    item.checked_sub(1).map(|i| &self.lir.instances[instance].items[i]),
                    Some(Item::Insn {
                        op: Op::Ca | Op::Cae | Op::Caf | Op::Cs | Op::Dca | Op::Dcs | Op::Xch | Op::Dxch,
                        ..
                    })
                );
                if !loaded {
                    let to = self.skip(copy, item, 2);
                    flow(&mut node, to);
                }
                if let Operand::ResumeWord(row) = operand {
                    node.commits = Some(self.commits(instance, item, *row));
                }
            }
            _ => {
                let to = next(self);
                flow(&mut node, to);
            }
        }
        node.succ.dedup();
        self.nodes[n].1 = node;
    }

    /// The job whose row follows `TC OWNWORD` at `item`.
    fn job(&self, instance: InstanceId, item: usize) -> Option<&crate::lir::Job> {
        let Some(Item::Data(row)) = self.lir.instances[instance].items.get(item + 1) else {
            return None;
        };
        self.lir.jobs.iter().find(|job| job.row.word() == *row)
    }

    /// The restart points `TS` of `row`'s resume word at `item` commits: the entry of the point
    /// the `CAF` before it loads, none for 0, or any of the job's if it isn't a constant.
    fn commits(&self, instance: InstanceId, item: usize, row: Row) -> BTreeSet<NodeId> {
        let Some(job) = self.lir.jobs.iter().find(|job| job.row == row) else {
            return BTreeSet::new();
        };
        let point = match self.prev(instance, item) {
            Some((Op::Caf, Operand::Const(k))) => match self.lir.consts.get(*k) {
                Some(Words::Single(w)) => Some(w.bits()),
                _ => None,
            },
            _ => None,
        };
        let entries: Vec<Label> = match point {
            Some(0) => Vec::new(),
            Some(k) => job.resume.iter().filter(|(p, _)| p.number() == k).map(|(_, l)| l).collect(),
            None => job.resume.iter().map(|(_, l)| l).collect(),
        };
        entries
            .into_iter()
            .filter_map(|l| self.roots.get(&entry_of(l)).copied())
            .collect()
    }
}

fn entry_of(label: Label) -> InstanceId {
    match label {
        Label::Entry(i) | Label::Block(i, _) | Label::Local(i, _) | Label::Save(i, _) | Label::Checkpoint(i, _) => i,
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
                Edge::Flow => (restart.clone(), commit.clone()),
                // The save is pending: a restart runs the routine again. Until it commits a
                // point, the job's are the ones before.
                Edge::Save => (BTreeSet::from([s]), restart.clone()),
                Edge::Saved => (commit.clone(), commit.clone()),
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

fn interference(lir: &Lir, graph: &Graph, owners: &Owners, live: &Live) -> Vec<VerifyError> {
    let mut sharing: HashMap<u32, Vec<usize>> = HashMap::new();
    for owner in REGISTERS..owners.len() {
        sharing.entry(owners.address(owner).expect("a word")).or_default().push(owner);
    }
    sharing.retain(|_, owners| owners.len() > 1);
    let mut errors = Vec::new();
    let mut reported = HashSet::new();
    // Words of different contexts never share: an interrupt or another job can run between any
    // two instructions.
    for group in sharing.values() {
        for (i, &a) in group.iter().enumerate() {
            for &b in &group[i + 1..] {
                if owners.contexts[a - REGISTERS] != owners.contexts[b - REGISTERS] && reported.insert((a, b)) {
                    let (ia, ib) = (owners.words[a - REGISTERS].0, owners.words[b - REGISTERS].0);
                    errors.push(VerifyError::new(
                        Where::Lir(Some(ia)),
                        format!(
                            "{} and {} share FRAMES + {}, but {ia} and {ib} run in different contexts",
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
                "{} and {} share FRAMES + {address}, but {what} at `{insn}`",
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

fn classes(graph: &Graph, owners: &Owners, live: &Live) -> Classes {
    let mut class = vec![Class::Transient; owners.len()];
    let mut seen = vec![false; owners.len()];
    let raise = |set: &Set, to: Class, class: &mut Vec<Class>| {
        for o in set.iter().filter(|&o| o >= REGISTERS) {
            class[o] = class[o].max(to);
        }
    };
    for (i, node) in graph.nodes.iter().enumerate() {
        for o in node.reads.iter().chain(&node.writes).chain(node.swaps.iter().map(|(_, m)| m)) {
            seen[*o] = true;
        }
        if node.yields {
            raise(&live.outs[i], Class::YieldLive, &mut class);
        }
    }
    for &r in &graph.routines {
        raise(&live.ins[r], Class::SaveInput, &mut class);
    }
    for &r in graph.roots.values() {
        raise(&live.ins[r], Class::RestartLive, &mut class);
    }
    let mut classes = Classes::default();
    for o in REGISTERS..owners.len() {
        let (instance, slot, _, _) = owners.words[o - REGISTERS];
        let held = class[o] > Class::Transient;
        if seen[o] || held {
            let c = classes.of.entry((instance, slot)).or_insert(class[o]);
            *c = (*c).max(class[o]);
        }
    }
    classes
}

#[cfg(test)]
mod tests;
