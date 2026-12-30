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
//! - two other jobs switch only where one yields (`CHANG1`, `SLEEPJOB`) or restarts, so their
//!   words may share if neither is live across a switch: after a yield, or where a restart
//!   resumes. A job whose words another context's code touches is never let share with another
//!   job.
//!
//! What a call into the runtime reads, writes and whether it returns is the runtime's contract
//! ([`call`]), from runtime/interface.moon and the code in runtime/.

use std::collections::{BTreeSet, HashMap, HashSet};

use agc::{Word, arith::Words, isa::Op, runtime::Symbol};
use syntax::index::IndexVec;

use super::{VerifyError, Where};
use crate::{
    layout::{Frames, frame_parts},
    lir::{Context, FrameSlot, InstanceId, Item, Label, Lir, Operand, Row, SlotRef},
    mir::BodyKind,
};

/// Checks `frames` against `lir`'s code.
pub fn check(lir: &Lir, frames: &Frames) -> Result<(), Vec<VerifyError>> {
    let owners = Owners::new(lir, frames);
    let graph = Graph::build(lir, &owners)?;
    let restarts = restarts(lir, &graph);
    let live = liveness(&graph, &owners, &restarts);
    let errors = interference(lir, &graph, &owners, &live, &restarts);
    if errors.is_empty() { Ok(()) } else { Err(errors) }
}

/// A request mask's bits are below the sign bit, so a mask is never negative.
const _: () = assert!(crate::lir::REQUEST_BITS < 15);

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
        // Its return is the save's, and an exit's dispatch goes on to the point its save
        // committed: [`Graph::build`] follows them.
        Symbol::Swreturn | Symbol::Resumego => ends,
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
    /// The body's length in words.
    end: u32,
}

/// Where a skip lands, in the items of its body.
#[derive(Debug, Clone, Copy, PartialEq, Eq)]
pub enum Landing {
    /// On the start of this item, an instruction.
    Insn(usize),
    /// On this item, a word of data.
    Data(usize),
    /// On the second word of this item, an extended instruction.
    Inside(usize),
    PastEnd,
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
                Item::Data(_) | Item::Cadr(_) => word += 1,
                Item::Fits => {}
            }
            if !matches!(item, Item::Label(_) | Item::Fits) {
                for label in pending.drain(..) {
                    labels.insert(label, i);
                }
            }
        }
        Code {
            at,
            by_word,
            labels,
            end: word,
        }
    }

    /// Where a skip of `words` words from the start of item `item` lands.
    fn landing(&self, items: &[Item], item: usize, words: u32) -> Landing {
        let target = self.at[item] + words;
        if let Some(&i) = self.by_word.get(&target) {
            return Landing::Insn(i);
        }
        if target >= self.end {
            return Landing::PastEnd;
        }
        // Not an instruction's start, so in a word of data or an extended instruction's second.
        let i = (0..items.len())
            .rev()
            .find(|&i| self.at[i] <= target && matches!(items[i], Item::Insn { .. } | Item::Data(_)))
            .expect("a word inside the body is some item's");
        if self.at[i] == target {
            Landing::Data(i)
        } else {
            Landing::Inside(i)
        }
    }
}

/// Where a `TS` or `CCS` at `item` of `items` can skip to, in words past its start: 2 for a `TS`
/// that may overflow (it skips the next word); 1 to 4 for a `CCS`, or 1 and 2 on a word that is
/// never negative; none for anything else.
fn skips(items: &[Item], item: usize) -> &'static [u32] {
    match &items[item] {
        Item::Insn { op: Op::Ts, .. } if !matches!(items[..item].last(), Some(Item::Fits)) && may_overflow(&items[..item]) => {
            &[2]
        }
        // A request word and `NEWJOB` are never negative, so `CCS` goes on to the next word or
        // skips one: a request mask has bits only below the sign (asserted at the top), a
        // select's word is a row plus one, and `NEWJOB` is the runtime's, a job's address or zero
        // (memory.md 4.3's contract).
        Item::Insn {
            op: Op::Ccs,
            operand: Operand::Request { .. } | Operand::Runtime(Symbol::Newjob),
            ..
        } => &[1, 2],
        Item::Insn { op: Op::Ccs, .. } => &[1, 2, 3, 4],
        _ => &[],
    }
}

/// A skip that doesn't land on an instruction: a `TS` that may overflow or a `CCS`.
#[derive(Debug, Clone, Copy, PartialEq, Eq)]
pub struct StraySkip {
    pub instance: InstanceId,
    pub item: usize,
    pub words: u32,
    pub landing: Landing,
}

/// Every skip in `lir` that doesn't land on an instruction, reached or not. [`check`] refuses
/// the ones it reaches; the compiler reports an `@asm` one to its user (E0305) before that.
pub fn stray_skips(lir: &Lir) -> Vec<StraySkip> {
    let mut stray = Vec::new();
    for (instance, body) in lir.instances.iter_enumerated() {
        let code = Code::new(&body.items);
        for item in 0..body.items.len() {
            for &words in skips(&body.items, item) {
                let landing = code.landing(&body.items, item, words);
                if !matches!(landing, Landing::Insn(_)) {
                    stray.push(StraySkip {
                        instance,
                        item,
                        words,
                        landing,
                    });
                }
            }
        }
    }
    stray
}

/// `item`, an instruction, as the assembly shows it.
fn shown(item: &Item) -> String {
    match item {
        Item::Insn { op, operand, .. } => format!("{op} {operand}"),
        Item::Data(word) => format!("{word:?}"),
        _ => unreachable!("only instructions and data take words"),
    }
}

impl Landing {
    /// Where it lands, for an error: "onto data", "into `DCA x`", "past the body's end".
    pub fn describe(self, items: &[Item]) -> String {
        match self {
            Landing::Insn(i) => format!("onto `{}`", shown(&items[i])),
            Landing::Data(_) => "onto data".to_string(),
            Landing::Inside(i) => format!("into the middle of `{}`", shown(&items[i])),
            Landing::PastEnd => "past the body's end".to_string(),
        }
    }
}

/// A copy of a body: a state's or `run`'s one, or a sub's for one call.
struct Copy {
    instance: InstanceId,
    /// Where a sub's return goes.
    ret: Option<NodeId>,
    depth: usize,
    /// In a copy for one save routine of an exit's table: that routine. An exit's dispatch
    /// enters each routine in a copy of its own, so that what follows the save goes only to the
    /// arm that routine commits.
    choice: Option<Label>,
}

struct Graph {
    nodes: Vec<Node>,
    /// Each state's and `run`'s entry.
    roots: HashMap<InstanceId, NodeId>,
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
    /// Each state's and `run`'s entry, made before any edge.
    roots: HashMap<InstanceId, NodeId>,
    errors: Vec<VerifyError>,
}

impl<'a> Builder<'a> {
    fn copy(&mut self, instance: InstanceId, ret: Option<NodeId>, depth: usize) -> usize {
        self.copies.push(Copy {
            instance,
            ret,
            depth,
            choice: None,
        });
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
        let Some(&item) = self.codes[instance].labels.get(&label) else {
            self.fail(instance, format!("goes to {label:?}, which isn't in it"));
            return None;
        };
        Some(self.node(copy, item))
    }

    /// The instruction after item `item`, past any labels and data: code that goes on past its
    /// body's last instruction is refused.
    fn next(&mut self, copy: usize, item: usize) -> Option<NodeId> {
        let instance = self.copies[copy].instance;
        let items = &self.lir.instances[instance].items;
        let Some(next) = (item + 1..items.len()).find(|&i| matches!(items[i], Item::Insn { .. })) else {
            self.fail(instance, format!("item {item} goes on past the body's end"));
            return None;
        };
        Some(self.node(copy, next))
    }

    /// The instruction `words` words past the start of item `item`. A skip into the middle of an
    /// extended instruction would run its second word as another instruction, and one into data
    /// or past the body would run what isn't code: each is refused.
    fn skip(&mut self, copy: usize, item: usize, words: u32) -> Option<NodeId> {
        let instance = self.copies[copy].instance;
        let items = &self.lir.instances[instance].items;
        match self.codes[instance].landing(items, item, words) {
            Landing::Insn(target) => Some(self.node(copy, target)),
            landing => {
                let what = format!(
                    "`{}` (item {item}) can skip {words} words, {}",
                    shown(&items[item]),
                    landing.describe(items)
                );
                self.fail(instance, what);
                None
            }
        }
    }

    /// The instruction just before item `item`, if nothing is between: a label is where another
    /// path can come in, so what comes before one says nothing of the registers there.
    fn prev(&self, instance: InstanceId, item: usize) -> Option<(Op, &Operand)> {
        match self.lir.instances[instance].items[..item].last()? {
            Item::Insn { op, operand, .. } => Some((*op, operand)),
            _ => None,
        }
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
        // A workspace word with no owner would be one liveness doesn't track: refused.
        if let Operand::Slot(_) = operand {
            if m.is_none() {
                self.fail(instance, format!("`{op:?} {operand}` names no word of a workspace"));
            } else if op.is_double() && m2.is_none() {
                self.fail(
                    instance,
                    format!("`{op:?} {operand}` names a workspace word with no second word"),
                );
            }
        }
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
            (Op::Tcf, Operand::Runtime(Symbol::Resumego)) => match self.copies[copy].choice {
                // The arm's entry, which the routine committed.
                Some(routine) => {
                    for to in self.committed(instance, routine) {
                        flow(&mut node, Some(to));
                    }
                }
                None => self.fail(instance, "`TCF RESUMEGO` after no save through an exit's table".to_string()),
            },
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
                match self.prev(instance, item) {
                    Some((Op::Caf, Operand::Cadr(label))) => {
                        let label = *label;
                        self.save(&mut node, copy, item, label);
                    }
                    Some((Op::Caf, Operand::Label(table))) => {
                        // An exit's dispatch: each routine of the table, in its own copy.
                        let table = self.table(instance, *table);
                        if table.is_empty() {
                            self.fail(instance, "`TC SAVE` of a table with no routines".to_string());
                        }
                        for routine in table {
                            let Copy { ret, depth, .. } = self.copies[copy];
                            let choice = self.copy(instance, ret, depth);
                            self.copies[choice].choice = Some(routine);
                            self.save(&mut node, choice, item, routine);
                        }
                    }
                    _ => self.fail(
                        instance,
                        "`TC SAVE` that doesn't follow `CAF` of a routine's CADR or of a table".to_string(),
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
                    match self.job(instance, item) {
                        Some(job) => match self.roots.get(&entry_of(job.resume.start())) {
                            Some(&start) => node.to_start = Some(start),
                            None => self.fail(instance, format!("`TC OWNWORD` of {}, whose start has no code", job.row)),
                        },
                        None => self.fail(instance, "`TC OWNWORD` that isn't followed by a job's row".to_string()),
                    }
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
            (Op::Ccs, _) => {
                for &w in skips(&self.lir.instances[instance].items, item) {
                    let to = self.skip(copy, item, w);
                    flow(&mut node, to);
                }
            }
            (Op::Ts, operand) => {
                // On overflow `TS` skips the next word, which must be an instruction's start. A
                // `TS` the lowering marks [`Item::Fits`] never skips: range analysis proved the
                // sum fits (its claim, which this pass doesn't repeat; `--verify-analyses` keeps
                // the guard and tests it), or the arithmetic before can't overflow.
                let to = next(self);
                flow(&mut node, to);
                for &w in skips(&self.lir.instances[instance].items, item) {
                    let to = self.skip(copy, item, w);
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

    /// `TC SAVE` at `item` into `routine`, in copy `copy`: the routine returns past the call.
    fn save(&mut self, node: &mut Node, copy: usize, item: usize, routine: Label) {
        let instance = self.copies[copy].instance;
        let Some(ret) = self.next(copy, item) else { return };
        if self.saves.insert((copy, routine), ret).is_some_and(|r| r != ret) {
            self.fail(instance, format!("two saves call {routine}"));
        }
        if let Some(entry) = self.at(copy, routine) {
            node.succ.push((entry, Edge::Save));
        }
    }

    /// The routines of the exit's table at `table`.
    fn table(&self, instance: InstanceId, table: Label) -> Vec<Label> {
        let items = &self.lir.instances[instance].items;
        let Some(at) = items.iter().position(|item| *item == Item::Label(table)) else {
            return Vec::new();
        };
        items[at + 1..]
            .iter()
            .map_while(|item| match item {
                Item::Cadr(routine) => Some(*routine),
                _ => None,
            })
            .collect()
    }

    /// The restart points `routine`, a save routine of an exit's table, commits: those of its
    /// `TS` of the resume word.
    fn committed(&mut self, instance: InstanceId, routine: Label) -> BTreeSet<NodeId> {
        let items = &self.lir.instances[instance].items;
        let start = self.codes[instance].labels.get(&routine).copied().unwrap_or(items.len());
        // Up to the routine's end, `TCF SWRETURN`.
        let mut ts = None;
        for (at, item) in items.iter().enumerate().skip(start) {
            match item {
                Item::Insn {
                    op: Op::Ts,
                    operand: Operand::ResumeWord(row),
                    ..
                } => {
                    ts = Some((at, *row));
                    break;
                }
                Item::Insn { op, operand, .. } if crate::lir::leaves(*op, operand) => break,
                _ => {}
            }
        }
        match ts {
            Some((at, row)) => self.commits(instance, at, row),
            None => {
                self.fail(instance, format!("{routine}, in an exit's table, commits no point"));
                BTreeSet::new()
            }
        }
    }

    /// The job whose row follows `TC OWNWORD` at `item`.
    fn job(&self, instance: InstanceId, item: usize) -> Option<&'a crate::lir::Job> {
        let lir = self.lir;
        let Some(Item::Data(row)) = lir.instances[instance].items.get(item + 1) else {
            return None;
        };
        lir.jobs.iter().find(|job| job.row.word() == *row)
    }

    /// The restart points `TS` of `row`'s resume word at `item` commits: the entry of the point
    /// the `CAF` before it loads, none for 0, or any of the job's if it isn't a constant.
    fn commits(&mut self, instance: InstanceId, item: usize, row: Row) -> BTreeSet<NodeId> {
        let Some(job) = self.lir.jobs.iter().find(|job| job.row == row) else {
            self.fail(instance, format!("writes the resume word of {row:?}, which is no job's"));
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
        if let Some(k) = point.filter(|&k| k != 0 && entries.is_empty()) {
            self.fail(instance, format!("commits point {k}, which isn't one of its job's"));
        }
        let mut commits = BTreeSet::new();
        for label in entries {
            match self.roots.get(&entry_of(label)) {
                Some(&n) => {
                    commits.insert(n);
                }
                None => self.fail(
                    instance,
                    format!("commits a point that resumes at {label:?}, which has no code"),
                ),
            }
        }
        commits
    }
}

/// Whether A can hold an overflow after `before`, the code before a `TS`: whether the last
/// instruction to set A, with no label between, is an add, or there is none. A load, a product, a
/// quotient or an exchange leaves 15 bits in A, and so does a `TS`, which leaves ±1 if it skips.
///
/// Only a label is taken as a join, where a path the code before doesn't show comes in. A skip's
/// target is one too, with no label, but the path a skip brings never holds an overflow: `CCS`
/// leaves 15 bits in A (|x| − 1 of a word) and a `TS` that skips leaves ±1. So what the code
/// before the target says of A holds for the skipping path as well.
fn may_overflow(before: &[Item]) -> bool {
    for item in before.iter().rev() {
        match item {
            Item::Insn { op, operand, .. } => match op {
                Op::Ad | Op::Su | Op::Ads => return true,
                Op::Dxch if *operand == Operand::Runtime(Symbol::Fbank) => return true,
                Op::Ca | Op::Cae | Op::Caf | Op::Cs | Op::Dca | Op::Dcs | Op::Xch | Op::Dxch => return false,
                Op::Mp | Op::Dv | Op::Das | Op::Ccs | Op::Ts => return false,
                // These leave an overflow in A as it is.
                Op::Mask | Op::Lxch | Op::Qxch | Op::Bzf | Op::Bzmf | Op::Noop | Op::Inhint | Op::Relint | Op::Index => {}
                // What a call leaves in A is the callee's.
                Op::Tc | Op::Tcf | Op::Return => return true,
            },
            Item::Fits => {}
            Item::Label(_) | Item::Data(_) | Item::Cadr(_) => return true,
        }
    }
    true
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

/// Whether two jobs never run at once: both are in programs, no program lists both, and no code
/// of either touches a word of another context or has its own touched from one.
fn apart<'a>(lir: &'a Lir, graph: &Graph, owners: &Owners) -> (impl Fn(Row, Row) -> bool + 'a, HashSet<Context>) {
    let mut crossing = HashSet::new();
    for node in &graph.nodes {
        let here = lir.instances[node.instance].context;
        let swapped = node.swaps.iter().flat_map(|&(x, y)| [x, y]);
        for owner in node.reads.iter().chain(&node.writes).copied().chain(swapped) {
            if let Some(&there) = owner.checked_sub(REGISTERS).and_then(|w| owners.contexts.get(w))
                && there != here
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
    let mut sharing: HashMap<u32, Vec<usize>> = HashMap::new();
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
            switch_live.union(&live.outs[i]);
        }
        for &r in restarts[i].iter().chain(&node.to_start) {
            switch_live.union(&live.ins[r]);
        }
    }
    for group in sharing.values() {
        for (i, &a) in group.iter().enumerate() {
            for &b in &group[i + 1..] {
                let (ca, cb) = (owners.contexts[a - REGISTERS], owners.contexts[b - REGISTERS]);
                if ca == cb {
                    continue;
                }
                let why = match (ca, cb) {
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
                            "{} and {} share FRAMES + {}, but {why}",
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

#[cfg(test)]
mod tests;
