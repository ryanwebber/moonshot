//! The instruction graph of a program's LIR: every path its code can take, one node per
//! instruction in each copy of its body. Each state and each task's `run` is one piece of the
//! graph; each call of a sub gets its own copy of the sub, which returns only to its caller. A
//! save routine is entered from the `TC SAVE` that names its CADR and returns, at `SWRETURN`, past
//! that call; an exit's dispatch enters each routine of its table in a copy of its own.
//!
//! The overlay verifier and WCET both read it. Each edge says how control gets there, so that a
//! reader can weigh a path (proposal timing, 2.1); what an instruction reads and writes is the
//! verifier's own business.

use std::collections::{BTreeSet, HashMap};

use agc::{arith::Words, isa::Op, runtime::Symbol};
use syntax::index::IndexVec;

use crate::{
    lir::{FrameSlot, InstanceId, Item, Job, Label, Lir, Operand, Row, SlotRef},
    mir::BodyKind,
    verify::{VerifyError, Where},
};

/// A register a runtime call reads or writes.
#[derive(Debug, Clone, Copy, PartialEq, Eq)]
pub enum Reg {
    A,
    L,
    Q,
}

/// What a call into the runtime does, as the code that calls it needs to know.
pub struct Call {
    /// Whether it returns, past the data that follows the call.
    pub returns: bool,
    /// The registers it reads.
    pub reads: &'static [Reg],
    /// The registers it always writes, so what they held before is dead.
    pub writes: &'static [Reg],
    /// Whether another job may run before it returns.
    pub yields: bool,
}

/// The contract of `TC symbol`, from runtime/interface.moon and the code in runtime/. `None` for a
/// symbol that isn't code.
#[must_use]
pub fn call(symbol: Symbol) -> Option<Call> {
    use Reg::{A, L};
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

pub type NodeId = usize;

/// How control goes from one instruction to the next.
#[derive(Debug, Clone, Copy, PartialEq, Eq)]
pub enum Edge {
    /// Falling through to the next instruction.
    Next,
    /// A transfer: `TCF`, a taken `BZF` or `BZMF`, a sub's call or return, a far call.
    Jump,
    /// `TS`'s skip on overflow, or one of `CCS`'s, this many words past the instruction's start.
    Skip(u8),
    /// A `BZF` or `BZMF` falling through, which takes one MCT more than when it jumps.
    NotTaken,
    /// `TC SAVE` into the routine: the save is pending.
    Save,
    /// `SWRETURN` back past the call: the save is done.
    Saved,
    /// A call into the runtime that comes back here (past its data), or `RESUMEGO`'s dispatch
    /// into the arm its save committed.
    Call(Symbol),
}

/// An instruction in one copy of its body.
pub struct Node {
    pub instance: InstanceId,
    pub item: usize,
    pub succ: Vec<(NodeId, Edge)>,
    /// For `TS` of a resume word: the restart points the save commits.
    pub commits: Option<BTreeSet<NodeId>>,
    /// For `TC OWNWORD`: the job's start, where it may send the job.
    pub to_start: Option<NodeId>,
}

pub struct Graph {
    pub nodes: Vec<Node>,
    /// Each state's and `run`'s entry.
    pub roots: HashMap<InstanceId, NodeId>,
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
        // skips one: a request mask has bits only below the sign (asserted in the overlay
        // verifier), a select's word is a row plus one, and `NEWJOB` is the runtime's, a job's
        // address or zero (memory.md 4.3's contract).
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

/// Every skip in `lir` that doesn't land on an instruction, reached or not. [`Graph::build`]
/// refuses the ones it reaches; the compiler reports an `@asm` one to its user (E0305) before
/// that.
#[must_use]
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
    #[must_use]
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

impl Graph {
    /// The graph of `lir`'s code, or why it can't be followed: a jump to a label the body hasn't,
    /// a skip into data or past the end, a call the runtime doesn't have.
    pub fn build(lir: &Lir) -> Result<Graph, Vec<VerifyError>> {
        let codes: IndexVec<InstanceId, Code> = lir.instances.iter().map(|b| Code::new(&b.items)).collect();
        let mut b = Builder {
            lir,
            codes: &codes,
            copies: Vec::new(),
            ids: HashMap::new(),
            nodes: Vec::new(),
            node_copy: Vec::new(),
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
            nodes: b.nodes,
            roots: b.roots,
        })
    }
}

struct Builder<'a> {
    lir: &'a Lir,
    codes: &'a IndexVec<InstanceId, Code>,
    copies: Vec<Copy>,
    ids: HashMap<(usize, usize), NodeId>,
    nodes: Vec<Node>,
    /// Each node's copy.
    node_copy: Vec<usize>,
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
        self.node_copy.push(copy);
        self.nodes.push(Node {
            instance,
            item,
            succ: Vec::new(),
            commits: None,
            to_start: None,
        });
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

    /// The instruction just before item `item`, if nothing is between.
    fn prev(&self, instance: InstanceId, item: usize) -> Option<(Op, &Operand)> {
        prev(&self.lir.instances[instance].items, item)
    }

    /// Enters `callee`: a sub gets a copy for this call, which returns to `ret`; a state or `run`
    /// is the one copy.
    fn enter(&mut self, copy: usize, callee: InstanceId, ret: Option<NodeId>) -> Option<NodeId> {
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
            (_, None) => self.roots.get(&callee).copied(),
        }
    }

    fn edges(&mut self, n: NodeId) {
        let item = self.nodes[n].item;
        let copy = self.copy_of(n);
        let instance = self.copies[copy].instance;
        let Item::Insn { op, operand, .. } = &self.lir.instances[instance].items[item] else {
            unreachable!("only instructions are nodes")
        };
        let (op, operand) = (*op, operand.clone());
        let mut node = Node {
            instance,
            item,
            succ: Vec::new(),
            commits: None,
            to_start: None,
        };
        let go = |node: &mut Node, to: Option<NodeId>, edge: Edge| {
            if let Some(to) = to {
                node.succ.push((to, edge));
            }
        };
        let next = |b: &mut Self| b.next(copy, item);
        match (op, &operand) {
            (Op::Tcf, Operand::Label(Label::Entry(callee))) => {
                let to = self.enter(copy, *callee, None);
                go(&mut node, to, Edge::Jump);
            }
            (Op::Tcf | Op::Bzf | Op::Bzmf, Operand::Label(label)) => {
                let to = self.at(copy, *label);
                go(&mut node, to, Edge::Jump);
                if op != Op::Tcf {
                    let to = next(self);
                    go(&mut node, to, Edge::NotTaken);
                }
            }
            (Op::Tcf, Operand::Runtime(Symbol::Resumego)) => match self.copies[copy].choice {
                // The arm's entry, which the routine committed.
                Some(routine) => {
                    for to in self.committed(instance, routine) {
                        go(&mut node, Some(to), Edge::Call(Symbol::Resumego));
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
                let ret = next(self);
                let to = self.enter(copy, *callee, ret);
                go(&mut node, to, Edge::Jump);
            }
            (Op::Tc, Operand::Runtime(Symbol::Save)) => match self.prev(instance, item) {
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
            },
            (Op::Tc, Operand::Runtime(s)) => {
                match call(*s) {
                    Some(c) => {
                        if c.returns {
                            let to = next(self);
                            go(&mut node, to, Edge::Call(*s));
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
            (Op::Return, _) => match self.copies[copy].ret {
                Some(ret) => go(&mut node, Some(ret), Edge::Jump),
                None => self.fail(instance, "returns, but isn't a sub's call".to_string()),
            },
            (Op::Dxch, Operand::Runtime(Symbol::Fbank)) => match self.prev(instance, item) {
                Some((Op::Dca, Operand::Far(callee))) => {
                    let callee = *callee;
                    let ret = match self.lir.instances.get(callee).map(|b| b.kind) {
                        Some(BodyKind::Sub) => next(self),
                        _ => None,
                    };
                    let to = self.enter(copy, callee, ret);
                    go(&mut node, to, Edge::Jump);
                }
                Some((
                    Op::Dca,
                    Operand::Slot(SlotRef {
                        instance: whose,
                        slot: FrameSlot::ReturnAddress,
                        ..
                    }),
                )) if *whose == instance => match self.copies[copy].ret {
                    Some(ret) => go(&mut node, Some(ret), Edge::Jump),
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
                    go(&mut node, to, Edge::Skip(w as u8));
                }
            }
            (Op::Ts, operand) => {
                // On overflow `TS` skips the next word, which must be an instruction's start. A
                // `TS` the lowering marks [`Item::Fits`] never skips: range analysis proved the
                // sum fits (its claim, which this pass doesn't repeat; `--verify-analyses` keeps
                // the guard and tests it), or the arithmetic before can't overflow.
                let to = next(self);
                go(&mut node, to, Edge::Next);
                for &w in skips(&self.lir.instances[instance].items, item) {
                    let to = self.skip(copy, item, w);
                    go(&mut node, to, Edge::Skip(w as u8));
                }
                if let Operand::ResumeWord(row) = operand {
                    node.commits = Some(self.commits(instance, item, *row));
                }
            }
            _ => {
                let to = next(self);
                go(&mut node, to, Edge::Next);
            }
        }
        node.succ.dedup();
        self.nodes[n] = node;
    }

    /// The copy node `n` is in.
    fn copy_of(&self, n: NodeId) -> usize {
        self.node_copy[n]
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
    fn job(&self, instance: InstanceId, item: usize) -> Option<&'a Job> {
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

/// The instruction just before item `item` of `items`, if nothing is between: a label is where
/// another path can come in, so what comes before one says nothing of the registers there.
#[must_use]
pub fn prev(items: &[Item], item: usize) -> Option<(Op, &Operand)> {
    match items[..item].last()? {
        Item::Insn { op, operand, .. } => Some((*op, operand)),
        _ => None,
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
#[must_use]
pub fn may_overflow(before: &[Item]) -> bool {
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

/// The instance a label is in.
#[must_use]
pub fn entry_of(label: Label) -> InstanceId {
    match label {
        Label::Entry(i) | Label::Block(i, _) | Label::Local(i, _) | Label::Save(i, _) | Label::Checkpoint(i, _) => i,
    }
}
