//! Worst-case execution time (proposal timing): in MCT, the longest path through each job
//! segment, task run and sub, and through each stretch with interrupts inhibited, on the
//! instruction graph of the LIR ([`lir::flow`]) as the build lays it out.
//!
//! An instruction costs [`Op::cost`]; a `BZF` or `BZMF` that falls through one more. A call into
//! the runtime costs what the interface declares at the program's jobs, tasks and timers, from its
//! calling `TC`, so the `TC` itself is in that cost. A job segment starts at a state's entry, or
//! where a sleeping job wakes, and ends at the next state's entry, or where the job leaves: a
//! yield costs only its way past the call; one that switches jobs is [`Timing::switch`], the
//! released job's, not the segment's (load.md 4, fix 3). A segment that
//! starts at a restart point, or after a sleep, starts in the scheduler, so the dispatch is part
//! of it.
//!
//! Every loop in compiled code has a bound from MIR, `LirBody.loops`. The back edges are found by
//! dominators in each segment, and each is checked against the code its bound was made from: the
//! counter's start, its test and its step, which every way round passes. A loop with no bound, one
//! whose code allows more back edges than its bound, or one with two ways in can't be bounded, and
//! that is a compiler bug.

use std::collections::{BTreeMap, HashMap, HashSet};

use agc::{arith::Words, isa::Op, runtime::Symbol};
use syntax::{
    define_id,
    index::{Idx, IndexVec},
};

use crate::{
    hir::OnError,
    interface::{Behaviour, Call, Cost, Interface, Interrupts, Mct, Quantity},
    layout::INTERP_SLOT_WORDS,
    lir::{
        Context, FrameSlot, InstanceId, Item, Label, Lir, LoopBound, Operand, Row, SlotRef, TaskRow,
        flow::{self, Edge, Graph, NodeId},
    },
    mir::BodyKind,
    verify::{VerifyError, Where},
};

define_id!(pub struct SegmentId, "seg");
define_id!(pub struct MarkId, "mark");

/// An instruction of the LIR: item `item` of instance `instance`.
#[derive(Debug, Clone, Copy, PartialEq, Eq, Hash, PartialOrd, Ord)]
pub struct At {
    pub instance: InstanceId,
    pub item: usize,
}

/// How a job segment starts (proposal timing, 2.5).
#[derive(Debug, Clone, Copy, PartialEq, Eq, Hash)]
pub enum Start {
    /// At a state's entry, from the state before it: the path is all of it.
    Arrived,
    /// In the scheduler, at a restart point, which every start and resume of the job goes
    /// through. The dispatch is part of it.
    Dispatched,
    /// Where a sleep wakes, after the call that slept: the dispatch is part of it.
    Woken(Symbol),
}

#[derive(Debug, Clone, Copy, PartialEq, Eq, Hash)]
pub enum SegmentKind {
    State {
        job: Row,
        how: Start,
    },
    /// A task's run, from its entry to its end.
    Task(TaskRow),
    /// A sub, from its entry to its return: part of its callers' segments, and on its own in the
    /// report only.
    Sub,
}

/// One step of a worst path.
#[derive(Debug, Clone, PartialEq, Eq)]
pub enum WorstStep {
    /// Compiled code, this many MCT of it.
    Code(Mct),
    /// A call into the runtime, as the interface declares it: `SAVE`'s and `SWRETURN`'s too.
    Call(Symbol, Mct),
    /// The scheduler's way into the job.
    Dispatch(Mct),
    /// A loop's way round, `back_edges` times, `each` MCT a time along `round`. The steps after it
    /// are the head's last run, and the way out.
    Loop {
        back_edges: u32,
        each: Mct,
        round: Vec<WorstStep>,
    },
}

/// The steps `TASKNEXT` is charged for until the load analysis works out each task's own
/// (load.md 8.4): its most, where its loop stops.
pub const STEPS: u64 = 4;

/// `CHANJOB`'s walk besides its steps (runtime/sched/sched.agc, select.agc), which
/// crates/harness/tests/costs.rs measures: a step's scan, from `CHJREL` to the row's `SELDO` at the
/// last bit of its word and from the step back round to `CHJREL`, at most [`SELSTEP_SCAN`]; and a
/// mask word at most [`SELSTEP_WORD`], the measured bound on the scan that finds no row left, which
/// tests one word with the rest of a scan.
pub const SELSTEP_SCAN: u64 = 320;
pub const SELSTEP_WORD: u64 = 50;

#[derive(Debug, Clone, PartialEq, Eq)]
pub struct Segment {
    pub kind: SegmentKind,
    pub start: At,
    /// With `TASKNEXT` taking [`STEPS`] steps.
    pub wcet: Mct,
    /// What each of those steps adds to it, 0 but in a periodic task's run, whose every way
    /// calls `TASKNEXT` once, at its entry.
    pub per_step: Mct,
    pub worst: Vec<WorstStep>,
}

impl Segment {
    /// Its WCET with `TASKNEXT` taking `steps` steps, 1 to [`STEPS`].
    #[must_use]
    pub fn wcet_at(&self, steps: u64) -> Mct {
        assert!(
            (1..=STEPS).contains(&steps),
            "`TASKNEXT` takes 1 to {STEPS} steps, not {steps}"
        );
        Mct::new(self.wcet.get() - self.per_step.get() * (STEPS - steps))
    }
}

/// From an `INHINT` in a job's code to the latest instruction after its `RELINT` where an
/// interrupt can come in: `None` when some way from it never lets one in (a restart, the exit).
#[derive(Debug, Clone, PartialEq, Eq)]
pub struct Stretch {
    pub start: At,
    pub wcet: Option<Mct>,
    pub worst: Vec<WorstStep>,
}

/// A runtime call the program's code makes, at the program's quantities.
#[derive(Debug, Clone, PartialEq, Eq)]
pub struct CallCost {
    pub symbol: Symbol,
    pub cost: Cost,
    /// At this program's jobs, tasks and timers.
    pub at: Mct,
    /// `OWNWORD`'s way out of the job.
    pub leave: Option<(Cost, Mct)>,
}

/// A place the harness times the code at (proposal timing, 5.1): yaAGC logs each arrival at one.
/// Between two marks, no other, is a piece of code with a bound of its own; every loop's head,
/// segment's start and runtime call is a mark, so every way between two is bounded.
#[derive(Debug, Clone, PartialEq, Eq)]
pub struct Mark {
    pub at: At,
    /// Why it's here: one or more.
    pub kinds: Vec<MarkKind>,
}

#[derive(Debug, Clone, Copy, PartialEq, Eq, Hash)]
pub enum MarkKind {
    /// A job segment's or task run's start.
    Start,
    /// A loop's head.
    Head,
    /// A call into the runtime: its `TC` or `TCF`.
    Call(Symbol),
    /// Where a call into the runtime comes back.
    Return(Symbol),
    /// An `INHINT` in a job's code: an inhibited stretch's start.
    Inhibit,
    /// A `RELINT` in a job's code.
    Relint,
}

impl std::fmt::Display for MarkKind {
    fn fmt(&self, f: &mut std::fmt::Formatter<'_>) -> std::fmt::Result {
        match self {
            MarkKind::Start => f.write_str("start"),
            MarkKind::Head => f.write_str("loop head"),
            MarkKind::Call(s) => write!(f, "{s} call"),
            MarkKind::Return(s) => write!(f, "{s} return"),
            MarkKind::Inhibit => f.write_str("INHINT"),
            MarkKind::Relint => f.write_str("RELINT"),
        }
    }
}

impl Mark {
    /// Where it is as `--dump=lir` shows it: the label before it, and how many instructions on.
    #[must_use]
    pub fn place(&self, lir: &Lir) -> String {
        let items = &lir.instances[self.at.instance].items[..=self.at.item];
        let label = items.iter().rposition(|i| matches!(i, Item::Label(_)));
        let after = |from: usize| items[from..].iter().filter(|i| matches!(i, Item::Insn { .. })).count() - 1;
        match label.map(|l| (&items[l], l)) {
            Some((Item::Label(label), l)) => match after(l) {
                0 => label.to_string(),
                n => format!("{label}+{n}"),
            },
            _ => format!("{}+{}", self.at.instance, after(0)),
        }
    }
}

impl MarkId {
    /// The mark's name in the assembly, an `EQUALS` of the instruction's place, and in yaAGC's
    /// mark file: `M` and seven hex digits.
    #[must_use]
    pub fn label(self) -> String {
        format!("M{:07X}", self.index())
    }
}

/// What WCET found for one build.
#[derive(Debug, Clone, PartialEq, Eq)]
pub struct Timing {
    /// Each state's segments, in instance order, each where it can start; then each task's run,
    /// then each sub.
    pub segments: IndexVec<SegmentId, Segment>,
    /// Each `INHINT` in a job's code, in instance order.
    pub stretches: Vec<Stretch>,
    /// The runtime's calls the code makes, in the order of `Symbol::ALL`.
    pub calls: Vec<CallCost>,
    /// Every mark, in the order of the places they mark.
    pub marks: IndexVec<MarkId, Mark>,
    /// The longest way from each mark to each next one it reaches before any other: from its
    /// instruction, which it counts, to the next one's, which it doesn't. A runtime call that
    /// returns is the piece from its mark to the one it returns to, its declared cost; one that
    /// sleeps has none.
    pub pieces: BTreeMap<(MarkId, MarkId), Mct>,
    /// The dispatch, at this program's jobs.
    pub dispatch: (Cost, Mct),
    /// A yield that switches jobs: from its call to the next job's first instruction, the dispatch
    /// included (load.md 4, fix 3). A segment charges a yield only its way past the call, when
    /// `NEWJOB` is +0; the switch is the released job's.
    pub switch: Mct,
    /// A select's walk, which [`Timing::switch`] includes: a switch carries it only once a select.
    pub walk: Mct,
    /// The part of [`Timing::walk`] that T5RUPT runs: the T5 task's row left to step by the
    /// select, which T5RUPT steps if it comes before `CHANJOB` does (the interface's `step`).
    pub t5_step: Mct,
    /// Each job's longest run, in `Lir::jobs` order: the longest way from a switch point (where a
    /// segment starts, or past a yield) to the next (a yield's call, a sleep, a leave), crossing
    /// state entries, its dispatch before it included (load.md 8.3). `None` if a run can't be
    /// bounded.
    pub runs: Vec<Option<Mct>>,
    /// Each job's longest activations, in `Lir::jobs` order.
    pub activations: Vec<Activation>,
    pub jobs: usize,
    pub tasks: usize,
    /// Whether a job interprets (`Quantity::Interpreting`).
    pub interpreting: bool,
}

/// A job's longest activations (load.md 6): each from a release, its start or a wake, to its next
/// sleep or end, the dispatch included. `None` where one can't be bounded: a way round with no
/// sleep in it.
#[derive(Debug, Clone, Copy, PartialEq, Eq)]
pub struct Activation {
    pub start: Option<Mct>,
    /// `0` if it never sleeps.
    pub wake: Option<Mct>,
}

impl Default for Activation {
    fn default() -> Self {
        Activation {
            start: Some(Mct::new(0)),
            wake: Some(Mct::new(0)),
        }
    }
}

/// What a region of the graph is (`Analysis::bound_from`).
#[derive(Debug, Clone, Copy, PartialEq, Eq)]
enum Mode {
    /// A state's segment or a task's run: to the next state's entry, a sleep or an end.
    Segment,
    /// A job's run (load.md 8.3): to a yield's call, a sleep or an end, into the next state.
    Run,
    /// A job's activation (load.md 6): to a sleep or an end, into the next state and on through
    /// yields.
    Activation,
}

impl Timing {
    /// A cost at this program's jobs, tasks and timers, and whether a job interprets, as each
    /// segment's calls are counted.
    #[must_use]
    pub fn at(&self, cost: &Cost) -> Mct {
        let (jobs, tasks) = (self.jobs as u64, self.tasks as u64);
        cost.at(|q| match q {
            Quantity::Jobs => jobs,
            Quantity::Tasks => tasks,
            Quantity::Timers => jobs - 1 + tasks,
            Quantity::Steps => STEPS,
            Quantity::Interpreting => u64::from(self.interpreting),
        })
    }

    /// The segment that starts at `start`, of a state or a task's run.
    #[must_use]
    pub fn segment(&self, start: At) -> Option<&Segment> {
        self.segments.iter().find(|s| s.start == start && s.kind != SegmentKind::Sub)
    }
}

/// An undercount made on purpose, for tests (proposal timing, 8): the bounds are wrong in that
/// one way, so a run that takes the way must measure more than its bound.
#[derive(Debug, Clone, Copy, PartialEq, Eq)]
pub enum Mutation {
    /// `CAE` costs 1, not 2.
    CaeCostsOne,
    /// A loop's round counts once, however many times it goes round.
    NoLoopMultiplier,
    /// A sub's code costs nothing.
    NoSubCode,
    /// A `BZF` or `BZMF` that falls through costs no more than one that jumps.
    NoFallThrough,
    /// A `TS` never skips.
    NoTsSkip,
    /// A yield that switches costs nothing: neither `CHANG1` nor the dispatch into the next job.
    FreeSwitch,
    /// A runtime call costs an MCT less than the interface declares.
    Cheaper(Symbol),
    /// A runtime call costs nothing in an inhibited stretch: its pieces still count them.
    FreeInhibitedCalls,
    /// The mark where call `s` comes back is a word early, on its inline data, as when the
    /// interface sizes the data wrong: the runtime comes back past it, so it never logs.
    EarlyReturnMark(Symbol),
}

/// The time of each job segment, task run, sub and inhibited stretch of `lir`, with the runtime's
/// costs `interface` declares, or why some loop can't be bounded.
/// `mutation` makes the bounds wrong on purpose, for tests.
pub fn analyse(lir: &Lir, interface: &Interface, mutation: Option<Mutation>) -> Result<Timing, Vec<VerifyError>> {
    let graph = Graph::build(lir, interface)?;
    let mut a = Analysis::new(lir, interface, &graph);
    a.mutation = mutation;
    let timing = a.run();
    if a.errors.is_empty() { Ok(timing) } else { Err(a.errors) }
}

/// A path's cost, and its steps.
#[derive(Debug, Clone, Default, PartialEq, Eq)]
struct Path {
    mct: Mct,
    steps: Vec<WorstStep>,
}

impl Path {
    fn code(mct: u32) -> Path {
        Path::default().with(WorstStep::Code(Mct::new(u64::from(mct))))
    }

    fn with(mut self, step: WorstStep) -> Path {
        let mct = match &step {
            WorstStep::Code(m) | WorstStep::Call(_, m) | WorstStep::Dispatch(m) => *m,
            WorstStep::Loop { back_edges, each, .. } => *each * u64::from(*back_edges),
        };
        if mct == Mct::new(0) && matches!(step, WorstStep::Code(_)) {
            return self;
        }
        self.mct = self.mct + mct;
        match (self.steps.last_mut(), step) {
            (Some(WorstStep::Code(m)), WorstStep::Code(more)) => *m = *m + more,
            (_, step) => self.steps.push(step),
        }
        self
    }

    fn then(self, other: &Path) -> Path {
        other.steps.iter().cloned().fold(self, Path::with)
    }
}

/// Whose segment a region is: what decides whether `CHKFAIL` comes back, and where a sub ends.
#[derive(Debug, Clone, Copy, PartialEq, Eq)]
enum Root {
    Job(Row),
    Task(TaskRow),
    Sub(InstanceId),
}

#[derive(Debug, Clone, Copy, PartialEq, Eq, Hash)]
enum To {
    Node(usize),
    End,
}

#[derive(Debug, Clone)]
struct Arc {
    to: To,
    path: Path,
}

/// The code of one segment: every node from its start up to its ends, numbered from 0, the start.
struct Region {
    nodes: Vec<NodeId>,
    arcs: Vec<Vec<Arc>>,
    /// Where a sleep in it wakes: each starts a segment of its own.
    woken: Vec<(NodeId, Symbol)>,
}

/// A loop of a region: its head, the nodes it goes round, its bound.
struct Loop {
    head: usize,
    sources: Vec<usize>,
    body: Vec<bool>,
    size: usize,
    bound: LoopBound,
}

/// Before or after the `RELINT` of a stretch.
#[derive(Debug, Clone, Copy, PartialEq, Eq, Hash)]
enum Phase {
    Inhibited,
    Released,
}

#[derive(Debug, Clone, PartialEq, Eq)]
enum Release {
    At(Path),
    Never,
}

impl Release {
    fn max(self, other: Release) -> Release {
        match (self, other) {
            (Release::Never, _) | (_, Release::Never) => Release::Never,
            (Release::At(a), Release::At(b)) => Release::At(if b.mct > a.mct { b } else { a }),
        }
    }
}

struct Analysis<'a> {
    lir: &'a Lir,
    interface: &'a Interface,
    graph: &'a Graph,
    /// Every state's and `run`'s entry: a segment ends on arriving at one.
    sinks: HashSet<NodeId>,
    /// Each loop's head, by where it is.
    heads: HashMap<At, LoopBound>,
    /// The loops whose shape has been checked.
    checked: HashSet<At>,
    dispatch: (Cost, Mct),
    /// Whether a job interprets, which makes every switch dearer (`Quantity::Interpreting`).
    interpreting: bool,
    errors: Vec<VerifyError>,
    mutation: Option<Mutation>,
    /// What a region is: a segment, a run or an activation.
    mode: Mode,
}

impl<'a> Analysis<'a> {
    fn new(lir: &'a Lir, interface: &'a Interface, graph: &'a Graph) -> Self {
        let mut heads = HashMap::new();
        let mut errors = Vec::new();
        for (instance, body) in lir.instances.iter_enumerated() {
            for bound in &body.loops {
                if let Some(item) = item_of(&body.items, bound.head)
                    && heads.insert(At { instance, item }, *bound).is_some()
                {
                    let what = format!("two loops have their head at {}", bound.head);
                    errors.push(VerifyError::new(Where::Lir(Some(instance)), what));
                }
            }
        }
        let mut a = Analysis {
            lir,
            interface,
            graph,
            sinks: graph.roots.values().copied().collect(),
            heads,
            checked: HashSet::new(),
            dispatch: (Cost::fixed(Mct::new(0)), Mct::new(0)),
            interpreting: lir.jobs.iter().any(|j| lir.slot_words(j.row) == INTERP_SLOT_WORDS),
            errors,
            mutation: None,
            mode: Mode::Segment,
        };
        let cost = interface.dispatch().clone();
        let at = a.at(&cost);
        a.dispatch = (cost, at);
        a
    }

    fn fail(&mut self, instance: InstanceId, what: String) {
        self.errors.push(VerifyError::new(Where::Lir(Some(instance)), what));
    }

    /// A cost at the program's jobs, tasks and timers (each job's wake and each task on the
    /// timer list), and whether a job interprets. DSKY's wake is never on the list: its code,
    /// `<stdlib>/job.moon`'s, never sleeps.
    fn at(&self, cost: &Cost) -> Mct {
        let (jobs, tasks) = (self.lir.jobs.len() as u64, self.lir.tasks.len() as u64);
        cost.at(|q| match q {
            Quantity::Jobs => jobs,
            Quantity::Tasks => tasks,
            Quantity::Timers => jobs - 1 + tasks,
            Quantity::Steps => STEPS,
            Quantity::Interpreting => u64::from(self.interpreting),
        })
    }

    fn run(&mut self) -> Timing {
        let mut segments: Vec<Segment> = Vec::new();
        let mut woken: Vec<(NodeId, Symbol, Row)> = Vec::new();
        // Where each job's segments start, by row: where its runs start too.
        let mut starts: Vec<(NodeId, Row)> = Vec::new();
        for (instance, body) in self.lir.instances.iter_enumerated() {
            let (BodyKind::State, Context::Job(row)) = (body.kind, body.context) else {
                continue;
            };
            let Some(&start) = self.graph.roots.get(&instance) else {
                continue;
            };
            let job = self.lir.jobs.iter().find(|j| j.row == row);
            let point = job.is_some_and(|j| j.resume.iter().any(|(_, label)| flow::entry_of(label) == instance));
            let how = if point { Start::Dispatched } else { Start::Arrived };
            starts.push((start, row));
            let (segment, sleeps) = self.segment(start, Root::Job(row), SegmentKind::State { job: row, how });
            woken.extend(sleeps.into_iter().map(|(n, s)| (n, s, row)));
            segments.extend(segment);
        }
        // Where each sleep wakes, by row: where an activation starts, as a job's start does.
        let mut wakes: Vec<(NodeId, Row)> = Vec::new();
        let mut seen = HashSet::new();
        while let Some((n, sleep, row)) = woken.pop() {
            if !seen.insert(n) {
                continue;
            }
            starts.push((n, row));
            wakes.push((n, row));
            let kind = SegmentKind::State {
                job: row,
                how: Start::Woken(sleep),
            };
            let (segment, sleeps) = self.segment(n, Root::Job(row), kind);
            woken.extend(sleeps.into_iter().map(|(n, s)| (n, s, row)));
            if let Some(segment) = segment {
                // Each copy of the code a sleep wakes in is one place: the worst of them.
                match segments
                    .iter_mut()
                    .find(|s| s.start == segment.start && s.kind == segment.kind)
                {
                    Some(s) if s.wcet >= segment.wcet => {}
                    Some(s) => *s = segment,
                    None => segments.push(segment),
                }
            }
        }
        for task in &self.lir.tasks {
            let Some(&start) = self.graph.roots.get(&task.run) else {
                continue;
            };
            let (segment, _) = self.segment(start, Root::Task(task.row), SegmentKind::Task(task.row));
            segments.extend(segment);
        }
        for (instance, body) in self.lir.instances.iter_enumerated() {
            if body.kind != BodyKind::Sub {
                continue;
            }
            let Some(item) = item_of(&body.items, Label::Entry(instance)) else {
                continue;
            };
            // Every copy of a sub is the same code: the first is as long as any.
            let Some(start) = self.graph.nodes.iter().position(|n| n.instance == instance && n.item == item) else {
                continue;
            };
            let (segment, _) = self.segment(start, Root::Sub(instance), SegmentKind::Sub);
            segments.extend(segment);
        }
        let runs = self.runs(&starts);
        let activations = self.activations(&wakes);
        let stretches = self.stretches();
        let calls = self.calls();
        let mut marks = self.marks(&segments, &stretches);
        let pieces = self.pieces(&marks);
        if let Some(Mutation::EarlyReturnMark(s)) = self.mutation {
            self.move_return_marks(&mut marks, s);
        }
        Timing {
            segments: segments.into_iter().collect(),
            stretches,
            calls,
            marks,
            pieces,
            switch: self.switch(),
            walk: if self.mutation == Some(Mutation::FreeSwitch) {
                Mct::new(0)
            } else {
                self.select_walk()
            },
            t5_step: if self.mutation == Some(Mutation::FreeSwitch) {
                Mct::new(0)
            } else {
                self.t5_step()
            },
            dispatch: self.dispatch.clone(),
            runs,
            activations,
            jobs: self.lir.jobs.len(),
            tasks: self.lir.tasks.len(),
            interpreting: self.interpreting,
        }
    }

    /// The marks: each segment's start but a sub's, each loop's head, each runtime call and
    /// where it comes back, and each stretch's `INHINT` and each `RELINT` in a job's code.
    fn marks(&self, segments: &[Segment], stretches: &[Stretch]) -> IndexVec<MarkId, Mark> {
        let mut kinds: BTreeMap<At, Vec<MarkKind>> = BTreeMap::new();
        let mut add = |at: At, kind: MarkKind| {
            let kinds = kinds.entry(at).or_default();
            if !kinds.contains(&kind) {
                kinds.push(kind);
            }
        };
        for s in segments.iter().filter(|s| s.kind != SegmentKind::Sub) {
            add(s.start, MarkKind::Start);
        }
        for &at in self.heads.keys() {
            add(at, MarkKind::Head);
        }
        for s in stretches {
            add(s.start, MarkKind::Inhibit);
        }
        for (n, node) in self.graph.nodes.iter().enumerate() {
            if let Some((s, _)) = self.call(n) {
                add(self.place(n), MarkKind::Call(s));
            }
            if self.insn(n).0 == Op::Relint
                && matches!(self.lir.instances[node.instance].context, Context::Job(_) | Context::Shared)
            {
                add(self.place(n), MarkKind::Relint);
            }
            for &(v, e) in &node.succ {
                if let Edge::Call(s) = e {
                    add(self.place(v), MarkKind::Return(s));
                }
            }
        }
        kinds.into_iter().map(|(at, kinds)| Mark { at, kinds }).collect()
    }

    /// [`Mutation::EarlyReturnMark`]: each mark where `s` comes back moves to the word before.
    fn move_return_marks(&self, marks: &mut IndexVec<MarkId, Mark>, s: Symbol) {
        for mark in marks.iter_mut().filter(|m| m.kinds.contains(&MarkKind::Return(s))) {
            let items = &self.lir.instances[mark.at.instance].items;
            if let Some(item) = (0..mark.at.item)
                .rev()
                .find(|&i| !matches!(items[i], Item::Label(_) | Item::Fits))
            {
                mark.at.item = item;
            }
        }
    }

    fn place(&self, n: NodeId) -> At {
        let node = &self.graph.nodes[n];
        At {
            instance: node.instance,
            item: node.item,
        }
    }

    /// The longest way from each mark to each next one, over every copy of its code. A sleep
    /// ends the way: the time asleep isn't the code's.
    fn pieces(&mut self, marks: &IndexVec<MarkId, Mark>) -> BTreeMap<(MarkId, MarkId), Mct> {
        let index: HashMap<At, MarkId> = marks.iter_enumerated().map(|(id, m)| (m.at, id)).collect();
        let nodes = self.graph.nodes.len();
        let mark_of: Vec<Option<MarkId>> = (0..nodes).map(|n| index.get(&self.place(n)).copied()).collect();
        // From arriving at each node, its code counted, the longest way to each next mark.
        let mut ahead: Vec<Option<BTreeMap<MarkId, Mct>>> = vec![None; nodes];
        let mut on_stack = vec![false; nodes];
        let mut unmarked = HashSet::new();
        for root in (0..nodes).filter(|&n| mark_of[n].is_some()) {
            if ahead[root].is_some() {
                continue;
            }
            // Depth first, without recursion: a node is done once every node after it is.
            let mut stack = vec![(root, false)];
            while let Some((n, after)) = stack.pop() {
                if after {
                    on_stack[n] = false;
                    let mut best: BTreeMap<MarkId, Mct> = BTreeMap::new();
                    let mut reach = |m: MarkId, mct: Mct| {
                        let b = best.entry(m).or_insert(mct);
                        *b = (*b).max(mct);
                    };
                    for (v, cost) in self.ways(n) {
                        match mark_of[v] {
                            Some(m) => reach(m, cost),
                            None => {
                                for (&m, &rest) in ahead[v].as_ref().into_iter().flatten() {
                                    reach(m, cost + rest);
                                }
                            }
                        }
                    }
                    ahead[n] = Some(best);
                    continue;
                }
                if ahead[n].is_some() {
                    continue;
                }
                on_stack[n] = true;
                stack.push((n, true));
                for (v, _) in self.ways(n) {
                    if mark_of[v].is_some() || ahead[v].is_some() {
                        continue;
                    }
                    if on_stack[v] {
                        unmarked.insert(self.graph.nodes[v].instance);
                        continue;
                    }
                    stack.push((v, false));
                }
            }
        }
        for instance in unmarked {
            self.fail(instance, "has a loop with no mark: its pieces can't be bounded".to_string());
        }
        let mut pieces = BTreeMap::new();
        for (n, from) in mark_of.iter().enumerate() {
            let Some(from) = *from else { continue };
            for (&to, &mct) in ahead[n].iter().flatten() {
                let p = pieces.entry((from, to)).or_insert(mct);
                *p = (*p).max(mct);
            }
        }
        pieces
    }

    /// The ways on from node `n`, each with what taking it costs from `n`'s start, but a call's
    /// that sleeps.
    fn ways(&self, n: NodeId) -> Vec<(NodeId, Mct)> {
        let base = self.code(n);
        self.graph.nodes[n]
            .succ
            .iter()
            .filter(|&&(_, e)| {
                !matches!(e, Edge::Call(s) if self.interface.call(s).is_some_and(|c| matches!(c.behaviour, Behaviour::Sleeps(_))))
            })
            .filter(|&&(_, e)| {
                !(matches!(e, Edge::Skip(_)) && self.mutation == Some(Mutation::NoTsSkip) && self.insn(n).0 == Op::Ts)
            })
            .map(|&(v, e)| (v, base.clone().then(&self.edge(e)).mct))
            .collect()
    }

    /// What each `TASKNEXT` step adds along `steps`: its per-step cost, once a call.
    fn per_step(&self, steps: &[WorstStep]) -> Mct {
        fn calls(steps: &[WorstStep]) -> u64 {
            steps
                .iter()
                .map(|step| match step {
                    WorstStep::Call(Symbol::Tasknext, _) => 1,
                    WorstStep::Loop { back_edges, round, .. } => u64::from(*back_edges) * calls(round),
                    _ => 0,
                })
                .sum()
        }
        let cost = self.interface.call(Symbol::Tasknext).and_then(|c| c.behaviour.cost());
        let per = cost.iter().flat_map(|c| &c.terms).filter(|(q, _)| *q == Quantity::Steps);
        per.fold(Mct::new(0), |sum, &(_, m)| sum + m) * calls(steps)
    }

    /// Each job's longest run ([`Timing::runs`]), from `starts`, where its segments start. A run
    /// ends at a yield's call, and the next starts past it, whether the yield switched or not: a
    /// higher job released anywhere in a run waits at most until that run's end.
    fn runs(&mut self, starts: &[(NodeId, Row)]) -> Vec<Option<Mct>> {
        // A run that can't be bounded is `None`, not an error: segments are what must be. Each
        // run starts with the errors as they were, as `solve` gives up on any.
        let errors = self.errors.len();
        self.mode = Mode::Run;
        let mut longest: BTreeMap<Row, Option<Mct>> = BTreeMap::new();
        let mut work: Vec<(NodeId, Row)> = starts.to_vec();
        let mut seen = HashSet::new();
        while let Some((n, row)) = work.pop() {
            if !seen.insert(n) {
                continue;
            }
            let mut next = Vec::new();
            let run = self.bound_from(n, Root::Job(row), &mut next).map(|p| p.mct + self.dispatch.1);
            self.errors.truncate(errors);
            work.extend(next.into_iter().map(|(v, _)| (v, row)));
            let worst = longest.entry(row).or_insert(Some(Mct::new(0)));
            *worst = worst.zip(run).map(|(a, b)| a.max(b));
        }
        self.mode = Mode::Segment;
        self.lir
            .jobs
            .iter()
            .map(|j| longest.get(&j.row).copied().unwrap_or(Some(Mct::new(0))))
            .collect()
    }

    /// Each job's longest activations ([`Timing::activations`]): from the start of its first
    /// state, and from each place a sleep in its code wakes, to the next sleep or end. Like a run,
    /// an activation goes on into the next state; unlike one, it goes on through a yield too.
    fn activations(&mut self, wakes: &[(NodeId, Row)]) -> Vec<Activation> {
        let errors = self.errors.len();
        self.mode = Mode::Activation;
        let mut longest: BTreeMap<Row, Activation> = BTreeMap::new();
        let from = |a: &mut Self, n: NodeId, row: Row| {
            let path = a.bound_from(n, Root::Job(row), &mut Vec::new()).map(|p| p.mct + a.dispatch.1);
            a.errors.truncate(errors);
            path
        };
        let starts: Vec<(NodeId, Row)> = self
            .lir
            .jobs
            .iter()
            .filter_map(|j| {
                let (_, label) = j.resume.iter().next()?;
                Some((*self.graph.roots.get(&flow::entry_of(label))?, j.row))
            })
            .collect();
        for (n, row) in starts {
            let start = from(self, n, row);
            longest.entry(row).or_default().start = start;
        }
        for &(n, row) in wakes {
            let wake = from(self, n, row);
            let worst = &mut longest.entry(row).or_default().wake;
            *worst = worst.zip(wake).map(|(a, b)| a.max(b));
        }
        self.mode = Mode::Segment;
        self.lir
            .jobs
            .iter()
            .map(|j| longest.get(&j.row).copied().unwrap_or_default())
            .collect()
    }

    /// The segment that starts at `start`, and where the sleeps in it wake.
    fn segment(&mut self, start: NodeId, root: Root, kind: SegmentKind) -> (Option<Segment>, Vec<(NodeId, Symbol)>) {
        let mut woken = Vec::new();
        let Some(mut path) = self.bound_from(start, root, &mut woken) else {
            return (None, woken);
        };
        if self.mutation == Some(Mutation::NoLoopMultiplier) {
            let once = path.steps.iter().map(|step| match step {
                WorstStep::Loop { each, round, .. } => WorstStep::Loop {
                    back_edges: 1,
                    each: *each,
                    round: round.clone(),
                },
                step => step.clone(),
            });
            path = once.fold(Path::default(), Path::with);
        }
        if let SegmentKind::State {
            how: Start::Dispatched | Start::Woken(_),
            ..
        } = kind
        {
            path = Path::default().with(WorstStep::Dispatch(self.dispatch.1)).then(&path);
        }
        let node = &self.graph.nodes[start];
        let segment = Segment {
            kind,
            start: At {
                instance: node.instance,
                item: node.item,
            },
            wcet: path.mct,
            per_step: self.per_step(&path.steps),
            worst: path.steps,
        };
        (Some(segment), woken)
    }

    /// The longest way from `start` to its segment's end. A segment can start inside loops, where
    /// a sleep in one wakes: its way is then the rest of the round to the innermost head, then
    /// the loop from its head with its whole bound, which is more than the rounds left.
    fn bound_from(&mut self, start: NodeId, root: Root, woken: &mut Vec<(NodeId, Symbol)>) -> Option<Path> {
        self.bound_inside(start, root, woken, &mut Vec::new())
    }

    /// [`Analysis::bound_from`], for a start inside the loops whose heads are `outer`.
    fn bound_inside(
        &mut self,
        start: NodeId,
        root: Root,
        woken: &mut Vec<(NodeId, Symbol)>,
        outer: &mut Vec<NodeId>,
    ) -> Option<Path> {
        let region = self.region(start, root, &HashMap::new());
        woken.extend(region.woken.iter().copied());
        let around = self.loops_around(&region);
        if around.is_empty() {
            return self.solve(&region);
        }
        let mut heads = HashMap::new();
        for h in around {
            if outer.contains(&h) {
                let node = &self.graph.nodes[h];
                self.fail(
                    node.instance,
                    format!("has two loops each inside the other, at item {}", node.item),
                );
                return None;
            }
            outer.push(h);
            let from_head = self.bound_inside(h, root, woken, outer);
            outer.pop();
            heads.insert(h, from_head?);
        }
        let region = self.region(start, root, &heads);
        self.solve(&region)
    }

    /// The heads of the loops `region`'s start is inside: those it can go round to by the loop's
    /// `TCF` to its head, without passing the head. The `TCF` that goes round is laid out after
    /// the head, which [`Analysis::check_shape`] checks; one before it is the way in.
    fn loops_around(&self, r: &Region) -> Vec<NodeId> {
        let mut around = Vec::new();
        for (h, &node) in r.nodes.iter().enumerate().skip(1) {
            let Some(bound) = self.heads.get(&self.place(node)) else {
                continue;
            };
            let mut seen = vec![false; r.nodes.len()];
            seen[h] = true;
            let mut stack = vec![0];
            let mut round = false;
            while let Some(u) = stack.pop() {
                if std::mem::replace(&mut seen[u], true) {
                    continue;
                }
                let back = |a: &Arc| a.to == To::Node(h);
                let (from, to) = (self.place(r.nodes[u]), self.place(node));
                let later = from.instance == to.instance && from.item > to.item;
                if later && r.arcs[u].iter().any(back) && self.insn(r.nodes[u]) == (Op::Tcf, &Operand::Label(bound.head)) {
                    round = true;
                    break;
                }
                stack.extend(r.arcs[u].iter().filter_map(|a| match a.to {
                    To::Node(v) => Some(v),
                    To::End => None,
                }));
            }
            if round {
                around.push(node);
            }
        }
        around
    }

    fn insn(&self, n: NodeId) -> (Op, &'a Operand) {
        let node = &self.graph.nodes[n];
        match &self.lir.instances[node.instance].items[node.item] {
            Item::Insn { op, operand, .. } => (*op, operand),
            _ => unreachable!("only instructions are nodes"),
        }
    }

    /// The runtime call node `n` makes, if it's a `TC` or `TCF` of one.
    fn call(&self, n: NodeId) -> Option<(Symbol, &'a Call)> {
        match self.insn(n) {
            (Op::Tc | Op::Tcf, Operand::Runtime(s)) => self.interface.call(*s).map(|c| (*s, c)),
            _ => None,
        }
    }

    /// What node `n` costs itself: nothing for a call with a cost, which counts its `TC`.
    fn code(&self, n: NodeId) -> Path {
        let (op, _) = self.insn(n);
        match (self.call(n), self.mutation) {
            // The interpreter's entry is an empty region's; the ops after the call add theirs.
            (Some((Symbol::Intpret, _)), _) => {
                let node = &self.graph.nodes[n];
                match self.lir.instances[node.instance].items.get(node.item + 1) {
                    Some(Item::Interp(region)) => Path::default().with(WorstStep::Code(Mct::new(region.cost()))),
                    _ => unreachable!("the LIR verifier checked `TC INTPRET` has its region"),
                }
            }
            (Some((_, c)), _) if c.behaviour.cost().is_some() => Path::default(),
            (_, Some(Mutation::CaeCostsOne)) if op == Op::Cae => Path::code(1),
            (_, Some(Mutation::NoSubCode)) if self.lir.instances[self.graph.nodes[n].instance].kind == BodyKind::Sub => {
                Path::default()
            }
            _ => Path::code(op.cost()),
        }
    }

    /// The interface's entry for runtime routine `s`: every one has one.
    fn entry(&self, s: Symbol) -> &'a Call {
        self.interface
            .call(s)
            .unwrap_or_else(|| panic!("compiler bug: {s:?} has no entry in the interface"))
    }

    /// What call `s` costs when it comes back, or for one that leaves, to the scheduler. One that
    /// leaves with no cost costs nothing past its `TC`, which `code` charges.
    fn cost(&self, s: Symbol) -> Mct {
        let cost = self.entry(s).behaviour.cost().map_or(Mct::new(0), |c| self.at(c));
        self.cheapened(s, cost)
    }

    /// What call `s` costs to the scheduler when it leaves: for one that returns or leaves, its
    /// leave; for any other, its cost.
    fn leave_cost(&self, s: Symbol) -> Mct {
        match &self.entry(s).behaviour {
            Behaviour::ReturnsOrLeaves { leave, .. } => self.cheapened(s, self.at(leave)),
            _ => self.cost(s),
        }
    }

    fn cheapened(&self, s: Symbol, cost: Mct) -> Mct {
        match self.mutation {
            Some(Mutation::Cheaper(cheaper)) if cheaper == s => Mct::new(cost.get().saturating_sub(1)),
            _ => cost,
        }
    }

    fn switch(&self) -> Mct {
        if self.mutation == Some(Mutation::FreeSwitch) {
            return Mct::new(0);
        }
        let yields = self.interface.calls().filter(|c| matches!(c.behaviour, Behaviour::Yields(_)));
        yields.map(|c| self.cost(c.symbol)).max().unwrap_or_default() + self.select_walk() + self.dispatch()
    }

    /// A select's walk, which `CHANJOB` steps before it dispatches the next job, so a yield's switch
    /// may carry all of it (load.md 5.5): every row some program lists, each a step (a row in no
    /// program has no bits, so no walk steps it). A step is at most `TASKARM`'s bound, which holds
    /// a task row's stop and arm at now (a job row's stop and start cost less), plus its scan,
    /// `SELSTEP_SCAN` and `SELSTEP_WORD` for each mask word; then the scan that finds none left,
    /// `SELSTEP_WORD` a word. Nothing in a program that never selects. With a T5 task some program
    /// lists, T5RUPT's `step` too ([`Self::t5_step`]).
    fn select_walk(&self) -> Mct {
        let selects = (0..self.graph.nodes.len()).any(|n| matches!(self.call(n), Some((Symbol::Selectp | Symbol::Selectt, _))));
        if !selects {
            return Mct::new(0);
        }
        let rows = self.lir.listed_rows() as u64;
        let words = SELSTEP_WORD * self.lir.select_words() as u64;
        let step = self
            .at(self.entry(Symbol::Taskarm).behaviour.cost().expect("TASKARM has a cost"))
            .get()
            + SELSTEP_SCAN
            + words;
        Mct::new(rows * step + words) + self.t5_step()
    }

    /// What a select adds to T5RUPT's next run, once: T5RUPT steps the T5 task's row if the select
    /// left it to step (`STCATCH`, runtime/adapted/t5disp.agc), the interface's `step` over its
    /// `task`. Nothing in a program that never selects, or whose T5 task no program lists: a row
    /// in no program has no bits, so no select leaves it to step.
    fn t5_step(&self) -> Mct {
        let selects = (0..self.graph.nodes.len()).any(|n| matches!(self.call(n), Some((Symbol::Selectp | Symbol::Selectt, _))));
        let listed = self
            .lir
            .tasks
            .iter()
            .filter(|t| t.timer == crate::hir::Timer::T5)
            .any(|t| self.lir.programs.iter().any(|p| p.tasks.contains(&t.row)));
        if selects && listed {
            self.interface.t5_step()
        } else {
            Mct::new(0)
        }
    }

    fn dispatch(&self) -> Mct {
        self.dispatch.1
    }

    /// What taking edge `e` costs beyond its instruction.
    fn edge(&self, e: Edge) -> Path {
        let call = |s| Path::default().with(WorstStep::Call(s, self.cost(s)));
        match e {
            Edge::Next | Edge::Jump | Edge::Skip(_) => Path::default(),
            Edge::NotTaken if self.mutation == Some(Mutation::NoFallThrough) => Path::default(),
            Edge::NotTaken => Path::code(1),
            Edge::Save => call(Symbol::Save),
            Edge::Saved => call(Symbol::Swreturn),
            Edge::Call(s) => match self.interface.call(s).map(|c| &c.behaviour) {
                // Its way through the call is the switch, charged apart ([`Timing::switch`]).
                Some(Behaviour::Yields(_)) => Path::default(),
                _ => call(s),
            },
        }
    }

    /// Whether `CHKFAIL` comes back for `root`: only when it continues on error.
    fn continues(&self, root: Root) -> bool {
        let on_error = match root {
            Root::Job(row) => self.lir.jobs.iter().find(|j| j.row == row).map(|j| j.on_error),
            Root::Task(row) => self.lir.tasks.iter().find(|t| t.row == row).map(|t| t.on_error),
            Root::Sub(_) => return true,
        };
        on_error == Some(OnError::Continue)
    }

    /// Whether node `n` is `root`'s return, when it's a sub.
    fn returns_from(&self, root: Root, n: NodeId) -> bool {
        let Root::Sub(sub) = root else { return false };
        let node = &self.graph.nodes[n];
        if node.instance != sub {
            return false;
        }
        match self.insn(n) {
            (Op::Return, _) => true,
            (Op::Dxch, Operand::Runtime(Symbol::Fbank)) => matches!(
                flow::prev(&self.lir.instances[sub].items, node.item),
                Some((
                    Op::Dca,
                    Operand::Slot(SlotRef {
                        slot: FrameSlot::ReturnAddress,
                        ..
                    })
                ))
            ),
            _ => false,
        }
    }

    /// The code from `start` up to the ends of its segment, or up to one of `heads`, which then
    /// costs its way on.
    fn region(&self, start: NodeId, root: Root, heads: &HashMap<NodeId, Path>) -> Region {
        let mut nodes = vec![start];
        let mut local = HashMap::from([(start, 0)]);
        let mut arcs = Vec::new();
        let mut woken = Vec::new();
        let mut i = 0;
        while i < nodes.len() {
            let n = nodes[i];
            let mut out = Vec::new();
            for (to, path) in self.arcs(n, root, &mut woken) {
                let (to, path) = match to {
                    None => (To::End, path),
                    Some(v) if heads.contains_key(&v) => (To::End, path.then(&heads[&v])),
                    Some(v) => (
                        To::Node(*local.entry(v).or_insert_with(|| {
                            nodes.push(v);
                            nodes.len() - 1
                        })),
                        path,
                    ),
                };
                out.push(Arc { to, path });
            }
            arcs.push(out);
            i += 1;
        }
        Region { nodes, arcs, woken }
    }

    /// The ways on from node `n` in `root`'s segment: to a node, or `None` to the segment's end.
    fn arcs(&self, n: NodeId, root: Root, woken: &mut Vec<(NodeId, Symbol)>) -> Vec<(Option<NodeId>, Path)> {
        let base = self.code(n);
        let mut out = Vec::new();
        let call = self.call(n);
        let mut ends_here = |s: Symbol, cost: Mct| out.push((None, base.clone().with(WorstStep::Call(s, cost))));
        if let Some((s, c)) = call {
            match &c.behaviour {
                Behaviour::Leaves(Some(_)) => ends_here(s, self.cost(s)),
                Behaviour::Leaves(None) => out.push((None, base.clone())),
                Behaviour::ReturnsOrLeaves { .. } => ends_here(s, self.leave_cost(s)),
                Behaviour::Sleeps(_) => ends_here(s, self.cost(s)),
                Behaviour::DependsOnError(_) if !self.continues(root) => ends_here(s, self.cost(s)),
                // A run ends at the call: the `TC` and its way on are the switch's.
                Behaviour::Yields(_) if self.mode == Mode::Run => out.push((None, Path::default())),
                _ => {}
            }
        }
        // In a run, `CCS NEWJOB` finds a job released, and goes on to the yield's call, the next
        // word, not past it.
        let switches = self.mode == Mode::Run && self.insn(n) == (Op::Ccs, &Operand::Runtime(Symbol::Newjob));
        for &(v, e) in &self.graph.nodes[n].succ {
            if switches && e == Edge::Skip(2) {
                continue;
            }
            if let Edge::Call(s) = e {
                match self.interface.call(s).map(|c| &c.behaviour) {
                    Some(Behaviour::Sleeps(_)) => {
                        woken.push((v, s));
                        continue;
                    }
                    Some(Behaviour::Yields(_)) if self.mode == Mode::Run => {
                        woken.push((v, s));
                        continue;
                    }
                    Some(Behaviour::DependsOnError(_)) if !self.continues(root) => continue,
                    _ => {}
                }
            }
            let path = base.clone().then(&self.edge(e));
            // A run goes on into the next state: only a switch point ends it.
            let to = (!self.returns_from(root, n) && (self.mode != Mode::Segment || !self.sinks.contains(&v))).then_some(v);
            out.push((to, path));
        }
        out
    }

    /// The longest way through `region`, loops collapsed by their bounds: `None` if some loop
    /// can't be bounded.
    fn solve(&mut self, r: &Region) -> Option<Path> {
        let n = r.nodes.len();
        let mut preds = vec![Vec::new(); n];
        for (u, arcs) in r.arcs.iter().enumerate() {
            for a in arcs {
                if let To::Node(v) = a.to {
                    preds[v].push(u);
                }
            }
        }
        let rpo = reverse_postorder(r);
        let idom = dominators(&rpo, &preds);
        let dominates = |a: usize, b: usize| {
            let mut x = b;
            loop {
                if x == a {
                    return true;
                }
                if x == 0 {
                    return false;
                }
                x = idom[x];
            }
        };
        // Back edges, by their heads.
        let mut back: HashMap<usize, Vec<usize>> = HashMap::new();
        for (u, arcs) in r.arcs.iter().enumerate() {
            for a in arcs {
                if let To::Node(v) = a.to
                    && dominates(v, u)
                {
                    back.entry(v).or_default().push(u);
                }
            }
        }
        let start = self.graph.nodes[r.nodes[0]].instance;
        let Some(order) = topological(r, &back) else {
            self.fail(start, "has a loop with two ways in, which WCET can't bound".to_string());
            return None;
        };
        let mut loops = Vec::new();
        let mut heads: Vec<usize> = back.keys().copied().collect();
        heads.sort_unstable();
        for head in heads {
            let sources = back[&head].clone();
            let node = &self.graph.nodes[r.nodes[head]];
            let at = At {
                instance: node.instance,
                item: node.item,
            };
            let Some(&bound) = self.heads.get(&at) else {
                self.fail(
                    node.instance,
                    format!("goes back to item {}, which no loop's bound is for", node.item),
                );
                return None;
            };
            let mut body = vec![false; n];
            body[head] = true;
            let mut stack = sources.clone();
            while let Some(u) = stack.pop() {
                if !body[u] {
                    body[u] = true;
                    stack.extend(preds[u].iter().copied());
                }
            }
            let size = body.iter().filter(|&&b| b).count();
            loops.push(Loop {
                head,
                sources,
                body,
                size,
                bound,
            });
        }
        for l in &loops {
            let node = &self.graph.nodes[r.nodes[l.head]];
            let at = At {
                instance: node.instance,
                item: node.item,
            };
            if self.checked.insert(at)
                && let Err(what) = self.check_shape(r, l, &idom, &dominates)
            {
                self.fail(node.instance, format!("the loop at {}: {what}", l.bound.head));
            }
        }
        if !self.errors.is_empty() {
            return None;
        }
        // Innermost first: each loop's parent is the smallest that holds its head.
        let mut by_size: Vec<usize> = (0..loops.len()).collect();
        by_size.sort_by_key(|&l| loops[l].size);
        let mut parent = vec![None; loops.len()];
        let mut loop_of = vec![None; n];
        for (i, &l) in by_size.iter().enumerate() {
            parent[l] = by_size[i + 1..].iter().copied().find(|&p| loops[p].body[loops[l].head]);
        }
        for &l in by_size.iter().rev() {
            for (u, &inside) in loops[l].body.iter().enumerate() {
                if inside {
                    loop_of[u] = Some(l);
                }
            }
        }
        let scopes = Scopes {
            region: r,
            loops: &loops,
            parent: &parent,
            loop_of: &loop_of,
            order: &order,
        };
        let mut outs: Vec<Vec<Arc>> = vec![Vec::new(); loops.len()];
        for &l in &by_size {
            match scopes.summarise(Some(l), &outs) {
                Ok(arcs) => outs[l] = arcs,
                Err(what) => {
                    self.fail(start, what);
                    return None;
                }
            }
        }
        match scopes.summarise(None, &outs) {
            Ok(arcs) => arcs.into_iter().find(|a| a.to == To::End).map(|a| a.path).or_else(|| {
                self.fail(start, "has a segment with no end".to_string());
                None
            }),
            Err(what) => {
                self.fail(start, what);
                None
            }
        }
    }

    /// Checks loop `l`'s bound against its code: it goes round only by `TCF` to its head, and
    /// every way round passes its counter's step, which is right after the test that leaves it. A
    /// `for` counter steps by 1 from a constant start and leaves at a constant end, a `while`
    /// counter by −1 from its bound and leaves at 0; nothing else writes it. So the code allows
    /// the end less the start back edges, or the bound, and the bound must allow at least that.
    fn check_shape(&self, r: &Region, l: &Loop, idom: &[usize], dominates: &dyn Fn(usize, usize) -> bool) -> Result<(), String> {
        let head = &self.graph.nodes[r.nodes[l.head]];
        let instance = head.instance;
        let items = &self.lir.instances[instance].items;
        for &u in &l.sources {
            let source = &self.graph.nodes[r.nodes[u]];
            let ok = source.instance == instance && self.insn(r.nodes[u]) == (Op::Tcf, &Operand::Label(l.bound.head));
            if !ok {
                return Err(format!("goes round other than by `TCF {}`", l.bound.head));
            }
            if source.item < head.item {
                return Err(format!("goes round from item {}, before its head", source.item));
            }
        }
        let inside: Vec<usize> = (0..r.nodes.len())
            .filter(|&u| l.body[u] && self.graph.nodes[r.nodes[u]].instance == instance)
            .collect();
        let step = inside.iter().find_map(|&u| {
            let step = step_at(self.lir, items, self.graph.nodes[r.nodes[u]].item)?;
            // The test leaves the loop when it jumps.
            let test = inside
                .iter()
                .copied()
                .find(|&t| self.graph.nodes[r.nodes[t]].item == step.test)?;
            // The test is the step's own `BZF` ([`step_at`]), which falls through to the step's
            // `CAF`, in the loop: its jump must go out of it.
            let leaves = r.arcs[test].iter().any(|a| match a.to {
                To::Node(v) => !l.body[v],
                To::End => true,
            });
            (leaves && l.sources.iter().all(|&s| dominates(u, s))).then_some(step)
        });
        let Some(step) = step else {
            return Err("no counter's step that every way round passes".to_string());
        };
        // The counter's start is the nearest write of it that every way in passes, and no other
        // write may come between it and the loop, nor any but the step inside it. (A build with
        // `--poison` writes each frame word at entry too, before the start.)
        let writes_at = |u: usize| {
            let node = &self.graph.nodes[r.nodes[u]];
            writes(&self.lir.instances[node.instance].items[node.item], step.slot)
        };
        let mut w = idom[l.head];
        while !writes_at(w) {
            if w == 0 {
                return Err("its counter has no start that every way in passes".to_string());
            }
            w = idom[w];
        }
        if let Some(&u) = inside
            .iter()
            .find(|&&u| writes_at(u) && self.graph.nodes[r.nodes[u]].item != step.item)
        {
            return Err(format!(
                "its counter is written at item {} inside it",
                self.graph.nodes[r.nodes[u]].item
            ));
        }
        // Every way in from the start: back from the head's entries to the start, which they all
        // reach, as it dominates the head.
        let mut preds = vec![Vec::new(); r.nodes.len()];
        for (u, arcs) in r.arcs.iter().enumerate() {
            for a in arcs {
                if let To::Node(v) = a.to {
                    preds[v].push(u);
                }
            }
        }
        let mut seen = vec![false; r.nodes.len()];
        seen[w] = true;
        let mut stack: Vec<usize> = preds[l.head].iter().copied().filter(|&p| !l.body[p]).collect();
        while let Some(u) = stack.pop() {
            if std::mem::replace(&mut seen[u], true) {
                continue;
            }
            if writes_at(u) {
                let item = self.graph.nodes[r.nodes[u]].item;
                return Err(format!("its counter is written at item {item} after its start"));
            }
            stack.extend(preds[u].iter().copied());
        }
        let start = self.graph.nodes[r.nodes[w]].item;
        let first = match (&items[start], flow::prev(items, start)) {
            (
                Item::Insn {
                    op: Op::Xch | Op::Ts, ..
                },
                Some((Op::Caf, Operand::Const(k))),
            ) => constant(self.lir, *k),
            _ => None,
        };
        let Some(first) = first else {
            return Err("its counter doesn't start at a constant".to_string());
        };
        let allowed = match step.end {
            Some(end) => i32::from(end) - i32::from(first),
            None => i32::from(first),
        };
        if allowed < 0 || allowed as u32 > l.bound.back_edges {
            return Err(format!(
                "its code allows {allowed} back edges, and its bound {}",
                l.bound.back_edges
            ));
        }
        Ok(())
    }

    /// Every inhibited stretch in jobs' code. A task runs inhibited from its entry to its end,
    /// so its run is its stretch.
    fn stretches(&mut self) -> Vec<Stretch> {
        let mut found: Vec<Stretch> = Vec::new();
        let mut memo = HashMap::new();
        for n in 0..self.graph.nodes.len() {
            let node = &self.graph.nodes[n];
            if self.insn(n).0 != Op::Inhint
                || !matches!(self.lir.instances[node.instance].context, Context::Job(_) | Context::Shared)
            {
                continue;
            }
            let start = At {
                instance: node.instance,
                item: node.item,
            };
            let release = self.walk(n, Phase::Inhibited, false, &mut memo, &mut HashSet::new());
            let stretch = match release {
                Release::At(path) => Stretch {
                    start,
                    wcet: Some(path.mct),
                    worst: path.steps,
                },
                Release::Never => Stretch {
                    start,
                    wcet: None,
                    worst: Vec::new(),
                },
            };
            match found.iter_mut().find(|s| s.start == start) {
                Some(s) => {
                    if stretch.wcet.is_none() || s.wcet.is_some_and(|w| stretch.wcet.is_some_and(|x| x > w)) {
                        *s = stretch;
                    }
                }
                None => found.push(stretch),
            }
        }
        found.sort_by_key(|s| s.start);
        found
    }

    /// The longest way from arriving at node `n` in `phase`, with A free of overflow if `clean`, to
    /// where an interrupt can come in: after an instruction that runs once `RELINT` has, other than
    /// `INHINT` or `RELINT`, that leaves no overflow in A; or in a call that releases. The walk
    /// goes on across entries, and a call that goes on inhibited is its cost.
    fn walk(
        &self,
        n: NodeId,
        phase: Phase,
        clean: bool,
        memo: &mut HashMap<(NodeId, Phase, bool), Release>,
        stack: &mut HashSet<(NodeId, Phase, bool)>,
    ) -> Release {
        let key = (n, phase, clean);
        if let Some(r) = memo.get(&key) {
            return r.clone();
        }
        if !stack.insert(key) {
            // Round a loop with interrupts off: nothing bounds it.
            return Release::Never;
        }
        let (op, _) = self.insn(n);
        let base = self.code(n);
        let call = self.call(n);
        // A call that leaves the job ends the stretch too: its cost runs to the scheduler's
        // `CHJREL`, after its `RELINT`. The dispatch is a stretch of the runtime's own, at most
        // its cost (140 + 60 a job, and 67 where a job interprets), far under any bound, and it enters a job released.
        let release_in = |s: Symbol, cost: Mct| {
            if self.mutation == Some(Mutation::FreeInhibitedCalls) {
                return Release::At(base.clone());
            }
            Release::At(base.clone().with(WorstStep::Call(s, cost)))
        };
        let mut best: Option<Release> = None;
        let mut goes_on = true;
        if let Some((s, c)) = call {
            let ends = match &c.behaviour {
                // Past a leave with no cost nothing is a job's: the stretch ends at its `TC`.
                Behaviour::Leaves(None) => Some(Release::At(base.clone())),
                Behaviour::Leaves(Some(_)) | Behaviour::Yields(_) | Behaviour::Sleeps(_) => Some(release_in(s, self.cost(s))),
                _ if c.interrupts == Some(Interrupts::Releases) => Some(release_in(s, self.cost(s))),
                _ => None,
            };
            if let Some(end) = ends {
                best = Some(end);
                goes_on = false;
            } else if matches!(c.behaviour, Behaviour::ReturnsOrLeaves { .. }) {
                best = Some(release_in(s, self.leave_cost(s)));
            }
        }
        if goes_on {
            let after = match op {
                Op::Relint => Phase::Released,
                Op::Inhint => Phase::Inhibited,
                _ => phase,
            };
            let clean_after = match call {
                Some((_, c)) => c.a_clean_on_return,
                None => clean_after(op, clean),
            };
            // Where a returning call may take an interrupt itself, it is the end.
            let lets_in = call.is_some_and(|(_, c)| c.interrupts == Some(Interrupts::Any));
            for &(v, e) in &self.graph.nodes[n].succ {
                let here = match e {
                    Edge::Call(_) | Edge::Save | Edge::Saved if self.mutation == Some(Mutation::FreeInhibitedCalls) => {
                        base.clone()
                    }
                    _ => base.clone().then(&self.edge(e)),
                };
                let release = if phase == Phase::Released && !matches!(op, Op::Inhint | Op::Relint) && (clean_after || lets_in) {
                    Release::At(here)
                } else {
                    match self.walk(v, after, clean_after, memo, stack) {
                        Release::At(rest) => Release::At(here.then(&rest)),
                        Release::Never => Release::Never,
                    }
                };
                best = Some(match best {
                    Some(b) => b.max(release),
                    None => release,
                });
            }
        }
        stack.remove(&key);
        let release = best.unwrap_or(Release::Never);
        memo.insert(key, release.clone());
        release
    }

    /// Each runtime call the code makes, in the order of `Symbol::ALL`, at the program's quantities.
    fn calls(&self) -> Vec<CallCost> {
        let mut used: HashSet<Symbol> = HashSet::new();
        for body in self.lir.instances.iter() {
            for item in &body.items {
                if let Item::Insn {
                    op: Op::Tc | Op::Tcf,
                    operand: Operand::Runtime(s),
                    ..
                } = item
                {
                    used.insert(*s);
                }
            }
        }
        if used.contains(&Symbol::Save) {
            used.insert(Symbol::Swreturn);
        }
        self.interface
            .calls()
            .filter(|c| used.contains(&c.symbol))
            .filter_map(|c| {
                let cost = c.behaviour.cost()?.clone();
                let leave = match &c.behaviour {
                    Behaviour::ReturnsOrLeaves { leave, .. } => Some((leave.clone(), self.at(leave))),
                    _ => None,
                };
                Some(CallCost {
                    symbol: c.symbol,
                    at: self.at(&cost),
                    cost,
                    leave,
                })
            })
            .collect()
    }
}

/// Whether A may hold no overflow after `op` runs, when before it `clean` said so.
fn clean_after(op: Op, clean: bool) -> bool {
    match op {
        Op::Ad | Op::Su | Op::Ads => false,
        Op::Ca
        | Op::Cae
        | Op::Caf
        | Op::Cs
        | Op::Dca
        | Op::Dcs
        | Op::Xch
        | Op::Dxch
        | Op::Mp
        | Op::Dv
        | Op::Das
        | Op::Ccs
        | Op::Ts => true,
        // A transfer leaves A as it is; the code it goes to is walked.
        Op::Mask
        | Op::Lxch
        | Op::Qxch
        | Op::Bzf
        | Op::Bzmf
        | Op::Noop
        | Op::Inhint
        | Op::Relint
        | Op::Index
        | Op::Tc
        | Op::Tcf
        | Op::Return => clean,
    }
}

/// The item a label is on: the first instruction after it.
fn item_of(items: &[Item], label: Label) -> Option<usize> {
    let at = items.iter().position(|item| *item == Item::Label(label))?;
    (at..items.len()).find(|&i| matches!(items[i], Item::Insn { .. }))
}

fn constant(lir: &Lir, k: crate::lir::ConstId) -> Option<i16> {
    match lir.consts.get(k)? {
        Words::Single(w) => Some(w.as_i16()),
        Words::Double(_) => None,
    }
}

/// A loop counter's step: `CAF ±1; ADS s` right after its test, `EXTEND BZF` of the way out, which
/// for a `for` follows `CAE s; AD −end`, and for a `while` `CAE s`.
struct Step {
    item: usize,
    slot: SlotRef,
    test: usize,
    /// A `for`'s end; a `while` ends at 0, stepping by −1.
    end: Option<i16>,
}

fn step_at(lir: &Lir, items: &[Item], item: usize) -> Option<Step> {
    let insn = |i: usize| match items.get(i)? {
        Item::Insn { op, operand, .. } => Some((*op, operand)),
        _ => None,
    };
    let (Op::Ads, Operand::Slot(slot)) = insn(item)? else {
        return None;
    };
    let (Op::Caf, Operand::Const(by)) = insn(item.checked_sub(1)?)? else {
        return None;
    };
    let (Op::Bzf, Operand::Label(_)) = insn(item.checked_sub(2)?)? else {
        return None;
    };
    let loads = |i: usize| matches!(insn(i), Some((Op::Cae, Operand::Slot(s))) if s == slot);
    let end = match constant(lir, *by)? {
        1 => {
            let (Op::Ad, Operand::Const(end)) = insn(item.checked_sub(3)?)? else {
                return None;
            };
            if !loads(item.checked_sub(4)?) {
                return None;
            }
            Some(constant(lir, *end)?.checked_neg()?)
        }
        -1 if loads(item.checked_sub(3)?) => None,
        _ => return None,
    };
    Some(Step {
        item,
        slot: *slot,
        test: item - 2,
        end,
    })
}

/// Whether `item` writes the word `slot`.
fn writes(item: &Item, slot: SlotRef) -> bool {
    let Item::Insn {
        op,
        operand: Operand::Slot(s),
        ..
    } = item
    else {
        return false;
    };
    if s.instance != slot.instance || s.slot != slot.slot {
        return false;
    }
    let words: u8 = match op {
        Op::Xch | Op::Ts | Op::Ads | Op::Lxch | Op::Qxch => 1,
        Op::Dxch | Op::Das => 2,
        _ => return false,
    };
    (s.word..s.word + words).contains(&slot.word)
}

fn reverse_postorder(r: &Region) -> Vec<usize> {
    let n = r.nodes.len();
    let mut seen = vec![false; n];
    let mut post = Vec::with_capacity(n);
    let mut stack = vec![(0, 0)];
    seen[0] = true;
    while let Some(&mut (u, ref mut next)) = stack.last_mut() {
        let arcs = &r.arcs[u];
        if let Some(a) = arcs.get(*next) {
            *next += 1;
            if let To::Node(v) = a.to
                && !seen[v]
            {
                seen[v] = true;
                stack.push((v, 0));
            }
        } else {
            post.push(u);
            stack.pop();
        }
    }
    post.reverse();
    post
}

/// Each node's immediate dominator, the start's its own (Cooper, Harvey and Kennedy).
fn dominators(rpo: &[usize], preds: &[Vec<usize>]) -> Vec<usize> {
    const NONE: usize = usize::MAX;
    let mut order = vec![NONE; preds.len()];
    for (i, &v) in rpo.iter().enumerate() {
        order[v] = i;
    }
    let mut idom = vec![NONE; preds.len()];
    idom[rpo[0]] = rpo[0];
    let intersect = |idom: &[usize], mut a: usize, mut b: usize| {
        while a != b {
            while order[a] > order[b] {
                a = idom[a];
            }
            while order[b] > order[a] {
                b = idom[b];
            }
        }
        a
    };
    let mut changed = true;
    while changed {
        changed = false;
        for &b in &rpo[1..] {
            let mut new = NONE;
            for &p in &preds[b] {
                if idom[p] != NONE {
                    new = if new == NONE { p } else { intersect(&idom, p, new) };
                }
            }
            if idom[b] != new {
                idom[b] = new;
                changed = true;
            }
        }
    }
    idom
}

/// The region's nodes in an order where every arc but a back edge goes forward: `None` if the
/// rest still go round, a loop with two ways in.
fn topological(r: &Region, back: &HashMap<usize, Vec<usize>>) -> Option<Vec<usize>> {
    let n = r.nodes.len();
    let is_back = |u: usize, v: usize| back.get(&v).is_some_and(|s| s.contains(&u));
    let mut ins = vec![0usize; n];
    for (u, arcs) in r.arcs.iter().enumerate() {
        for a in arcs {
            if let To::Node(v) = a.to
                && !is_back(u, v)
            {
                ins[v] += 1;
            }
        }
    }
    let mut ready: Vec<usize> = (0..n).filter(|&u| ins[u] == 0).collect();
    let mut order = Vec::with_capacity(n);
    while let Some(u) = ready.pop() {
        order.push(u);
        for a in &r.arcs[u] {
            if let To::Node(v) = a.to
                && !is_back(u, v)
            {
                ins[v] -= 1;
                if ins[v] == 0 {
                    ready.push(v);
                }
            }
        }
    }
    (order.len() == n).then_some(order)
}

/// A region's loops, nested, for collapsing innermost first.
struct Scopes<'r> {
    region: &'r Region,
    loops: &'r [Loop],
    parent: &'r [Option<usize>],
    loop_of: &'r [Option<usize>],
    order: &'r [usize],
}

impl Scopes<'_> {
    fn inside(&self, scope: Option<usize>, u: usize) -> bool {
        scope.is_none_or(|l| self.loops[l].body[u])
    }

    /// What node `u` of `scope` is there: itself, or the loop directly inside `scope` that holds
    /// it, by its head.
    fn rep(&self, scope: Option<usize>, u: usize) -> (usize, Option<usize>) {
        let mut l = self.loop_of[u];
        let mut child = None;
        while l != scope {
            child = l;
            l = self.parent[l.expect("a node of a scope is in it")];
        }
        match child {
            None => (u, None),
            Some(c) => (self.loops[c].head, Some(c)),
        }
    }

    /// The ways out of `scope`, a loop or the whole region, from arriving at its entry: for a
    /// loop, its bound times the longest way round, then the longest way from its head to each
    /// way out. A loop is one node of the scope that holds it, with `outs` its ways out.
    fn summarise(&self, scope: Option<usize>, outs: &[Vec<Arc>]) -> Result<Vec<Arc>, String> {
        let entry = scope.map_or(0, |l| self.loops[l].head);
        let head = scope.map(|l| self.loops[l].head);
        let arcs_of = |u: usize| -> &[Arc] {
            match self.rep(scope, u) {
                (_, Some(c)) => &outs[c],
                (_, None) => &self.region.arcs[u],
            }
        };
        // The longest way to each node, and the arc it came by.
        let mut dist: HashMap<usize, (Mct, Option<(usize, usize)>)> = HashMap::from([(entry, (Mct::new(0), None))]);
        let mut round: Option<(Mct, usize, usize)> = None;
        let mut exits: Vec<(To, Mct, usize, usize)> = Vec::new();
        for &u in self.order {
            if !self.inside(scope, u) || self.rep(scope, u).0 != u {
                continue;
            }
            let Some(&(d, _)) = dist.get(&u) else { continue };
            for (i, a) in arcs_of(u).iter().enumerate() {
                let total = d + a.path.mct;
                match a.to {
                    To::Node(v) if Some(v) == head => {
                        if round.is_none_or(|(m, ..)| total > m) {
                            round = Some((total, u, i));
                        }
                    }
                    To::Node(v) if self.inside(scope, v) => {
                        let (k, _) = self.rep(scope, v);
                        if dist.get(&k).is_none_or(|&(m, _)| total > m) {
                            dist.insert(k, (total, Some((u, i))));
                        }
                    }
                    to => match exits.iter_mut().find(|e| e.0 == to) {
                        Some(e) if e.1 >= total => {}
                        Some(e) => *e = (to, total, u, i),
                        None => exits.push((to, total, u, i)),
                    },
                }
            }
        }
        let trace = |mut u: usize, i: usize| -> Path {
            let mut arcs = vec![&arcs_of(u)[i]];
            while let Some(&(_, Some((p, j)))) = dist.get(&u) {
                arcs.push(&arcs_of(p)[j]);
                u = p;
            }
            arcs.iter().rev().fold(Path::default(), |path, a| path.then(&a.path))
        };
        let lead = match scope {
            None => Path::default(),
            Some(l) => {
                let Some((_, u, i)) = round else {
                    return Err(format!("the loop at {} has no way round", self.loops[l].bound.head));
                };
                let each = trace(u, i);
                let back_edges = self.loops[l].bound.back_edges;
                Path::default().with(WorstStep::Loop {
                    back_edges,
                    each: each.mct,
                    round: each.steps,
                })
            }
        };
        Ok(exits
            .into_iter()
            .map(|(to, _, u, i)| Arc {
                to,
                path: lead.clone().then(&trace(u, i)),
            })
            .collect())
    }
}

#[cfg(test)]
mod tests;
