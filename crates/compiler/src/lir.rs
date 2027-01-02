//! LIR: AGC instructions, per body. Still symbolic: operands name frame slots, labels and
//! constants, not addresses. Layout makes them concrete, and emit prints them. `lower` builds it
//! from MIR.

use std::{
    collections::{BTreeSet, HashSet},
    fmt::{self, Write},
};

use agc::{Op, OperandKind, Word, arith::Words, runtime::SymbolKind};
use syntax::{
    Span, define_id,
    index::{Idx, IndexVec},
};

use crate::{
    TEST_WORDS,
    analysis::roots::Requests,
    hir::{self, GlobalId},
    mir::BodyKind,
    mir::{BlockId, BodyId, SlotId},
    symbol::{Interner, Symbol},
    verify::{VerifyError, Where},
};

pub mod flow;
pub mod peephole;

define_id!(pub struct ConstId, "k");
// An instance is a body's code for one context: a sub called from a job and from a task has two,
// each with its own workspace.
define_id!(pub struct InstanceId, "i");

pub struct Lir {
    pub instances: IndexVec<InstanceId, LirBody>,
    /// The jobs, in row order: the job table's rows, which the runtime's scheduler runs.
    pub jobs: Vec<Job>,
    /// The tasks, in row order: the task table's rows, which T3RUPT runs.
    pub tasks: Vec<Task>,
    /// The programs, in row order, `P00` first: the program table's rows.
    pub programs: Vec<Program>,
    /// What the interrupt context, which all tasks share, stages for their end saves.
    pub interrupt: Staging,
    /// Constants, in fixed memory: each distinct word or pair of words once. A `dp`'s pair is
    /// one constant, for the double-word instructions; a single word of it is another.
    pub consts: IndexVec<ConstId, Words>,
    /// The module-level `var`s, as HIR numbers them.
    pub globals: IndexVec<GlobalId, Global>,
    /// What the program puts on the downlist, in slot order: DOWNRUPT reads each run's pairs
    /// from its `var`'s committed words (emit's `DNSnnn`).
    pub downlist: Vec<crate::hir::Downlisted>,
    /// Whether stores go straight to the `var`s, outside the saves: only
    /// `lower::Mutation::StoreInPlace` does that, and the verifier lets it.
    pub stores_in_place: bool,
}

/// The test words a program has ([`Lir::test_words`]): `ASSRTVAL`, which `$tests::exit_with`
/// writes; `TESTW0` up to the last `$tests::set_raw` writes; `TESTEND` and `TESTFAIL`, which
/// `goto $tests::pass` and `goto $tests::fail` write.
#[derive(Debug, Clone, Copy, Default, PartialEq, Eq)]
pub struct TestWords {
    pub assrtval: bool,
    /// How many of `TESTW0` to `TESTW15` from the first.
    pub slots: u8,
    pub end: bool,
}

impl TestWords {
    /// The erasable words they take.
    #[must_use]
    pub fn words(&self) -> u32 {
        u32::from(self.assrtval) + u32::from(self.slots) + 2 * u32::from(self.end)
    }
}

/// A module-level `var`'s words, and its writer's working copy of them (proposal
/// jobs-and-scheduler, 4.1).
#[derive(Debug, Clone, PartialEq, Eq)]
pub struct Global {
    pub name: Symbol,
    pub words: u8,
    /// Its first value, which the fresh start (`PROGINIT`) gives it: constants of a word or two,
    /// in order. Empty for a pad var.
    pub init: Vec<ConstId>,
    /// The jobs or the tasks that store to it, in row order: one in each program at most
    /// (E0905), and all jobs or all tasks. They share its one working copy, since no two of them
    /// run while one program is selected.
    pub writers: Vec<Writer>,
    /// Whether its writers keep a working copy of it: when some store to it can't wait for the
    /// writer's save, which then commits the stored value itself (`copies`).
    pub copy: bool,
    /// A `pad var`'s numbers, which the ground loads, in word order: `None` for a `var`. Pad vars
    /// come first in the program's erasable, at `END-UE`, so each has the address
    /// [`Lir::pad_address`] gives it.
    pub pad: Option<Vec<PadNumber>>,
}

/// One number in a pad var, as the report lists it for the ground.
#[derive(Debug, Clone, PartialEq, Eq)]
pub struct PadNumber {
    /// The var's name with the path to the number: `nav.position[0]`.
    pub name: String,
    /// Its first word's offset from the var's.
    pub offset: u32,
    pub num: crate::types::Num,
}

/// A job's row in the job table, from 1: `JOBTAB +4(N-1)`. It numbers the job's words too: its
/// resume word, `JWORD +N-1`, and its save-pending word, `JSAVE +N`.
#[derive(Debug, Clone, Copy, PartialEq, Eq, Hash, PartialOrd, Ord)]
pub struct Row(u16);

impl Row {
    /// `MAIN`'s, which a fresh start starts.
    pub const MAIN: Row = Row(1);
    /// `DSKY`'s, which KEYRUPT1 and T4RUPT start by `DSKYROW`.
    pub const DSKY: Row = Row(2);

    /// The row of the job `index` places from the first.
    #[must_use]
    pub fn of(index: usize) -> Row {
        Row(u16::try_from(index + 1).expect("fewer than 2^15 jobs"))
    }

    #[must_use]
    pub fn number(self) -> u16 {
        self.0
    }

    /// The row's number, as the word after `TC OWNWORD` and `TC SAVE`.
    #[must_use]
    pub fn word(self) -> Word {
        Word::from_bits(self.0)
    }
}

impl fmt::Display for Row {
    fn fmt(&self, f: &mut fmt::Formatter<'_>) -> fmt::Result {
        write!(f, "row {}", self.0)
    }
}

/// A task's row in the task table, from 1: `TASKTAB +3(M-1)`. The running-root word of task M is
/// -M, and the timer entry's armed word.
#[derive(Debug, Clone, Copy, PartialEq, Eq, Hash, PartialOrd, Ord)]
pub struct TaskRow(u16);

impl TaskRow {
    /// The row of the task `index` places from the first.
    #[must_use]
    pub fn of(index: usize) -> TaskRow {
        TaskRow(u16::try_from(index + 1).expect("fewer than 2^15 tasks"))
    }

    #[must_use]
    pub fn number(self) -> u16 {
        self.0
    }

    /// The row's number, as the word after `TC TASKARM` and `TC TASKDSRM`.
    #[must_use]
    pub fn word(self) -> Word {
        Word::from_bits(self.0)
    }
}

impl fmt::Display for TaskRow {
    fn fmt(&self, f: &mut fmt::Formatter<'_>) -> fmt::Result {
        write!(f, "task row {}", self.0)
    }
}

/// A program's row in the program table, from 0, `P00`'s: the value of a `Program`, and what the
/// selected-program word (`SELPROG`) holds. Row `p` past 0 has bit `p` of the membership masks.
#[derive(Debug, Clone, Copy, PartialEq, Eq, Hash, PartialOrd, Ord)]
pub struct ProgramRow(u16);

impl ProgramRow {
    /// `P00`'s, which a fresh start selects.
    pub const IDLE: ProgramRow = ProgramRow(0);

    /// The row of the program `index` places from `P00`.
    #[must_use]
    pub fn of(index: usize) -> ProgramRow {
        ProgramRow(u16::try_from(index).expect("at most hir::Program::MAX programs"))
    }

    /// The row, from 0: not the program's `number`, which PROG shows.
    #[must_use]
    pub fn index(self) -> u16 {
        self.0
    }

    /// The row, as a `Program`'s value holds it.
    #[must_use]
    pub fn word(self) -> Word {
        Word::from_bits(self.0)
    }

    /// Its bit in a job's or a task's membership mask: none for `P00`, which lists nothing.
    #[must_use]
    pub fn bit(self) -> u16 {
        if self.0 == 0 { 0 } else { 1 << (self.0 - 1) }
    }
}

impl fmt::Display for ProgramRow {
    fn fmt(&self, f: &mut fmt::Formatter<'_>) -> fmt::Result {
        write!(f, "program row {}", self.0)
    }
}

/// A program: a row of the program table, which `SELECTP` reads.
#[derive(Debug, Clone)]
pub struct Program {
    pub name: Symbol,
    pub row: ProgramRow,
    /// What PROG shows while it's selected, `MODREG`: in `hir::Program::NUMBERS`.
    pub number: u16,
    /// The program an abort while it's selected selects.
    pub abort: ProgramRow,
    /// Whether some program aborts into it (`P00` does): an abort while it's selected keeps the
    /// selection.
    pub is_abort: bool,
    /// The jobs and the tasks it lists, in row order.
    pub jobs: Vec<Row>,
    pub tasks: Vec<TaskRow>,
}

/// Whose copy of a body some code is: a job's, the interrupt context's, which all tasks share
/// (proposal jobs-and-scheduler, 2.4), or the jobs' shared copy of a yield-free sub whose code is
/// the same in every job that calls it ([`Lir::runs_in`] says which).
#[derive(Debug, Clone, Copy, PartialEq, Eq, Hash, PartialOrd, Ord)]
pub enum Context {
    Job(Row),
    Interrupt,
    /// One copy of a sub for every job that calls it. Nothing it reaches yields, saves or
    /// captures, so each call runs to its return with no other job running between, and its
    /// workspace, in unswitched erasable, holds values only during a call.
    Shared,
}

impl fmt::Display for Context {
    fn fmt(&self, f: &mut fmt::Formatter<'_>) -> fmt::Result {
        match self {
            Context::Job(row) => write!(f, "{row}"),
            Context::Interrupt => f.write_str("interrupt"),
            Context::Shared => f.write_str("shared"),
        }
    }
}

/// Who stores to a module-level `var`: a job, or a task, each a writer of its own.
#[derive(Debug, Clone, Copy, PartialEq, Eq, Hash)]
pub enum Writer {
    Job(Row),
    Task(TaskRow),
}

impl Writer {
    /// The context its code runs in.
    #[must_use]
    pub fn context(self) -> Context {
        match self {
            Writer::Job(row) => Context::Job(row),
            Writer::Task(_) => Context::Interrupt,
        }
    }
}

impl fmt::Display for Writer {
    fn fmt(&self, f: &mut fmt::Formatter<'_>) -> fmt::Result {
        match self {
            Writer::Job(row) => write!(f, "{row}"),
            Writer::Task(row) => write!(f, "{row}"),
        }
    }
}

/// A kind of request word (proposal jobs-and-scheduler, 3.2): starts and stops have a bit for
/// each row of the job table, arms and disarms one for each row of the task table. A select is
/// no mask but one word holding a row (see [`Requested::Select`]): it is staged and applied by
/// the save with the masks, so it is a kind of request word too, but
/// [`request_bit`] and [`Requested::of_tasks`] are for the masks only.
#[derive(Debug, Clone, Copy, PartialEq, Eq, Hash)]
pub enum Requested {
    Start,
    Stop,
    Arm,
    Disarm,
    /// A select: one word, not a mask: the program table row of the program to select, plus
    /// one, or 0 for none, which `CCS` turns back into the row. The last select before the save
    /// wins.
    Select,
}

impl Requested {
    pub const ALL: [Requested; 5] = [
        Requested::Start,
        Requested::Stop,
        Requested::Arm,
        Requested::Disarm,
        Requested::Select,
    ];

    /// Whether `requests` has this kind.
    #[must_use]
    pub fn made(self, requests: Requests) -> bool {
        match self {
            Requested::Start => requests.start,
            Requested::Stop => requests.stop,
            Requested::Arm => requests.arm,
            Requested::Disarm => requests.disarm,
            Requested::Select => requests.select,
        }
    }

    /// Whether its bits are task rows, not job rows.
    #[must_use]
    pub fn of_tasks(self) -> bool {
        matches!(self, Requested::Arm | Requested::Disarm)
    }
}

impl From<hir::Request> for Requested {
    fn from(request: hir::Request) -> Requested {
        match request {
            hir::Request::Start => Requested::Start,
            hir::Request::Stop => Requested::Stop,
            hir::Request::Disarm => Requested::Disarm,
            hir::Request::Select => Requested::Select,
        }
    }
}

/// What a context stages for its saves: the request words of each kind it makes, and a due time
/// for each task it may arm.
#[derive(Debug, Clone, Default)]
pub struct Staging {
    pub requests: Requests,
    /// The tasks its arms can name, each with two words for the due time: empty unless it arms.
    pub arms: Vec<TaskRow>,
}

/// A task: a row of the task table, and its timer entry.
#[derive(Debug, Clone)]
pub struct Task {
    pub name: Symbol,
    pub row: TaskRow,
    /// In centiseconds: `None` for a one-shot task.
    pub every: Option<u32>,
    /// What a failed check in its code does: its row of `TASKPOL`, `Abort` or `Continue`.
    pub on_error: hir::OnError,
    /// What runs it: T3RUPT from the timer list, or T5RUPT.
    pub timer: hir::Timer,
    /// Its `run`'s instance, which T3RUPT enters.
    pub run: InstanceId,
}

/// A job: a row of the job table, and where each of its restart points resumes it.
#[derive(Debug, Clone)]
pub struct Job {
    pub name: Symbol,
    pub row: Row,
    /// Higher runs first. A plain word, as the job table's `DEC` holds it: MIR's verifier has
    /// already kept it in `hir::Job::PRIORITIES`, so a narrower type would only be checked twice.
    pub priority: u16,
    /// What a failed check in its code does: its row of `JOBPOL`.
    pub on_error: hir::OnError,
    /// What its code stages for its saves (see [`Operand::Request`]).
    pub staging: Staging,
    pub resume: ResumeTable,
}

impl Lir {
    /// The flat address of pad var `g`'s first word: the pad vars are the first of the program's
    /// erasable, in declaration order (emit). `None` for a `var`.
    #[must_use]
    pub fn pad_address(&self, g: GlobalId) -> Option<u16> {
        self.globals[g].pad.as_ref()?;
        let before: u16 = self
            .globals
            .iter()
            .take(g.index())
            .filter(|global| global.pad.is_some())
            .map(|global| u16::from(global.words))
            .sum();
        Some(agc::runtime::PROGRAM_ERASABLE.start + before)
    }

    /// The words `row`'s slot takes (docs/runtime.md, the job table): a job whose code calls the
    /// interpreter keeps the rest of the core set and its interpreter work area there too.
    #[must_use]
    pub fn slot_words(&self, row: Row) -> u32 {
        let interprets = self.instances.iter().any(|body| {
            body.context == Context::Job(row)
                && body.items.iter().any(|item| {
                    matches!(item, Item::Insn { operand: Operand::Runtime(s), .. }
                        if crate::interface::interface().call(*s).is_some_and(|c| c.interp))
                })
        });
        if interprets {
            crate::layout::INTERP_SLOT_WORDS
        } else {
            crate::layout::SLOT_WORDS
        }
    }

    /// The words each kind of request takes: a bit for each row of its table, 14 to a word, so a
    /// word is never negative; a select's one word.
    #[must_use]
    pub fn request_words(&self, kind: Requested) -> u8 {
        request_words(kind, self.jobs.len(), self.tasks.len())
    }

    /// The test words the program's code names, which only they are allocated for: a program
    /// that uses no `$tests` has none.
    #[must_use]
    pub fn test_words(&self) -> TestWords {
        let mut used = TestWords::default();
        let mut name = |operand: &Operand, words: u8| match operand {
            Operand::Runtime(agc::runtime::Symbol::Assrtval) => used.assrtval = true,
            Operand::Runtime(agc::runtime::Symbol::Testend) => used.end = true,
            Operand::TestWord(n) => used.slots = used.slots.max(n + words),
            _ => {}
        };
        for body in self.instances.iter() {
            for item in &body.items {
                match item {
                    Item::Insn { op, operand, .. } => name(operand, if op.is_double() { 2 } else { 1 }),
                    Item::Interp(region) => {
                        for op in &region.ops {
                            let words = match op {
                                Interpretive::Vload(_)
                                | Interpretive::Dot(_)
                                | Interpretive::Vxv(_)
                                | Interpretive::Vad(_)
                                | Interpretive::Vsu(_)
                                | Interpretive::Vstore(_) => 6,
                                Interpretive::Mxv(_) | Interpretive::Vxm(_) => 18,
                                _ => 2,
                            };
                            if let Some(operand) = op.operand() {
                                name(operand, words);
                            }
                        }
                    }
                    _ => {}
                }
            }
        }
        used
    }

    /// Whether interpretive code calls `VAGREE` (`RTB VAGREE`), which the program then has.
    #[must_use]
    pub fn calls_vagree(&self) -> bool {
        self.instances.iter().any(|body| {
            body.items.iter().any(|item| {
                matches!(item, Item::Interp(region)
                    if region.ops.iter().any(|op| matches!(op, Interpretive::Rtb(Operand::Runtime(agc::runtime::Symbol::Vagree)))))
            })
        })
    }

    /// Whether code calls `SPSIN` or `SPCOS` (`sin`, `cos`), which the program then has.
    #[must_use]
    pub fn calls_spsin(&self) -> bool {
        self.instances.iter().any(|body| {
            body.items.iter().any(|item| {
                matches!(
                    item,
                    Item::Insn {
                        operand: Operand::Runtime(agc::runtime::Symbol::Spsin | agc::runtime::Symbol::Spcos),
                        ..
                    }
                )
            })
        })
    }

    /// The subs `id`'s code calls directly, near or far.
    #[must_use]
    pub fn calls(&self, id: InstanceId) -> BTreeSet<InstanceId> {
        self.instances[id]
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
            .filter(|&t| self.instances.get(t).is_some_and(|b| b.kind == BodyKind::Sub))
            .collect()
    }

    /// The contexts each instance's code runs in: its own, or for a [`Context::Shared`] one,
    /// those of every job that calls it, directly or through other shared subs.
    #[must_use]
    pub fn runs_in(&self) -> IndexVec<InstanceId, BTreeSet<Context>> {
        let mut runs: IndexVec<InstanceId, BTreeSet<Context>> = self
            .instances
            .iter()
            .map(|body| match body.context {
                Context::Shared => BTreeSet::new(),
                own => BTreeSet::from([own]),
            })
            .collect();
        // Shared subs call only shared subs, and the call graph is acyclic, so this ends.
        loop {
            let mut changed = false;
            for id in self.instances.ids() {
                for callee in self.calls(id) {
                    if self.instances[callee].context != Context::Shared {
                        continue;
                    }
                    let from = runs[id].clone();
                    let before = runs[callee].len();
                    runs[callee].extend(from);
                    changed |= runs[callee].len() != before;
                }
            }
            if !changed {
                return runs;
            }
        }
    }

    /// The T5 tasks, by index into [`Lir::tasks`], in the order T5RUPT runs them: the last
    /// rows, in row order (runtime/adapted/t5disp.agc).
    #[must_use]
    pub fn t5_tasks(&self) -> Vec<usize> {
        (0..self.tasks.len())
            .filter(|&t| self.tasks[t].timer == hir::Timer::T5)
            .collect()
    }

    /// T5RUPT's round, in centiseconds: the wait after each T5 task's run to the next one's, in
    /// the order [`Lir::t5_tasks`] runs them. The tasks share one `every` (E0924), and it's
    /// spread over them as evenly as whole centiseconds go, so each comes once each `every`.
    /// Empty with no T5 task.
    #[must_use]
    pub fn t5_round(&self) -> Vec<u32> {
        let t5 = self.t5_tasks();
        let Some(&first) = t5.first() else { return Vec::new() };
        let every = self.tasks[first].every.expect("a T5 task has an `every` (E0924)");
        let n = u32::try_from(t5.len()).expect("fewer than 2^15 tasks");
        (0..n).map(|i| (i + 1) * every / n - i * every / n).collect()
    }

    /// Whether task row `row` is a T5 task's.
    #[must_use]
    pub fn is_t5(&self, row: TaskRow) -> bool {
        self.tasks.iter().any(|task| task.row == row && task.timer == hir::Timer::T5)
    }

    /// The rows some program lists but T5 tasks' (`SELALL`, runtime/sched/select.agc): the rows
    /// a select's walk steps. A row in no program has no bits, so no select touches it; the
    /// select steps a T5 task's row itself (runtime/adapted/t5disp.agc, `T5SEL`).
    #[must_use]
    pub fn listed_rows(&self) -> usize {
        let jobs: std::collections::BTreeSet<Row> = self.programs.iter().flat_map(|p| p.jobs.iter().copied()).collect();
        let tasks: std::collections::BTreeSet<TaskRow> = self
            .programs
            .iter()
            .flat_map(|p| p.tasks.iter().copied())
            .filter(|&row| !self.is_t5(row))
            .collect();
        jobs.len() + tasks.len()
    }

    /// The words each of the select's row masks takes (`NSELW`, runtime/sched/select.agc): a bit
    /// a job row and a task row, 14 a word, at least one word.
    #[must_use]
    pub fn select_words(&self) -> usize {
        (self.jobs.len() + self.tasks.len()).div_ceil(14).max(1)
    }

    /// The job rows by rank, the dispatch's order: the highest priority first, the earlier row
    /// first on a tie. Rank `k` is bit `k` of the ready word.
    #[must_use]
    pub fn ranks(&self) -> Vec<Row> {
        let mut rows: Vec<_> = self
            .jobs
            .iter()
            .map(|job| (std::cmp::Reverse(job.priority), job.row.number(), job.row))
            .collect();
        rows.sort_unstable();
        rows.into_iter().map(|(.., row)| row).collect()
    }

    /// The words `staging` takes: each kind of request it makes, and its due times.
    #[must_use]
    pub fn staging_words(&self, staging: &Staging) -> u32 {
        let words: u32 = Requested::ALL
            .into_iter()
            .filter(|kind| kind.made(staging.requests))
            .map(|kind| u32::from(self.request_words(kind)))
            .sum();
        words + 2 * u32::try_from(staging.arms.len()).expect("a few tasks")
    }

    /// What `context` stages.
    #[must_use]
    pub fn staging(&self, context: Context) -> Option<&Staging> {
        match context {
            Context::Job(row) => self.jobs.iter().find(|job| job.row == row).map(|job| &job.staging),
            Context::Interrupt => Some(&self.interrupt),
            Context::Shared => None,
        }
    }
}

/// The rows a request word has a bit for.
pub const REQUEST_BITS: u16 = 14;

/// The words a kind of request takes in a program of `jobs` jobs and `tasks` tasks.
#[must_use]
pub fn request_words(kind: Requested, jobs: usize, tasks: usize) -> u8 {
    let rows = match kind {
        Requested::Select => return 1,
        Requested::Start | Requested::Stop => jobs,
        Requested::Arm | Requested::Disarm => tasks,
    };
    u8::try_from(rows.div_ceil(usize::from(REQUEST_BITS))).expect("a few rows")
}

/// Where the bit for a request of row `row` (of the job or the task table) is: its word, and the
/// bit's value.
#[must_use]
pub fn request_bit(row: u16) -> (u8, Word) {
    let n = row - 1;
    let word = u8::try_from(n / REQUEST_BITS).expect("a few rows");
    (word, Word::from_bits(1 << (n % REQUEST_BITS)))
}

/// A restart point of a job: what the job's resume word holds once a save has entered it, from
/// 1 to [`Point::MAX`]. Only [`ResumeTable`] makes one, so a point stays far below `JSNEW`,
/// bit 14, the word of a job that must begin again at its start.
#[derive(Debug, Clone, Copy, PartialEq, Eq, Hash)]
pub struct Point(u16);

impl Point {
    /// The job's start, where the scheduler enters a job whose word is `JSNEW`, writing 1.
    pub const START: Point = Point(1);
    /// The last point a resume table has room for: a table is in one bank, so that the
    /// scheduler reads it through one CADR (runtime/sched/sched.agc, `RESUMEAT`), and its 2CADRs
    /// take 1022 words, all bank 37 has.
    pub const MAX: Point = Point(511);

    #[must_use]
    pub fn number(self) -> u16 {
        self.0
    }

    /// The point's number, as the save routine writes it in the resume word.
    #[must_use]
    pub fn word(self) -> Word {
        Word::from_bits(self.0)
    }
}

/// A job's resume table: the state entry each of its restart points resumes the job at after a
/// restart, point 1, the job's start, first. Each state's entry is a point, which each save
/// routine of a `goto` to it writes in the resume word.
#[derive(Debug, Clone)]
pub struct ResumeTable(Vec<Label>);

/// More restart points than a resume table has room for (E0817).
#[derive(Debug, Clone, Copy, PartialEq, Eq)]
pub struct TooManyPoints {
    pub points: usize,
}

impl ResumeTable {
    /// The table of `points`, the start first, if there are at most [`Point::MAX`].
    pub fn new(points: Vec<Label>) -> Result<ResumeTable, TooManyPoints> {
        assert!(!points.is_empty(), "a job has a start");
        if points.len() > usize::from(Point::MAX.0) {
            return Err(TooManyPoints { points: points.len() });
        }
        Ok(ResumeTable(points))
    }

    /// Each point with where it resumes, in order.
    pub fn iter(&self) -> impl Iterator<Item = (Point, Label)> + '_ {
        self.0.iter().zip(1..).map(|(&label, n)| (Point(n), label))
    }

    /// How many points there are, the number in the job table. Never 0: a job has a start.
    #[must_use]
    pub fn count(&self) -> u16 {
        u16::try_from(self.0.len()).expect("checked when made")
    }

    /// The job's start, point 1.
    #[must_use]
    pub fn start(&self) -> Label {
        self.0[0]
    }

    /// The points, to break one in a verifier test. The table can't grow through it.
    #[cfg(test)]
    pub(crate) fn labels_mut(&mut self) -> &mut [Label] {
        &mut self.0
    }
}

pub struct LirBody {
    /// The MIR body this is an instance of.
    pub body: BodyId,
    /// Whose copy of the body it is: a job's, whose code runs only in that job, the interrupt
    /// context's, which runs only in tasks, or a sub's shared copy, which runs in each job that
    /// calls it.
    pub context: Context,
    pub kind: BodyKind,
    pub name: Symbol,
    pub frame: Frame,
    pub items: Vec<Item>,
    /// The bound of each loop in the code.
    pub loops: Vec<LoopBound>,
    pub span: Span,
    /// The items `--poison`'s code is (`verify::overlay::poison`), right past the prologue: writes
    /// of poison, which the allocator doesn't count as uses, so a poisoned build shares words as
    /// the flight build does. Empty unless poisoned.
    pub poisoned: std::ops::Range<usize>,
}

/// A loop's bound, carried from MIR (`mir::LoopBound`): at most `back_edges` jumps back to `head`
/// each time it's entered. Only a loop some path goes round is carried.
#[derive(Debug, Clone, Copy, PartialEq, Eq)]
pub struct LoopBound {
    /// A `Label::Block` of the instance.
    pub head: Label,
    pub back_edges: u32,
}

#[derive(Debug, Clone, PartialEq, Eq)]
pub enum Item {
    Label(Label),
    /// `span` is the source the instruction comes from.
    Insn {
        op: Op,
        operand: Operand,
        span: Span,
    },
    /// A word of data in the code: the alarm code after `TC CHKFAIL`, `TC ALARM`, `TC ABTSTAGE`
    /// or `TC BAILOUT`, the job's row after `TC OWNWORD` or `TC SAVE` (0 for a task's), the task's
    /// row after `TC TASKARM` or `TC TASKDSRM`.
    Data(agc::Word),
    /// A word of an exit's table: the CADR of one of its save routines, which the `INDEX`ed
    /// `CAF` of the table's label loads for `TC SAVE`. The tables go after the code.
    Cadr(Label),
    /// The interpretive code after a `TC INTPRET`, up to its `EXIT` ([`Region`]). It takes
    /// words but nothing runs it as basic code: the call returns past it.
    Interp(Region),
    /// Before a `TS`: the value it stores fits in a word, so it never takes its overflow skip.
    /// Range analysis proved it (an overflow guard it removed), or the code before can't
    /// overflow there, on any path into it. It takes no words; the overlay verifier trusts it
    /// (memory.md 4.3).
    Fits,
}

/// An interpretive region (docs/proposals/vectors-and-maths.md 5.2): the ops after a
/// `TC INTPRET` that Luminary's interpreter runs on MPAC, then `EXIT` back to basic code. The
/// call is what the passes see run: it reads the ops' operands and writes their stores, leaves A,
/// L and Q and the interpreter's erasables (MPAC and the rest of the core set, the job's work
/// area) undefined, and may yield to another job between any two ops (`DANZIG`'s `TCF CHANG2`).
/// It comes back with the bank it was entered in, and the `EBANK` too (`INTEXIT`).
#[derive(Debug, Clone, PartialEq, Eq)]
pub struct Region {
    pub ops: Vec<Interpretive>,
}

/// An interpretive op. Each operand is the first word of a `dp` in erasable or in the constant
/// pool of the region's bank, which the interpreter reaches by its address alone.
#[derive(Debug, Clone, PartialEq, Eq)]
pub enum Interpretive {
    /// `DLOAD`: a `dp` into MPAC, MPAC+2 cleared, `dp` mode.
    Dload(Operand),
    /// `DMP`: MPAC times a `dp` (`agc::interp::dmp`).
    Dmp(Operand),
    /// `DDV`: MPAC divided by a `dp` (`agc::interp::ddv`). A quotient that doesn't fit sets
    /// OVFIND.
    Ddv(Operand),
    /// `VLOAD`: a `vec<dp>` into MPAC, `vector` mode.
    Vload(Operand),
    /// `DOT`: the vector in MPAC dotted with a `vec<dp>` (`agc::interp::dot`), `dp` mode. A sum
    /// that overflows sets OVFIND.
    Dot(Operand),
    /// `VXV`: the vector in MPAC crossed with a `vec<dp>` (`agc::interp::vxv`), `vector` mode. A
    /// component that overflows sets OVFIND.
    Vxv(Operand),
    /// `MXV`: a `mat` times the vector in MPAC (`agc::interp::mxv`), `vector` mode; `VXM`: the
    /// vector times it, the `mat`'s transpose times the vector (`agc::interp::vxm`). A
    /// component's dot product that overflows sets OVFIND.
    Mxv(Operand),
    Vxm(Operand),
    /// `VAD`, `VSU`: the vector in MPAC plus or minus a `vec<dp>` (`agc::interp::vad`), `vector`
    /// mode. A component that overflows sets OVFIND, and is left wrapped.
    Vad(Operand),
    Vsu(Operand),
    /// `VXSC`: the vector in MPAC times a `dp` (`agc::interp::vxsc`), each component rounded.
    Vxsc(Operand),
    /// `ABVAL`: the length of the vector in MPAC (`agc::interp::abval`), `dp` mode. It takes no
    /// operand. A sum of squares that overflows sets OVFIND.
    Abval,
    /// `UNIT`: the unit vector of the vector in MPAC (`agc::interp::unit`), vector mode. It takes
    /// no operand. A sum of squares that overflows, or a root too small, sets OVFIND.
    Unit,
    /// `RTB`: a basic routine of the program's, which returns to the next op. Only `VAGREE`,
    /// which makes the words of each of MPAC's three `dp`s agree in sign.
    Rtb(Operand),
    /// `STORE` in `dp` mode: MPAC's `dp` into erasable.
    Store(Operand),
    /// `STORE` in `vector` mode: MPAC's vector into erasable, dearer than a `dp`'s.
    Vstore(Operand),
}

impl Interpretive {
    /// The op's address, if it takes one.
    #[must_use]
    pub fn operand(&self) -> Option<&Operand> {
        Some(match self {
            Interpretive::Dload(x)
            | Interpretive::Dmp(x)
            | Interpretive::Ddv(x)
            | Interpretive::Vload(x)
            | Interpretive::Dot(x)
            | Interpretive::Vxv(x)
            | Interpretive::Mxv(x)
            | Interpretive::Vxm(x)
            | Interpretive::Vad(x)
            | Interpretive::Vsu(x)
            | Interpretive::Vxsc(x)
            | Interpretive::Rtb(x)
            | Interpretive::Store(x)
            | Interpretive::Vstore(x) => x,
            Interpretive::Abval | Interpretive::Unit => return None,
        })
    }

    /// How many words at its address the op reads or writes: a `dp`'s two, a vector's six, a
    /// `mat`'s eighteen. An `RTB`'s address is a routine's, which it runs rather than reads.
    #[must_use]
    pub fn words(&self) -> u8 {
        match self {
            Interpretive::Dload(_)
            | Interpretive::Dmp(_)
            | Interpretive::Ddv(_)
            | Interpretive::Vxsc(_)
            | Interpretive::Store(_) => 2,
            Interpretive::Vload(_)
            | Interpretive::Dot(_)
            | Interpretive::Vxv(_)
            | Interpretive::Vad(_)
            | Interpretive::Vsu(_)
            | Interpretive::Vstore(_) => 6,
            Interpretive::Mxv(_) | Interpretive::Vxm(_) => 18,
            Interpretive::Abval | Interpretive::Unit | Interpretive::Rtb(_) => 0,
        }
    }

    /// Whether the op writes its operand rather than reading it.
    #[must_use]
    pub fn stores(&self) -> bool {
        matches!(self, Interpretive::Store(_) | Interpretive::Vstore(_))
    }

    /// The op as the assembly names it.
    #[must_use]
    pub fn mnemonic(&self) -> &'static str {
        match self {
            Interpretive::Dload(_) => "DLOAD",
            Interpretive::Dmp(_) => "DMP",
            Interpretive::Ddv(_) => "DDV",
            Interpretive::Vload(_) => "VLOAD",
            Interpretive::Dot(_) => "DOT",
            Interpretive::Vxv(_) => "VXV",
            Interpretive::Mxv(_) => "MXV",
            Interpretive::Vxm(_) => "VXM",
            Interpretive::Vad(_) => "VAD",
            Interpretive::Vsu(_) => "VSU",
            Interpretive::Vxsc(_) => "VXSC",
            Interpretive::Abval => "ABVAL",
            Interpretive::Unit => "UNIT",
            Interpretive::Rtb(_) => "RTB",
            Interpretive::Store(_) | Interpretive::Vstore(_) => "STORE",
        }
    }

    /// What the op costs, in MCT, at its worst (agc::interp::cost).
    #[must_use]
    pub fn cost(&self) -> u64 {
        use agc::interp::cost;
        match self {
            Interpretive::Dload(_) => cost::DLOAD,
            Interpretive::Dmp(_) => cost::DMP,
            Interpretive::Ddv(_) => cost::DDV,
            Interpretive::Vload(_) => cost::VLOAD,
            Interpretive::Dot(_) => cost::DOT,
            Interpretive::Vxv(_) => cost::VXV,
            Interpretive::Mxv(_) => cost::MXV,
            Interpretive::Vxm(_) => cost::VXM,
            Interpretive::Vad(_) => cost::VAD,
            Interpretive::Vsu(_) => cost::VSU,
            Interpretive::Vxsc(_) => cost::VXSC,
            Interpretive::Abval => cost::ABVAL,
            Interpretive::Unit => cost::UNIT,
            Interpretive::Rtb(Operand::Runtime(agc::runtime::Symbol::Vagree)) => cost::VAGREE,
            Interpretive::Rtb(x) => unreachable!("an `RTB` to {x}, which isn't VAGREE"),
            Interpretive::Store(_) => cost::STORE,
            Interpretive::Vstore(_) => cost::VSTORE,
        }
    }
}

impl fmt::Display for Interpretive {
    fn fmt(&self, f: &mut fmt::Formatter<'_>) -> fmt::Result {
        match self.operand() {
            Some(x) => write!(f, "{} {x}", self.mnemonic()),
            None => f.write_str(self.mnemonic()),
        }
    }
}

impl Region {
    /// What the ops cost, in MCT, past the call's own (an empty region's), not counting the
    /// time other jobs run in it.
    #[must_use]
    pub fn cost(&self) -> u64 {
        self.ops.iter().map(Interpretive::cost).sum()
    }

    /// The region's words: an op-pair word for each two ops that aren't stores, a word for
    /// each store and each other op's operand, and the `EXIT`. `EXIT` is op code 0, which in a pair's
    /// right half means no op, so it takes a pair word of its own.
    #[must_use]
    pub fn words(&self) -> u32 {
        let mut words = 0;
        let mut half = false;
        for op in &self.ops {
            if op.stores() {
                words += 1;
                half = false;
            } else {
                words += u32::from(op.operand().is_some()) + u32::from(!half);
                half = !half;
            }
        }
        words + 1
    }
}

#[derive(Debug, Clone, Copy, PartialEq, Eq, Hash)]
pub enum Label {
    /// A body's first instruction.
    Entry(InstanceId),
    /// The start of a MIR block, in a body.
    Block(InstanceId, BlockId),
    /// A place inside one statement's code, such as the end of `abs`: lowering numbers them
    /// through the body.
    Local(InstanceId, u32),
    /// The save routine of the `goto` that ends a block of a state (semantics 6.1): copies the
    /// arguments into the new state's parameters, and writes the restart point of its entry in the
    /// job's resume word. Or a task's end save, at the return that ends a block of its `run`:
    /// advances or disarms its entry.
    Save(InstanceId, BlockId),
    /// The start of the checkpoint (a `goto` or `done`) that ends a block of a state, or the end
    /// of a task's `run`, before its save: what the body did since its entry is all done, and
    /// none of it saved. Nothing jumps here; restart tests stop here (the `body` point of
    /// semantics 16.6).
    Checkpoint(InstanceId, BlockId),
}

#[derive(Debug, Clone, PartialEq, Eq)]
pub enum Operand {
    None,
    Slot(SlotRef),
    Label(Label),
    Const(ConstId),
    /// A name the runtime or the program template defines: `EXIT`, `ASSRTVAL`, `AGREE`.
    Runtime(agc::runtime::Symbol),
    /// The L register, which the double-word instructions and `MP` use with A.
    L,
    /// A test word, `TESTW0` to `TESTW15`, which `$tests::set_raw` writes.
    TestWord(u8),
    /// A word in fixed memory holding the CADR of a save routine, for `CAF` before `TC SAVE`: in
    /// the pool of the bank the code is in.
    Cadr(Label),
    /// Two words in fixed memory holding a body's entry as a bank and an address in the
    /// switched window, for `DCA` before `DXCH FBANK`, a transfer to another bank: in the pool
    /// of the bank the code is in. Only banking makes it (crate::banks).
    Far(InstanceId),
    /// A job's resume word, which only a save routine writes.
    ResumeWord(Row),
    /// Word `word` of a module-level `var`: what its writer's saves have committed, which the
    /// other roots read. Only its writer's save routines write it.
    Global {
        global: GlobalId,
        word: u8,
    },
    /// Word `word` of the writer's working copy of a module-level `var`, which its code reads and
    /// writes. Each of its states' entries loads it from the `var`, so a restart drops what the
    /// body stored since. A task's is the interrupt context's: every task's `run` loads every
    /// task's copies, so a task reads none another left half-written by a restart.
    WorkingCopy {
        global: GlobalId,
        word: u8,
    },
    /// Word `word` of the requests of a kind that `context` has made since its state's entry or
    /// its task's start, a bit for each row (see [`request_bit`]). The entry clears them, the code
    /// sets bits, and the saves apply them.
    Request {
        context: Context,
        request: Requested,
        word: u8,
    },
    /// Word `word` of the due time `context` has staged for an arm of `task`, which its saves
    /// apply when the task's bit is set in its arm words.
    ArmDue {
        context: Context,
        task: TaskRow,
        word: u8,
    },
}

/// What a body's static workspace holds, and how big each part is. Layout turns it into offsets.
#[derive(Debug, Clone, PartialEq, Eq)]
pub struct Frame {
    /// A sub's return address and value. A state is never called, so has neither.
    pub header: Option<CallHeader>,
    /// The MIR slots, parameters first.
    pub slots: IndexVec<SlotId, FrameSlotInfo>,
    /// Words lowering uses within a statement, after the slots: a divisor or the difference of
    /// a comparison.
    pub scratch: u8,
}

#[derive(Debug, Clone, Copy, PartialEq, Eq)]
pub struct CallHeader {
    /// The return value's size: 0 for a sub that returns nothing.
    pub ret_words: u8,
    /// Whether a caller is in another bank, so every call is a transfer to its bank: then the
    /// return address is two words, the caller's bank and address, which `DXCH FBANK` returns
    /// to. Else it is a word, Q. Banking sets it (crate::banks).
    pub far: bool,
}

impl CallHeader {
    /// The return address's words.
    #[must_use]
    pub fn ret_address_words(self) -> u8 {
        if self.far { 2 } else { 1 }
    }
}

#[derive(Debug, Clone, PartialEq, Eq)]
pub struct FrameSlotInfo {
    pub words: u8,
    pub what: SlotUse,
}

/// What a slot is for, as the listing's comments say it.
#[derive(Debug, Clone, Copy, PartialEq, Eq)]
pub enum SlotUse {
    Param(Symbol),
    Local(Symbol),
    Temp,
}

impl Frame {
    /// The words of `slot`, if it is in this frame.
    #[must_use]
    pub fn words_of(&self, slot: FrameSlot) -> Option<u8> {
        match slot {
            FrameSlot::Mir(s) => self.slots.get(s).map(|s| s.words),
            FrameSlot::ReturnAddress => self.header.map(CallHeader::ret_address_words),
            FrameSlot::ReturnValue => self.header.map(|h| h.ret_words).filter(|&w| w > 0),
            FrameSlot::Scratch => Some(self.scratch).filter(|&w| w > 0),
        }
    }

    /// Its size in words.
    #[must_use]
    pub fn words(&self) -> u32 {
        let header = self
            .header
            .map_or(0, |h| u32::from(h.ret_address_words()) + u32::from(h.ret_words));
        header + self.slots.iter().map(|s| u32::from(s.words)).sum::<u32>() + u32::from(self.scratch)
    }
}

/// A word of a body's frame, its static workspace in erasable memory: `word` words into `slot`.
/// An instruction on two words names the first.
#[derive(Debug, Clone, Copy, PartialEq, Eq, Hash)]
pub struct SlotRef {
    pub instance: InstanceId,
    pub slot: FrameSlot,
    pub word: u8,
}

#[derive(Debug, Clone, Copy, PartialEq, Eq, Hash)]
pub enum FrameSlot {
    /// Where the body keeps Q, its caller's return address.
    ReturnAddress,
    /// Where the body leaves its result for the caller to copy.
    ReturnValue,
    Mir(SlotId),
    /// The frame's scratch words.
    Scratch,
}

impl fmt::Display for Label {
    fn fmt(&self, f: &mut fmt::Formatter<'_>) -> fmt::Result {
        match self {
            Label::Entry(body) => write!(f, "{body}"),
            Label::Block(instance, block) => write!(f, "{instance}.{block}"),
            Label::Local(instance, n) => write!(f, "{instance}.l{n}"),
            Label::Save(instance, block) => write!(f, "{instance}.{block}.save"),
            Label::Checkpoint(instance, block) => write!(f, "{instance}.{block}.checkpoint"),
        }
    }
}

impl fmt::Display for Operand {
    fn fmt(&self, f: &mut fmt::Formatter<'_>) -> fmt::Result {
        match self {
            Operand::None => Ok(()),
            Operand::Slot(SlotRef { instance, slot, word }) => {
                match slot {
                    FrameSlot::ReturnAddress => write!(f, "{instance}.ra"),
                    FrameSlot::ReturnValue => write!(f, "{instance}.rv"),
                    FrameSlot::Mir(s) => write!(f, "{instance}.{s}"),
                    FrameSlot::Scratch => write!(f, "{instance}.t"),
                }?;
                if *word > 0 {
                    write!(f, "+{word}")?;
                }
                Ok(())
            }
            Operand::Label(label) => write!(f, "{label}"),
            Operand::Const(k) => write!(f, "{k}"),
            Operand::Runtime(symbol) => write!(f, "{symbol}"),
            Operand::L => f.write_str("L"),
            Operand::TestWord(n) => write!(f, "TESTW{n}"),
            Operand::Cadr(label) => write!(f, "CADR({label})"),
            Operand::Far(instance) => write!(f, "FAR({instance})"),
            Operand::ResumeWord(row) => write!(f, "JWORD({})", row.number()),
            Operand::Global { global, word } => write!(f, "{global}+{word}"),
            Operand::WorkingCopy { global, word } => write!(f, "COPY({global})+{word}"),
            Operand::Request { context, request, word } => {
                let kind = match request {
                    Requested::Start => "STARTS",
                    Requested::Stop => "STOPS",
                    Requested::Arm => "ARMS",
                    Requested::Disarm => "DISARMS",
                    Requested::Select => "SELECT",
                };
                write!(f, "{kind}({context})+{word}")
            }
            Operand::ArmDue { context, task, word } => write!(f, "DUE({context}, {})+{word}", task.number()),
        }
    }
}

/// The requests a context makes, as the dump lists them after its job or `tasks`.
fn staging_text(staging: &Staging) -> String {
    let kinds: Vec<&str> = Requested::ALL
        .into_iter()
        .filter(|kind| kind.made(staging.requests))
        .map(|kind| match kind {
            Requested::Start => "starts",
            Requested::Stop => "stops",
            Requested::Arm => "arms",
            Requested::Disarm => "disarms",
            Requested::Select => "selects",
        })
        .collect();
    match kinds.split_last() {
        None => String::new(),
        Some((last, [])) => format!(", {last}"),
        Some((last, rest)) => format!(", {} and {last}", rest.join(", ")),
    }
}

/// A constant's words as the dump shows them: a word as a signed number, a pair as two.
pub(crate) fn words_text(words: Words) -> String {
    let word = |w: Word| {
        if w.is_negative_zero() {
            "-0".to_string()
        } else {
            w.as_i16().to_string()
        }
    };
    match words {
        Words::Single(w) => word(w),
        Words::Double(d) => format!("{}, {}", word(d.hi), word(d.lo)),
    }
}

impl Lir {
    /// The stable text form behind `--dump=lir`, with each body's cost in MCT.
    #[must_use]
    pub fn dump(&self, interner: &Interner) -> String {
        let mut out = String::new();
        let items = |out: &mut String, items: &[Item]| {
            for item in items {
                match item {
                    Item::Label(label) => {
                        let _ = writeln!(out, "  {label}:");
                    }
                    Item::Insn { op, operand, .. } => {
                        let extend = if op.is_extended() { "EXTEND " } else { "" };
                        match operand {
                            Operand::None => writeln!(out, "    {extend}{op}"),
                            _ => writeln!(out, "    {extend}{op} {operand}"),
                        }
                        .ok();
                    }
                    Item::Data(word) => {
                        let _ = writeln!(out, "    OCT {:05o}", word.bits());
                    }
                    Item::Cadr(routine) => {
                        let _ = writeln!(out, "    CADR {routine}");
                    }
                    Item::Interp(region) => {
                        for op in &region.ops {
                            let _ = writeln!(out, "      {op}");
                        }
                        let _ = writeln!(out, "      EXIT");
                    }
                    Item::Fits => {
                        let _ = writeln!(out, "    ; fits");
                    }
                }
            }
        };
        for (id, body) in self.instances.iter_enumerated() {
            let whose = if body.context == Context::Job(Row::MAIN) {
                String::new()
            } else {
                format!(", {}", body.context)
            };
            let _ = writeln!(
                out,
                "{id}: {} {}  // {}{whose}, frame: {} words, every instruction once: {} MCT",
                body.kind.keyword(),
                interner.get(body.name),
                body.body,
                body.frame.words(),
                cost(&body.items)
            );
            items(&mut out, &body.items);
            for l in &body.loops {
                let _ = writeln!(out, "  loop {}: {} back edges", l.head, l.back_edges);
            }
        }
        out.push_str("jobs:\n");
        for job in &self.jobs {
            let on_error = match job.on_error {
                hir::OnError::Abort => String::new(),
                other => format!(", on_error {}", other.name()),
            };
            let _ = writeln!(
                out,
                "  {} {}, priority {}{on_error}{}:",
                job.row,
                interner.get(job.name),
                job.priority,
                staging_text(&job.staging)
            );
            for (point, label) in job.resume.iter() {
                let _ = writeln!(out, "    {} -> {label}", point.number());
            }
        }
        if !self.tasks.is_empty() {
            let _ = writeln!(out, "tasks{}:", staging_text(&self.interrupt));
        }
        for task in &self.tasks {
            let every = match task.every {
                Some(cs) => format!("every {cs} cs"),
                None => "one-shot".to_string(),
            };
            let on_error = match task.on_error {
                hir::OnError::Abort => String::new(),
                other => format!(", on_error {}", other.name()),
            };
            let _ = writeln!(
                out,
                "  {} {}, {every}{on_error}: {}",
                task.row,
                interner.get(task.name),
                task.run
            );
        }
        if !self.globals.is_empty() {
            out.push_str("globals:\n");
        }
        for (g, global) in self.globals.iter_enumerated() {
            let writer = if global.writers.is_empty() {
                String::new()
            } else {
                let names: Vec<String> = global.writers.iter().map(ToString::to_string).collect();
                let copy = if global.copy { "" } else { ", no copy" };
                format!(", written by {}{copy}", names.join(", "))
            };
            let init = if global.pad.is_some() {
                "pad".to_string()
            } else {
                global.init.iter().map(ToString::to_string).collect::<Vec<_>>().join(" ")
            };
            let _ = writeln!(
                out,
                "  {g} {}: {} words = {init}{writer}",
                interner.get(global.name),
                global.words
            );
        }
        out.push_str("consts:\n");
        for (k, value) in self.consts.iter_enumerated() {
            let _ = writeln!(out, "  {k} = {}", words_text(*value));
        }
        out
    }

    /// Checks the invariants layout and emit rely on, and returns every one that's broken. A
    /// failure is a compiler bug.
    #[must_use]
    pub fn verify(&self) -> Vec<VerifyError> {
        let mut errors = Vec::new();
        let program_wide = |what: String| VerifyError::new(Where::Lir(None), what);
        if self.jobs.first().is_none_or(|job| job.row != Row::MAIN) {
            errors.push(program_wide("the first job isn't MAIN's row".to_string()));
        }
        if self.jobs.get(1).is_none_or(|job| job.row != Row::DSKY) {
            errors.push(program_wide("the second job isn't DSKY's row".to_string()));
        }
        for (job, row) in self.jobs.iter().zip(1..) {
            if job.row != Row(row) {
                errors.push(program_wide(format!("{} is in the job table's row {row}", job.row)));
            }
        }
        for (g, global) in self.globals.iter_enumerated() {
            let words = global.init.iter().map(|&k| match self.consts.get(k) {
                Some(Words::Single(_)) => Some(1),
                Some(Words::Double(_)) => Some(2),
                None => None,
            });
            let fits = words.sum::<Option<u8>>() == Some(global.words);
            if global.pad.is_some() && !global.init.is_empty() {
                errors.push(program_wide(format!("{g} is a pad var with a first value")));
            } else if global.pad.is_none() && !fits {
                errors.push(program_wide(format!("{g}'s first value isn't a constant of its words")));
            }
            let exists = |writer: Writer| match writer {
                Writer::Job(row) => self.jobs.iter().any(|job| job.row == row),
                Writer::Task(row) => self.tasks.iter().any(|task| task.row == row),
            };
            if !global.writers.iter().all(|&w| exists(w)) {
                errors.push(program_wide(format!("{g}'s writer isn't a job or a task")));
            }
            // They share one working copy: all jobs, or all tasks (E0905).
            if global
                .writers
                .iter()
                .any(|w| matches!(w, Writer::Task(_)) != matches!(global.writers[0], Writer::Task(_)))
            {
                errors.push(program_wide(format!("{g} is written by both jobs and tasks")));
            }
            // A job reads a task's `var` with one `DCA` (E0919).
            if matches!(global.writers.first(), Some(Writer::Task(_))) && global.words > 2 {
                errors.push(program_wide(format!("{g} is a task's, and {} words", global.words)));
            }
        }
        for (task, row) in self.tasks.iter().zip(1..) {
            if task.row != TaskRow(row) {
                errors.push(program_wide(format!("{} is in the task table's row {row}", task.row)));
            }
            let runs = self
                .instances
                .get(task.run)
                .is_some_and(|b| b.kind == BodyKind::Run && b.context == Context::Interrupt);
            if !runs {
                errors.push(program_wide(format!(
                    "{} runs {}, which isn't a `run` in the interrupt context",
                    task.row, task.run
                )));
            }
            if task.on_error == hir::OnError::Restart {
                errors.push(program_wide(format!("{}'s on_error is Restart", task.row)));
            }
        }
        if self.tasks.is_empty() && (self.interrupt.requests.any() || !self.interrupt.arms.is_empty()) {
            errors.push(program_wide("a program with no tasks stages interrupt requests".to_string()));
        }
        for staging in self.jobs.iter().map(|job| &job.staging).chain([&self.interrupt]) {
            if !staging.requests.arm && !staging.arms.is_empty() {
                errors.push(program_wide("due times staged by a context that doesn't arm".to_string()));
            }
        }
        // Each label is defined once, in the body it belongs to.
        let mut defined = HashSet::new();
        for (whose, body) in self.instances.iter_enumerated() {
            for item in &body.items {
                let &Item::Label(label) = item else { continue };
                let fail = |what: String| VerifyError::new(Where::Lir(Some(whose)), what);
                let (Label::Entry(owner)
                | Label::Block(owner, _)
                | Label::Local(owner, _)
                | Label::Save(owner, _)
                | Label::Checkpoint(owner, _)) = label;
                if owner != whose {
                    errors.push(fail(format!("defines {label}, which isn't its own")));
                }
                if !defined.insert(label) {
                    errors.push(fail(format!("{label} is defined twice")));
                }
                if matches!(label, Label::Checkpoint(..) | Label::Save(..))
                    && !matches!(body.kind, BodyKind::State | BodyKind::Run)
                {
                    errors.push(fail(format!(
                        "defines {label}, but only a state and a task's `run` have checkpoints and save routines"
                    )));
                }
            }
        }
        let runs_in = self.runs_in();
        for (whose, body) in self.instances.iter_enumerated() {
            let items = &body.items[..];
            for (i, item) in items.iter().enumerate() {
                let fail = |what: String| VerifyError::new(Where::Lir(Some(whose)), what);
                match item {
                    Item::Label(_) => {}
                    // The interpreter runs in a job's work area, never in an interrupt; it reads a
                    // `dp` by its address, so from a slot or the pool, and stores only to a slot.
                    Item::Interp(region) => {
                        if body.context == Context::Interrupt {
                            errors.push(fail("interpretive code in the interrupt context".to_string()));
                        }
                        if !matches!(
                            i.checked_sub(1).map(|p| &items[p]),
                            Some(Item::Insn {
                                op: Op::Tc,
                                operand: Operand::Runtime(agc::runtime::Symbol::Intpret),
                                ..
                            })
                        ) {
                            errors.push(fail("interpretive code not after `TC INTPRET`".to_string()));
                        }
                        for op in &region.ops {
                            let fits = match op.operand() {
                                None => true,
                                Some(Operand::Slot(at)) => at.instance == whose,
                                Some(Operand::Const(_)) => !op.stores(),
                                Some(Operand::Runtime(agc::runtime::Symbol::Vagree)) => {
                                    matches!(op, Interpretive::Rtb(_))
                                }
                                _ => false,
                            };
                            if !fits {
                                errors.push(fail(format!("`{op}`, an operand the interpreter can't take")));
                            }
                        }
                    }
                    Item::Fits => {
                        if !matches!(items.get(i + 1), Some(Item::Insn { op: Op::Ts, .. })) {
                            errors.push(fail("a claim that a sum fits, not before a `TS`".to_string()));
                        }
                    }
                    Item::Data(_) => {
                        // Data is only the word after a call that reads it and returns past it.
                        let after_call = i.checked_sub(1).and_then(|p| items.get(p)).is_some_and(|prev| {
                            use agc::runtime::Symbol;
                            matches!(
                                prev,
                                Item::Insn {
                                    op: Op::Tc,
                                    operand: Operand::Runtime(
                                        Symbol::Chkfail
                                            | Symbol::Alarm
                                            | Symbol::Save
                                            | Symbol::Ownword
                                            | Symbol::Abtstage
                                            | Symbol::Bailout
                                            | Symbol::Jobstart
                                            | Symbol::Jobstop
                                            | Symbol::Taskarm
                                            | Symbol::Taskdsrm,
                                    ),
                                    ..
                                }
                            )
                        });
                        if !after_call {
                            errors.push(fail(
                                "data that doesn't follow a call that reads it, such as `TC CHKFAIL` or `TC SAVE`".to_string(),
                            ));
                        }
                    }
                    Item::Cadr(label) => {
                        // A table's word: after its label or another, only the CADR of a save
                        // routine the body has.
                        if !matches!(label, Label::Save(..)) || !items.contains(&Item::Label(*label)) {
                            errors.push(fail(format!("a table word of {label}, which isn't one of its save routines")));
                        }
                        if !matches!(i.checked_sub(1).map(|p| &items[p]), Some(Item::Label(_) | Item::Cadr(_))) {
                            errors.push(fail("a table word that isn't in a table".to_string()));
                        }
                    }
                    Item::Insn { op, operand, .. } => {
                        if !self.fits(*op, operand, &defined) {
                            errors.push(fail(format!("`{op} {operand}` is malformed")));
                        }
                        if *operand == Operand::Runtime(agc::runtime::Symbol::Intpret)
                            && (*op != Op::Tc || !matches!(items.get(i + 1), Some(Item::Interp(_))))
                        {
                            errors.push(fail(format!("`{op} {operand}` without interpretive code after it")));
                        }
                        // A context's code sets and applies only its own requests.
                        if let Operand::Request { context, .. } | Operand::ArmDue { context, .. } = operand
                            && *context != body.context
                        {
                            errors.push(fail(format!("`{op} {operand}`, another context's requests")));
                        }
                        // A `var` changes only at its writer's saves, from the working copy only
                        // its writers' contexts have: for a shared sub, every job that calls it.
                        let writes = |g: &GlobalId| {
                            self.globals.get(*g).is_some_and(|g| {
                                !runs_in[whose].is_empty()
                                    && runs_in[whose].iter().all(|&c| g.writers.iter().any(|w| w.context() == c))
                            })
                        };
                        if let Operand::WorkingCopy { global, .. } = operand
                            && !writes(global)
                        {
                            errors.push(fail(format!("`{op} {operand}`, another context's working copy")));
                        }
                        if let Operand::Global { global, .. } = operand
                            && op.writes_operand()
                            && (!writes(global) || !(in_save(&items[..i]) || self.stores_in_place))
                        {
                            errors.push(fail(format!(
                                "`{op} {operand}`, but only its writer's save routines write a `var`"
                            )));
                        }
                        if let Operand::Cadr(label) = operand
                            && !matches!(label, Label::Save(..))
                        {
                            errors.push(fail(format!("the CADR of {label}, which isn't a save routine")));
                        }
                        // An exit's dispatch, `INDEX site`, `CAF table`, `TC SAVE`, is the only
                        // `INDEX` and the only `CAF` of a label, and the label is a table.
                        let caf_table = |item: Option<&Item>| match item {
                            Some(Item::Insn {
                                op: Op::Caf,
                                operand: Operand::Label(table),
                                ..
                            }) => {
                                let at = items.iter().position(|item| *item == Item::Label(*table));
                                at.is_some_and(|at| matches!(items.get(at + 1), Some(Item::Cadr(_))))
                            }
                            _ => false,
                        };
                        let dispatch = match (op, operand) {
                            (Op::Index, _) => Some(caf_table(items.get(i + 1))),
                            (Op::Caf, Operand::Label(_)) => Some(
                                matches!(i.checked_sub(1).map(|p| &items[p]), Some(Item::Insn { op: Op::Index, .. }))
                                    && matches!(
                                        items.get(i + 1),
                                        Some(Item::Insn {
                                            op: Op::Tc,
                                            operand: Operand::Runtime(agc::runtime::Symbol::Save),
                                            ..
                                        })
                                    )
                                    && caf_table(Some(item)),
                            ),
                            _ => None,
                        };
                        if dispatch == Some(false) {
                            errors.push(fail(format!(
                                "`{op} {operand}` outside an exit's dispatch: `INDEX`, `CAF` of its table, `TC SAVE`"
                            )));
                        }
                        // A restart resumes a job at the point its word holds, so the word
                        // changes only in a save, which the restart path finishes (docs/runtime.md,
                        // the scheduler).
                        if matches!(operand, Operand::ResumeWord(_)) && (*op != Op::Ts || !in_save(&items[..i])) {
                            errors.push(fail(format!(
                                "`{op} {operand}`, but only a save routine's `TS` touches a resume word"
                            )));
                        }
                    }
                }
            }
        }
        for job in &self.jobs {
            for (point, label) in job.resume.iter() {
                let enters = match label {
                    Label::Entry(i) => self.instances.get(i).is_some_and(|b| b.kind == BodyKind::State),
                    _ => false,
                };
                if !enters || !defined.contains(&label) {
                    errors.push(program_wide(format!(
                        "{}'s point {} resumes at {label}, which isn't a state",
                        job.row,
                        point.number()
                    )));
                }
            }
        }
        for (id, body) in self.instances.iter_enumerated() {
            let fail = |what: &str| VerifyError::new(Where::Lir(Some(id)), what);
            // Only a sub has a return address and value: a state is never called.
            if body.frame.header.is_some() != (body.kind == BodyKind::Sub) {
                errors.push(fail("only a sub's frame has a call header"));
            }
            let runs_in = match body.kind {
                BodyKind::State => matches!(body.context, Context::Job(_)),
                BodyKind::Run => body.context == Context::Interrupt,
                BodyKind::Sub => true,
            };
            if !runs_in {
                errors.push(fail("a state runs in a job, a task's `run` in the interrupt context"));
            }
            if body.context == Context::Shared {
                if body.kind != BodyKind::Sub {
                    errors.push(fail("only a sub has a shared copy"));
                }
                // Its code is every caller's: it names no context's own words and calls only
                // other shared copies.
                let own = |at: InstanceId| self.instances.get(at).is_some_and(|b| b.context == Context::Shared);
                for item in &body.items {
                    if let Item::Insn {
                        operand: Operand::Slot(at),
                        ..
                    } = item
                        && !own(at.instance)
                    {
                        errors.push(fail(&format!(
                            "a shared sub names {}, a context's own word",
                            Operand::Slot(*at)
                        )));
                    }
                }
                if self.calls(id).into_iter().any(|callee| !own(callee)) {
                    errors.push(fail("a shared sub calls a context's own copy of a sub"));
                }
            }
            use agc::runtime::Symbol;
            // Interrupt code never yields (semantics 8.2): T3RUPT can't be left for a job.
            let yields = body.items.iter().any(|item| {
                matches!(item, Item::Insn { operand: Operand::Runtime(s), .. }
                    if matches!(s, Symbol::Chang1 | Symbol::Newjob | Symbol::Sleepjob | Symbol::Jobsleep | Symbol::Endofjob | Symbol::Intpret))
            });
            if body.context == Context::Interrupt && yields {
                errors.push(fail(
                    "interrupt code yields: it reads `NEWJOB` or goes to `CHANG1`, `SLEEPJOB`, `JOBSLEEP`, `ENDOFJOB` or `INTPRET`",
                ));
            }
            // A shared sub holds its words only during a call: a yield would let another job in.
            // `ENDOFJOB` isn't one: the job that called it never comes back to them (a trap's end
            // under `--verify-analyses`, lower.rs `end_root`).
            let lets_another_in = body.items.iter().any(|item| {
                matches!(item, Item::Insn { operand: Operand::Runtime(s), .. }
                    if matches!(s, Symbol::Chang1 | Symbol::Newjob | Symbol::Sleepjob | Symbol::Jobsleep | Symbol::Intpret))
            });
            if body.context == Context::Shared && lets_another_in {
                errors.push(fail("a shared sub yields"));
            }
            for l in &body.loops {
                let heads = body.items.iter().filter(|item| **item == Item::Label(l.head)).count();
                if !matches!(l.head, Label::Block(of, _) if of == id) || heads != 1 {
                    errors.push(fail("a loop's head isn't one of its block labels"));
                }
            }
            if body.items.first() != Some(&Item::Label(Label::Entry(id))) {
                errors.push(fail("doesn't start with its entry label"));
            }
            // The next body follows in memory, so running off the end would run into it. `BAILOUT`
            // doesn't return past its code.
            let mut code = body.items.iter().rev().filter(|item| !matches!(item, Item::Label(_)));
            let ends = match (code.next(), code.next()) {
                (Some(Item::Insn { op, operand, .. }), _) => leaves(*op, operand),
                (Some(Item::Data(_)), Some(Item::Insn { op, operand, .. })) => {
                    *op == Op::Tc && *operand == Operand::Runtime(agc::runtime::Symbol::Bailout)
                }
                _ => false,
            };
            if !ends {
                errors.push(fail("can run off its end"));
            }
        }
        errors
    }

    /// Whether `operand` is the kind `op` takes, names something that exists, and has as many
    /// words there as `op` reads or writes.
    fn fits(&self, op: Op, operand: &Operand, defined: &HashSet<Label>) -> bool {
        let words: u8 = if op.is_double() { 2 } else { 1 };
        match (op.operand(), operand) {
            (OperandKind::None, Operand::None) => true,
            (OperandKind::Code, Operand::Runtime(s)) => s.kind() == SymbolKind::Code,
            (OperandKind::Erasable | OperandKind::Memory, Operand::Runtime(s)) => s.kind() == SymbolKind::Erasable,
            (OperandKind::Erasable | OperandKind::Memory, Operand::L) => words == 1,
            (OperandKind::Erasable | OperandKind::Memory, Operand::TestWord(n)) => n + words <= TEST_WORDS,
            (OperandKind::Erasable | OperandKind::Memory, Operand::ResumeWord(row)) => {
                words == 1 && self.jobs.iter().any(|job| job.row == *row)
            }
            (OperandKind::Erasable | OperandKind::Memory, Operand::Global { global, word }) => {
                self.globals.get(*global).is_some_and(|g| word + words <= g.words)
            }
            (OperandKind::Erasable | OperandKind::Memory, Operand::WorkingCopy { global, word }) => {
                self.globals.get(*global).is_some_and(|g| g.copy && word + words <= g.words)
            }
            (OperandKind::Erasable | OperandKind::Memory, Operand::Request { context, request, word }) => {
                words == 1
                    && *word < self.request_words(*request)
                    && self.staging(*context).is_some_and(|s| request.made(s.requests))
            }
            (OperandKind::Erasable | OperandKind::Memory, Operand::ArmDue { context, task, word }) => {
                word + words <= 2 && self.staging(*context).is_some_and(|s| s.arms.contains(task))
            }
            (OperandKind::Erasable | OperandKind::Memory, Operand::Slot(SlotRef { instance, slot, word })) => self
                .instances
                .get(*instance)
                .and_then(|b| b.frame.words_of(*slot))
                .is_some_and(|has| word + words <= has),
            (OperandKind::Fixed | OperandKind::Memory, Operand::Const(k)) => self.consts.get(*k).is_some_and(|w| match w {
                Words::Single(_) => words == 1,
                Words::Double(_) => words == 2,
            }),
            (OperandKind::Code, Operand::Label(label)) => defined.contains(label),
            (OperandKind::Fixed, Operand::Cadr(label) | Operand::Label(label)) => defined.contains(label),
            (OperandKind::Fixed | OperandKind::Memory, Operand::Far(instance)) => {
                words == 2 && defined.contains(&Label::Entry(*instance))
            }
            _ => false,
        }
    }
}

/// Whether `op operand` leaves the code that runs into it: a jump, a return, or a transfer to
/// another bank.
#[must_use]
pub fn leaves(op: Op, operand: &Operand) -> bool {
    matches!(op, Op::Tcf | Op::Return) || (op == Op::Dxch && *operand == Operand::Runtime(agc::runtime::Symbol::Fbank))
}

/// Whether the code before `items`'s end is a save routine: its last label is one, and nothing
/// has left it since.
fn in_save(items: &[Item]) -> bool {
    for item in items.iter().rev() {
        match item {
            Item::Label(label) => return matches!(label, Label::Save(..)),
            Item::Insn { op, operand, .. } if leaves(*op, operand) => return false,
            Item::Insn { .. } | Item::Data(_) | Item::Cadr(_) | Item::Interp(_) | Item::Fits => {}
        }
    }
    false
}

/// The cycles to run each instruction of `items` once, in MCT. For straight-line code that's
/// what running it costs.
#[must_use]
pub fn cost(items: &[Item]) -> u32 {
    items
        .iter()
        .map(|item| match item {
            Item::Insn { op, .. } => op.cost(),
            Item::Interp(_) | Item::Label(_) | Item::Data(_) | Item::Cadr(_) | Item::Fits => 0,
        })
        .sum()
}

#[cfg(test)]
mod tests {
    use super::*;

    fn points(n: usize) -> Vec<Label> {
        vec![Label::Entry(InstanceId::new(0)); n]
    }

    #[test]
    fn the_last_point_fills_a_bank() {
        let table = ResumeTable::new(points(511)).unwrap();
        let numbers: Vec<u16> = table.iter().map(|(point, _)| point.number()).collect();
        assert_eq!(numbers.first(), Some(&1));
        assert_eq!(numbers.last(), Some(&511));
        assert!(numbers.windows(2).all(|w| w[1] == w[0] + 1));
        assert_eq!(table.count(), 511);
        // Two words a point: all of bank 37, the smallest.
        assert_eq!(2 * u32::from(table.count()), agc::runtime::bank_words(0o37));
    }

    #[test]
    fn a_point_past_a_bank_is_refused() {
        let err = ResumeTable::new(points(512)).unwrap_err();
        assert_eq!(err, TooManyPoints { points: 512 });
    }
}
