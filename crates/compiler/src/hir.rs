//! HIR: the source with meaning attached. Names are resolved to ids, every expression has a type,
//! literals are values and arguments are matched to parameters. It is still shaped like the
//! source: nested expressions, statements in nested blocks. `resolve` builds it from the AST, with
//! the types left `UNKNOWN`, and `typeck` fills them in.

use std::{cmp::Ordering, fmt::Write};

pub use agc::runtime::TestEnd;
use agc::{
    Op,
    arith::{self, Fixed, Precision, Scale},
};
use syntax::{
    ErrorReported, FileId, Span, define_id,
    index::{Idx, IndexVec},
};

use crate::{
    TEST_WORDS,
    alarm::AlarmCode,
    effect::Effect,
    literal::Literal,
    symbol::{Interner, Symbol},
    types::{Component, EnumId, FieldIdx, Num, RecordId, Ty, TyId, Types, VariantIdx},
    verify::{VerifyError, Where},
};

define_id!(pub struct ModuleId, "mod");
define_id!(pub struct FnId, "fn");
define_id!(pub struct LocalId, "l");
define_id!(pub struct ParamIdx, "p");
define_id!(pub struct ConstDefId, "const");
define_id!(pub struct JobId, "job");
define_id!(pub struct TaskId, "task");
define_id!(pub struct ProgramId, "program");
define_id!(pub struct GlobalId, "global");
define_id!(pub struct ExitIdx, "exit");
define_id!(pub struct SiteIdx, "site");

impl ModuleId {
    /// The entry file's module, always the first.
    pub const ENTRY: ModuleId = ModuleId(0);
}

/// The whole program: the entry file's functions, then the standard library's.
pub struct Hir {
    /// The entry file's module at `ModuleId::ENTRY`, then the standard library's.
    pub modules: IndexVec<ModuleId, Module>,
    pub fns: IndexVec<FnId, Function>,
    /// Each `const` item, after any it names: `typeck` checks them in order.
    pub consts: IndexVec<ConstDefId, ConstDef>,
    /// Each module-level `var`, in the order they're declared.
    pub globals: IndexVec<GlobalId, Global>,
    /// Every `job`, `<stdlib>`'s `MAIN` among them.
    pub jobs: IndexVec<JobId, Job>,
    /// `MAIN`, the job a fresh start starts, whose `start` goes to the entry module's `main`.
    pub main: JobId,
    /// `DSKY`, pinball's job, which KEYRUPT1 and T4RUPT start by its fixed row (proposal dsky, 5).
    pub dsky: JobId,
    /// Every `task`.
    pub tasks: IndexVec<TaskId, Task>,
    /// Every `program`, `<stdlib>`'s `P00` among them.
    pub programs: IndexVec<ProgramId, Program>,
    /// `P00`, the idle program a fresh start selects, and every program's `abort` by default.
    pub idle: ProgramId,
    /// The words the program puts on the runtime's downlist (`downlist { … }`), in slot order.
    pub downlist: Vec<Downlisted>,
}

/// One run of the downlist's slots, or one word of a slot, that a `downlist` block fills:
/// `RN: nav.r`, `CDUXD: dap.x`.
#[derive(Debug, Clone, PartialEq, Eq)]
pub struct Downlisted {
    /// The run's first slot, from 1, and what of it it fills: `extern downlist`'s.
    pub slot: u32,
    pub fill: crate::interface::Fill,
    /// The `var` whose words fill it, from word `offset` of it: its field's.
    pub global: GlobalId,
    pub offset: u32,
    pub span: Span,
}

/// The block a function is in: a job's or a task's. Nothing outside the block can name it.
#[derive(Debug, Clone, Copy, PartialEq, Eq, Hash, PartialOrd, Ord)]
pub enum Owner {
    Job(JobId),
    Task(TaskId),
}

/// `job NAME(priority: p, on_error: e) { … }`: a singleton whose code starts at its block's
/// `state start ()`. Its states and subs are functions with it as their `owner`. `resolve`
/// allows a literal, a `const`, minus either, or an enum's variant as a header value; `typeck`
/// checks each against its field's type and folds it to a value.
pub struct Job {
    pub name: Symbol,
    pub module: ModuleId,
    pub start: FnId,
    /// An `int in 1 .. 31`, higher first.
    pub priority: HeaderValue,
    /// An `OnError`; `Abort` when the header leaves it out.
    pub on_error: Option<HeaderValue>,
    /// A `time in 1cs .. 1_296_000s`: the least time between two of its releases, where the
    /// compiler can't work it out.
    pub period: Option<HeaderValue>,
    /// A `time in 1cs .. 1_296_000s`: each release's activation finishes within it.
    pub deadline: Option<HeaderValue>,
    pub span: Span,
}

/// A value in a job's, a task's or a program's header, and its field's type.
pub struct HeaderValue {
    pub ty: TyId,
    pub value: Expr,
}

/// A field of a job, a task or a program that its header gives a value for.
#[derive(Debug, Clone, Copy, PartialEq, Eq)]
pub enum Field {
    Priority,
    OnError,
    Every,
    Number,
    Abort,
    Period,
    Deadline,
    LoadLimit,
    Background,
    Timer,
}

impl Field {
    /// A job's fields.
    pub const JOB: [Field; 4] = [Field::Priority, Field::OnError, Field::Period, Field::Deadline];
    /// A task's fields.
    pub const TASK: [Field; 3] = [Field::Every, Field::OnError, Field::Timer];
    /// A program's fields.
    pub const PROGRAM: [Field; 4] = [Field::Number, Field::Abort, Field::LoadLimit, Field::Background];
    /// Every field, each at its index.
    pub const ALL: [Field; 10] = [
        Field::Priority,
        Field::OnError,
        Field::Every,
        Field::Number,
        Field::Abort,
        Field::Period,
        Field::Deadline,
        Field::LoadLimit,
        Field::Background,
        Field::Timer,
    ];

    /// Its name, as a header writes it.
    #[must_use]
    pub const fn name(self) -> &'static str {
        match self {
            Field::Priority => "priority",
            Field::OnError => "on_error",
            Field::Every => "every",
            Field::Number => "number",
            Field::Abort => "abort",
            Field::Period => "period",
            Field::Deadline => "deadline",
            Field::LoadLimit => "load_limit",
            Field::Background => "background",
            Field::Timer => "timer",
        }
    }
}

/// `program NAME(number: n, abort: P) { J, T }`: a set of jobs and tasks that run together, one
/// program selected at a time (proposal jobs-and-scheduler, 2.2 and 3.2). A select stops what
/// some program lists and the new one doesn't, then starts the new one's jobs and arms its
/// periodic tasks; an abort selects the selected program's `abort`.
pub struct Program {
    pub name: Symbol,
    pub module: ModuleId,
    /// An `int in 0 .. 99`, unique among the programs: what PROG shows, in `MODREG`.
    pub number: HeaderValue,
    /// The program an abort in this one selects: `P00` when the header leaves it out.
    pub abort: ProgramId,
    /// An `int in 1 .. 100`: the most of the CPU, in percent, its load may be. 100 when the header
    /// leaves it out.
    pub load_limit: Option<HeaderValue>,
    /// An `int in 0 .. 99`: the load, in percent, that the compiler can't see. 0 when the header
    /// leaves it out.
    pub background: Option<HeaderValue>,
    /// What its block lists, each once.
    pub jobs: Vec<JobId>,
    pub tasks: Vec<TaskId>,
    pub span: Span,
}

impl Program {
    /// The numbers a program may have: two digits of the DSKY's PROG.
    pub const NUMBERS: std::ops::RangeInclusive<i32> = 0..=99;
    /// The load limits a program may declare, in percent.
    pub const LOAD_LIMITS: std::ops::RangeInclusive<i32> = 1..=100;
    /// The background loads a program may declare, in percent.
    pub const BACKGROUNDS: std::ops::RangeInclusive<i32> = 0..=99;
    /// How many programs there may be, `P00` among them: the runtime keeps the programs that
    /// list a root in a word, with a bit for each but `P00`.
    pub const MAX: usize = 15;

    /// Its number, once `typeck` has checked it.
    #[must_use]
    pub fn number(&self) -> u16 {
        match self.number.value.kind {
            ExprKind::Num(n) => u16::try_from(n.units()).expect("typeck checked it's 0 to 99"),
            _ => unreachable!("typeck folds a program's number to a number"),
        }
    }

    /// Its `load_limit` in percent, once `typeck` has checked it: 100 when the header leaves it out.
    #[must_use]
    pub fn load_limit(&self) -> u16 {
        self.load_limit.as_ref().map_or(100, percent)
    }

    /// Its `background` in percent, once `typeck` has checked it: 0 when the header leaves it out.
    #[must_use]
    pub fn background(&self) -> u16 {
        self.background.as_ref().map_or(0, percent)
    }
}

/// `task NAME(every: t, on_error: e, timer: Timer::T3) { … }`: code that runs at interrupt level,
/// from its block's `sub run()` to its end (proposal jobs-and-scheduler, 2.2 and 4.3). On T3, the
/// default, T3RUPT runs it when its timer entry is due: with `every` it's periodic, and each run
/// moves its entry on by `every`; without, it's one-shot, and each run disarms it. On T5, T5RUPT
/// runs it every `every` while it's armed, and its entry stays off T3's list. Its subs are
/// functions with it as their `owner`.
pub struct Task {
    pub name: Symbol,
    pub module: ModuleId,
    pub run: FnId,
    /// A `time in 1cs .. 1_296_000s`; `None` for a one-shot task.
    pub every: Option<HeaderValue>,
    /// An `OnError`, `Abort` or `Continue`; `Abort` when the header leaves it out.
    pub on_error: Option<HeaderValue>,
    /// A `Timer`; `T3` when the header leaves it out.
    pub timer: Option<HeaderValue>,
    pub span: Span,
}

impl Task {
    /// The periods a periodic task may have, in centiseconds: from T3's resolution to half the
    /// clock's wrap, so due times compare (proposal jobs-and-scheduler, 2.2).
    pub const EVERY: std::ops::RangeInclusive<i32> = 1..=129_600_000;

    /// Its period in centiseconds, once `typeck` has checked it: `None` for a one-shot task.
    #[must_use]
    pub fn every(&self) -> Option<u32> {
        let every = self.every.as_ref()?;
        match every.value.kind {
            ExprKind::Num(n) => Some(u32::try_from(n.units()).expect("typeck checked it's in `Task::EVERY`")),
            _ => unreachable!("typeck folds a task's `every` to a number"),
        }
    }

    /// What a failed check in its code does, once `typeck` has checked it: `Abort` when the
    /// header leaves it out. `resolve` has refused `Restart`.
    #[must_use]
    pub fn on_error(&self) -> OnError {
        on_error(self.on_error.as_ref())
    }

    /// What runs it: `T3` when the header leaves it out.
    #[must_use]
    pub fn timer(&self) -> Timer {
        match self.timer.as_ref().map(|t| &t.value.kind) {
            None => Timer::T3,
            Some(ExprKind::Variant { variant, .. }) => Timer::ALL[variant.index()],
            Some(_) => unreachable!("resolve allows only a variant of `Timer`"),
        }
    }
}

/// A `time` header value, in `Task::EVERY`, as `typeck` folded it.
fn centiseconds(value: &HeaderValue) -> u32 {
    match value.value.kind {
        ExprKind::Num(n) => u32::try_from(n.units()).expect("typeck checked it's in `Task::EVERY`"),
        _ => unreachable!("typeck folds a time in a header to a number"),
    }
}

/// A percentage in a program's header, as `typeck` folded it.
fn percent(value: &HeaderValue) -> u16 {
    match value.value.kind {
        ExprKind::Num(n) => u16::try_from(n.units()).expect("typeck checked it's 0 to 100"),
        _ => unreachable!("typeck folds a percentage to a number"),
    }
}

fn on_error(value: Option<&HeaderValue>) -> OnError {
    let Some(on_error) = value else {
        return OnError::Abort;
    };
    match on_error.value.kind {
        ExprKind::Variant { variant, .. } => OnError::ALL[variant.index()],
        _ => unreachable!("resolve allows only a variant of `OnError`"),
    }
}

impl Job {
    /// The priorities a job may have, higher first (proposal jobs-and-scheduler, 2.2).
    pub const PRIORITIES: std::ops::RangeInclusive<i32> = 1..=31;

    /// What a failed check in its code does, once `typeck` has checked it: `Abort` when the
    /// header leaves it out.
    #[must_use]
    pub fn on_error(&self) -> OnError {
        on_error(self.on_error.as_ref())
    }

    /// Its priority, once `typeck` has checked it.
    #[must_use]
    pub fn priority(&self) -> u16 {
        match self.priority.value.kind {
            ExprKind::Num(n) => u16::try_from(n.units()).expect("typeck checked it's 1 to 31"),
            _ => unreachable!("typeck folds a job's priority to a number"),
        }
    }

    /// Its `period` in centiseconds, once `typeck` has checked it: `None` when the header leaves it
    /// out.
    #[must_use]
    pub fn period(&self) -> Option<u32> {
        self.period.as_ref().map(centiseconds)
    }

    /// Its `deadline` in centiseconds, once `typeck` has checked it: `None` when the header leaves
    /// it out.
    #[must_use]
    pub fn deadline(&self) -> Option<u32> {
        self.deadline.as_ref().map(centiseconds)
    }
}

/// What a failed check does in a job's code (semantics 10.2): `<stdlib>/job.moon`'s `OnError`,
/// whose variants are in this order. The runtime reads it from the job's row of `JOBPOL`.
#[derive(Debug, Clone, Copy, PartialEq, Eq)]
pub enum OnError {
    /// Restart the program, counted against the job like any other restart.
    Restart,
    /// Abort, as `goto abort` does: end the root and select its program's abort program, or
    /// keep the selection if that is an abort program (docs/runtime.md, the abort path).
    Abort,
    /// Record the check's alarm and go on with its substitute value.
    Continue,
}

impl OnError {
    pub const ALL: [OnError; 3] = [OnError::Restart, OnError::Abort, OnError::Continue];

    /// Its word in `JOBPOL` or `TASKPOL`, which `CHKFAIL` dispatches on (runtime/check.agc).
    #[must_use]
    pub const fn policy(self) -> u16 {
        match self {
            OnError::Abort => 0,
            OnError::Continue => 1,
            OnError::Restart => 2,
        }
    }

    /// Its name, as the job's header writes it.
    #[must_use]
    pub const fn name(self) -> &'static str {
        match self {
            OnError::Restart => "Restart",
            OnError::Abort => "Abort",
            OnError::Continue => "Continue",
        }
    }
}

/// What runs a task (proposal jobs-and-scheduler, 2.2 and 10): `<stdlib>/job.moon`'s `Timer`,
/// whose variants are in this order.
#[derive(Debug, Clone, Copy, PartialEq, Eq)]
pub enum Timer {
    /// T3RUPT, from the timer list.
    T3,
    /// T5RUPT, every `every`: one task a program, the runtime's T5 dispatch (runtime/adapted/t5disp.agc).
    T5,
}

impl Timer {
    pub const ALL: [Timer; 2] = [Timer::T3, Timer::T5];

    /// The T5 task's longest period, in centiseconds: T5RUPT comes at least every 100 ms, as the
    /// load check's rupt-lock bound counts on (analysis/load/alarms.rs).
    pub const T5_EVERY: i32 = 10;
}

/// `const NAME: T = value;`. `resolve` allows a literal, another `const`, or minus either as the
/// value; `typeck` checks it against `ty` and puts it in place of each `ExprKind::Const`.
pub struct ConstDef {
    pub name: Symbol,
    pub ty: TyId,
    pub value: Expr,
    pub span: Span,
}

/// `var NAME: T = value;` at module level: data the jobs share, written by one (semantics 8.3).
/// Its value is what a `const`'s may be, and `typeck` folds it the same way: what a fresh start
/// puts in it.
pub struct Global {
    pub name: Symbol,
    /// The module that declares it: the entry's, or a stdlib module's.
    pub module: ModuleId,
    pub ty: TyId,
    /// Its first value, which the fresh start gives it; `None` for a `pad var`, which the ground
    /// loads and the fresh start leaves alone.
    pub value: Option<Expr>,
    pub span: Span,
}

/// One file's worth of definitions.
pub struct Module {
    pub name: ModuleName,
    pub file: FileId,
}

/// What other modules call a module.
#[derive(Debug, Clone, Copy, PartialEq, Eq)]
pub enum ModuleName {
    /// The entry file, which nothing names: its functions are named alone.
    Entry,
    /// `$tests`: its functions are `$tests::name` outside it.
    Named(Symbol),
}

#[derive(Debug, Clone, Copy, PartialEq, Eq)]
pub enum FnKind {
    State,
    Sub,
}

impl FnKind {
    #[must_use]
    pub fn keyword(self) -> &'static str {
        match self {
            FnKind::State => "state",
            FnKind::Sub => "sub",
        }
    }
}

pub struct Function {
    pub kind: FnKind,
    pub module: ModuleId,
    pub name: Symbol,
    /// How many parameters it has. They are the first locals, in declaration order.
    pub param_count: u32,
    /// What it declares: `once` for a sub written `sub f(…) once`, and repeatable otherwise. A
    /// state is repeatable: nothing calls it.
    pub effect: Effect,
    /// `Unit` for a state, or a sub that returns nothing.
    pub ret: TyId,
    /// A state's preconditions on its parameters, one for each `requires e` in its header, which
    /// must all hold: each a `bool` that reads only the parameters and calls only repeatable subs.
    /// Each `goto` into the state checks them on its arguments, before the save; a restart
    /// doesn't check them again.
    pub requires: Vec<Expr>,
    /// A state's exits, the ways it can end (`exit name(values)`): a `goto` into it says what
    /// happens on each, in `then { … }`.
    pub exits: IndexVec<ExitIdx, ExitDef>,
    /// What an arm is: `resolve` makes each arm of a `goto … then` a state of its own.
    pub arm: Option<ArmOf>,
    /// Which of the runtime library's waits it is, if it's one.
    pub wait: Option<Wait>,
    /// Its `@budget`, if it has one: the most each segment of the state, or each run of the sub,
    /// may take (E1002).
    pub budget: Option<Budget>,
    /// The block it's in, or that of the state it's an arm of. Nothing outside the block can
    /// name it.
    pub owner: Option<Owner>,
    pub locals: IndexVec<LocalId, Local>,
    pub body: Block,
    /// The function's name where it's defined.
    pub span: Span,
}

/// A `@budget(t)`: `t` in thirds of an MCT, where 1 mct is 3, 1 ms 256 and 1 cs 2560, so whole
/// `mct`, `ms`, `cs` and `s` are exact.
#[derive(Debug, Clone, Copy, PartialEq, Eq)]
pub struct Budget {
    pub thirds: u64,
    /// The annotation.
    pub span: Span,
    /// `t`, as written.
    pub value: Span,
}

/// A wait from the runtime library (proposal state-exits, section 8): a state whose one parameter
/// is a `time`, which its entry waits until, and which then takes its one exit. `resolve` adds
/// each the first time a `goto` names it, from `<stdlib>/waits.moon`.
#[derive(Debug, Clone, Copy, PartialEq, Eq, Hash)]
pub enum Wait {
    /// `goto wait(for: d)`: the `goto` gives it the due time `$clock::now() + d`, wrapped as the
    /// clock wraps, so a restart while it waits waits only for what's left.
    For,
    /// `goto wait_until(time: t)`.
    Until,
}

impl Wait {
    pub const ALL: [Wait; 2] = [Wait::For, Wait::Until];

    /// Its name, as a program writes it.
    #[must_use]
    pub const fn name(self) -> &'static str {
        match self {
            Wait::For => "wait",
            Wait::Until => "wait_until",
        }
    }

    /// The wait a program names `name`, if any.
    #[must_use]
    pub fn from_name(name: &str) -> Option<Self> {
        Self::ALL.into_iter().find(|wait| wait.name() == name)
    }
}

/// One of a state's exits: `locked(alt: Altitude)`.
pub struct ExitDef {
    pub name: Symbol,
    pub values: Vec<ExitValue>,
    pub span: Span,
}

/// A value an exit carries.
pub struct ExitValue {
    pub name: Symbol,
    pub ty: TyId,
    pub span: Span,
}

/// An arm of a `goto … then`: a state, named `caller.then.exit`, that runs once `target` takes
/// `exit`. Its parameters are the exit's values, in order; the caller's values it reads are its
/// `Captured` locals, taken at the `goto` and saved with the target.
pub struct ArmOf {
    /// The function the `goto` is in: a state, or an arm.
    pub caller: FnId,
    /// The named state the arm is written in, whose parameters `..` stands for: the caller, or
    /// the caller's home.
    pub home: FnId,
    pub target: FnId,
    pub site: SiteIdx,
    /// The `goto … then`.
    pub goto: Span,
    pub exit: ExitIdx,
    /// Each `Captured` local, with the caller's local it's a copy of.
    pub captures: Vec<(LocalId, LocalId)>,
    /// Whether it hands `home`'s exits on: it, or an arm in it, does `goto home(…)` with no
    /// `then`, so `home`'s pending return is among the values it takes.
    pub keeps_return: bool,
}

/// What a `goto` says about its target's exits.
pub enum Then {
    /// The target has no exits.
    None,
    /// The target is the state whose exits are pending here: a `goto` of a state with exits to
    /// itself, or to its home from an arm. Its return goes along unchanged.
    Pass,
    /// `then { … }`: the arm for each of the target's exits. The `goto` is the target's call
    /// site `site`, numbered from 0 through the program.
    Arms { site: SiteIdx, arms: IndexVec<ExitIdx, FnId> },
}

impl Function {
    /// The named state whose exits an `exit` here takes: this one, `me`, or an arm's home.
    pub fn home(&self, me: FnId) -> FnId {
        self.arm.as_ref().map_or(me, |arm| arm.home)
    }

    /// The parameters' locals, in declaration order.
    pub fn params(&self) -> impl ExactSizeIterator<Item = LocalId> + use<> {
        (0..self.param_count as usize).map(LocalId::new)
    }

    /// The local of parameter `i`.
    #[must_use]
    pub fn param(&self, i: ParamIdx) -> LocalId {
        debug_assert!(i.index() < self.param_count as usize);
        LocalId::new(i.index())
    }
}

#[derive(Debug, Clone, Copy, PartialEq, Eq)]
pub enum LocalKind {
    Param,
    Let,
    /// The only kind that can be assigned.
    Var,
    /// A `for` loop's counter: the loop sets it, the body only reads it.
    For,
    /// What a pattern binds, such as `v` in `Some(v) => …`: the arm only reads it.
    Bound,
    /// A caller's value an arm of a `goto … then` reads: taken at the `goto`, read-only.
    Captured,
}

pub struct Local {
    pub name: Symbol,
    /// `Unknown` for a `let` with no type, until `typeck` gives it its initialiser's.
    pub ty: TyId,
    pub kind: LocalKind,
    pub span: Span,
}

/// Statements between braces.
pub struct Block {
    pub stmts: Vec<Stmt>,
    /// The closing brace, where falling off the end of the block happens.
    pub end: Span,
}

pub struct Stmt {
    pub kind: StmtKind,
    pub span: Span,
}

/// A state the runtime provides, which every program can `goto` without declaring it (semantics
/// 6.6). Its one parameter is an alarm code.
#[derive(Debug, Clone, Copy, PartialEq, Eq, Hash)]
pub enum RuntimeState {
    /// `goto abort(alarm: code)`: the runtime's abort path, a save of its own, which records the
    /// code once, lights PROG, ends the root and selects its program's abort program, or keeps
    /// the selection if that is an abort program.
    Abort,
    /// `goto restart(alarm: code)`: `BAILOUT`, a deliberate software restart. It records the
    /// code, and the restart runs the state again from its entry.
    Restart,
}

impl RuntimeState {
    /// Its name, as a program writes it.
    #[must_use]
    pub const fn name(self) -> &'static str {
        match self {
            RuntimeState::Abort => "abort",
            RuntimeState::Restart => "restart",
        }
    }

    /// The runtime state a program names `name`, if any.
    #[must_use]
    pub fn from_name(name: &str) -> Option<Self> {
        [RuntimeState::Abort, RuntimeState::Restart]
            .into_iter()
            .find(|state| state.name() == name)
    }
}

pub enum StmtKind {
    /// `let` or `var`: the local's kind says which.
    Let {
        local: LocalId,
        init: Expr,
    },
    /// Assigns a `var`, or a field of one: `target` is a `Local` or a `Field` of a target, and has
    /// `value`'s type.
    Assign {
        target: Expr,
        value: Expr,
    },
    Expr(Expr),
    If {
        cond: Expr,
        then: Block,
        else_: Option<Block>,
    },
    /// `for local in lo..hi`, both ends included, `lo <= hi`.
    For {
        local: LocalId,
        lo: i16,
        hi: i16,
        body: Block,
    },
    /// Runs `body` while `cond` holds, at most `bound` times. If `cond` still holds after that,
    /// `else_` runs, or without one, the check fails.
    While {
        cond: Expr,
        bound: u16,
        body: Block,
        else_: Option<Block>,
    },
    /// `match` as a statement: the arm whose pattern first matches runs. An arm written as an
    /// expression is a block of that one statement.
    Match {
        scrutinee: Expr,
        arms: Vec<Arm<Block>>,
    },
    /// Only in a sub.
    Return(Option<Expr>),
    /// Only in a state.
    Done,
    /// `goto S(args)`: only in a state, and `state` is one. Every parameter is given once, as in
    /// a call; resolution gives each one `..` keeps as itself, and makes `goto wait(for: d)`'s
    /// argument the due time, `$clock::now() + d`.
    Goto {
        state: FnId,
        args: Vec<Arg>,
        /// `goto S(…) else { … }`: what runs instead when the arguments don't meet `S`'s
        /// `requires`. Only into a state with one.
        else_: Option<Block>,
        then: Then,
    },
    /// `exit name(values)`: only in a state that declares the exit. Each value is given once;
    /// an `Arg`'s `param` is the value's index.
    Exit {
        exit: ExitIdx,
        args: Vec<Arg>,
    },
    /// `goto abort(alarm: code)` or `goto restart(alarm: code)`: only in a state.
    GotoRuntime {
        state: RuntimeState,
        alarm: AlarmCode,
    },
    /// `goto $tests::pass` or `goto $tests::fail(code: n)`: only in a state. It records how the
    /// test ended for the harness, then ends the program as `done` does.
    GotoTest(TestEnd),
    /// One instruction. `effect` is what it declares, `once` unless it says `effect: repeatable`:
    /// the compiler can't tell from an instruction whether a write is absolute or incremental.
    Asm {
        op: Op,
        operand: AsmOperand,
        effect: Effect,
    },
}

pub enum AsmOperand {
    None,
    /// A symbol the runtime defines, such as `EXIT`.
    Runtime(agc::runtime::Symbol),
    Local(LocalId),
}

pub struct Expr {
    pub kind: ExprKind,
    /// `Unit` for a call to a sub that returns nothing, `Error` for `ExprKind::Error`, `Unknown`
    /// until `typeck`.
    pub ty: TyId,
    pub span: Span,
}

pub enum ExprKind {
    /// A number: a literal, possibly negated, rounded to its type.
    Num(Fixed),
    Bool(bool),
    Local(LocalId),
    /// A `const` item's value, which `typeck` puts in its place.
    Const(ConstDefId),
    /// A module-level `var`'s value, or as an assignment's target, the variable.
    Global(GlobalId),
    /// `Phase::Braking`.
    Variant {
        of: EnumId,
        variant: VariantIdx,
    },
    /// `base.f`: a field of the record `base`.
    Field {
        base: Box<Expr>,
        field: FieldIdx,
    },
    /// `base[i]`: a component of the `vec` `base`.
    Component {
        base: Box<Expr>,
        component: Component,
    },
    /// `[a, b, c]`: a `vec`, its components evaluated in order.
    Vector(Box<[Expr; 3]>),
    /// `Some(e)`: an `Option` holding `e`.
    Some(Box<Expr>),
    /// `None`: an `Option` with no value, of the type its place has.
    None,
    /// `R { f: e, … }`: every field of the record `of`, each once, in the order they're written,
    /// which is the order they're evaluated in.
    Record {
        of: RecordId,
        fields: Vec<FieldValue>,
    },
    /// `match` as a value: the value of the arm whose pattern first matches. Every arm has the
    /// expression's type.
    Match {
        scrutinee: Box<Expr>,
        arms: Vec<Arm<Expr>>,
    },
    /// Arguments in the order they're written, which is the order they're evaluated in.
    Call {
        callee: FnId,
        args: Vec<Arg>,
    },
    /// The operand and the result have the same type.
    Unary {
        op: UnOp,
        operand: Box<Expr>,
    },
    /// `+` and `-`: both sides and the result have the same number type.
    Binary {
        op: ArithOp,
        mode: ArithMode,
        lhs: Box<Expr>,
        rhs: Box<Expr>,
    },
    /// `a * b`, at least one of them an `sp`: a `dp` at the sum of their scales.
    Mul {
        lhs: Box<Expr>,
        rhs: Box<Expr>,
    },
    /// `dot(a, b)` of two `vec<dp>`s, a `dp`, or `cross(a, b)`, a `vec<dp>`: at the sum of
    /// their scales.
    VecProduct {
        op: VecProduct,
        lhs: Box<Expr>,
        rhs: Box<Expr>,
    },
    /// `a / b`, `b` an `sp`: an `sp` at the scale the context asks for (semantics 3.1).
    Div {
        lhs: Box<Expr>,
        rhs: Box<Expr>,
        guard: Guard,
    },
    /// A number converted to the expression's number type: implicitly, or by `as`.
    Convert {
        operand: Box<Expr>,
        kind: Conversion,
    },
    /// Both sides have the same type; the result is a `bool`.
    Compare {
        op: CmpOp,
        lhs: Box<Expr>,
        rhs: Box<Expr>,
    },
    /// `and` and `or` on `bool`s. The right side is only evaluated when it decides the result.
    Logic {
        op: LogicOp,
        lhs: Box<Expr>,
        rhs: Box<Expr>,
    },
    /// `$tests::set_raw(slot: n, value: e)`: stores the words of `e`, a number, in the test
    /// words from `slot` on, for the harness to read. A `Unit` expression.
    SetRaw {
        slot: u8,
        value: Box<Expr>,
    },
    /// `alarm(code)`: records the alarm `code` and goes on, whatever the error policy. A `Unit`
    /// expression.
    Alarm(AlarmCode),
    /// `$clock::now()`: the mission clock, a `time`.
    Now,
    /// A job's name used as a value: its handle, a `Job`.
    Job(JobId),
    /// A task's name used as a value: its handle, a `Task`.
    Task(TaskId),
    /// A program's name used as a value: its handle, a `Program`.
    Program(ProgramId),
    /// `$core::start(J)`, `$core::stop(J)`, `$core::disarm(T)` or `$core::select(P)`, with
    /// `target` the request's handle: the request the caller's next save applies (proposal
    /// jobs-and-scheduler, 3.2). A `Unit` expression.
    Request {
        request: Request,
        target: Box<Expr>,
    },
    /// `$core::arm(T, at: t)`, with `task` a `Task` and `at` a `time`: T's entry armed for `t` by
    /// the caller's next save, unless it's armed already. A `Unit` expression.
    Arm {
        task: Box<Expr>,
        at: Box<Expr>,
    },
    /// `check(cond, alarm: code)`: when `cond`, a `bool`, is false, fails like a compiler check
    /// with the alarm `code` (semantics 10.1). A `Unit` expression.
    Check {
        cond: Box<Expr>,
        code: AlarmCode,
    },
    /// `clamp(x, lo: a, hi: b)`: `x`, raised to `a` if it's below it, then lowered to `b` if it's
    /// above it. All three have the expression's number type. When `a > b` the result is `b`.
    Clamp {
        value: Box<Expr>,
        lo: Box<Expr>,
        hi: Box<Expr>,
    },
    /// A number literal as written. Only `resolve` makes one: `typeck` gives it a type from
    /// where it's used and makes it a `Num`.
    Literal(Literal),
    /// `operand as to`. Only `resolve` makes one: `typeck` makes it a `Convert`, or drops it
    /// when the operand already has type `to`.
    As {
        operand: Box<Expr>,
        to: TyId,
        /// `Saturate` inside `saturate(...)`; typeck gives it to the conversion, or to a division
        /// the `as` gives its type.
        guard: Guard,
    },
    /// `saturate(a * b)`: the product saturated into the type of the place it goes, as a quotient
    /// is scaled into it (semantics 3.2). Only `resolve` makes one: `typeck` makes it a saturating
    /// `Convert` to that type.
    SaturateProduct(Box<Expr>),
    /// `base.name`. Only `resolve` makes one: `typeck` finds the field in `base`'s type and makes
    /// it a `Field`.
    FieldName {
        base: Box<Expr>,
        name: Symbol,
        span: Span,
    },
    /// `base[index]`. Only `resolve` makes one: `typeck` checks that `index` is a constant
    /// component and makes it a `Component`.
    Index {
        base: Box<Expr>,
        index: Box<Expr>,
    },
    /// An expression that didn't resolve. Its error has been reported, and HIR with errors
    /// never goes on to MIR.
    Error(ErrorReported),
}

/// What a `$core::` request with only a handle asks: `$core::arm`, which has a time too, is
/// `ExprKind::Arm`.
#[derive(Debug, Clone, Copy, PartialEq, Eq, PartialOrd, Ord, Hash)]
pub enum Request {
    /// `$core::start(J)`: J begins at its `start` unless it's running.
    Start,
    /// `$core::stop(J)`: J ends, as at its `done`.
    Stop,
    /// `$core::disarm(T)`: T's entry is disarmed, so it doesn't run until it's armed again.
    Disarm,
    /// `$core::select(P)`: P becomes the selected program. What some program lists and P
    /// doesn't is stopped or disarmed, then P's jobs are started and its periodic tasks armed.
    Select,
}

impl Request {
    /// The intrinsic, as code calls it.
    #[must_use]
    pub const fn written(self) -> &'static str {
        match self {
            Request::Start => "$core::start",
            Request::Stop => "$core::stop",
            Request::Disarm => "$core::disarm",
            Request::Select => "$core::select",
        }
    }

    /// The type of its handle: a `Job`, a `Task` or a `Program`.
    #[must_use]
    pub const fn handle(self) -> TyId {
        match self {
            Request::Start | Request::Stop => TyId::JOB,
            Request::Disarm => TyId::TASK,
            Request::Select => TyId::PROGRAM,
        }
    }
}

/// How a conversion can go wrong, which decides whether it's checked.
#[derive(Debug, Clone, Copy, PartialEq, Eq)]
pub enum Conversion {
    /// To a type that holds the source's range (`Ty::holds`): it can lose low-order bits but
    /// never fails. Implicit conversions are all widening, and so is an `as` that can't fail.
    Widen,
    /// An `as` to a type that may not hold the value: guarded (semantics 2.4).
    Narrow(Guard),
}

/// `pattern => body`. Some arm matches every value of the scrutinee's type (typeck checks), and
/// each matches one an earlier arm doesn't.
pub struct Arm<B> {
    pub pattern: Pattern,
    pub body: B,
    pub span: Span,
}

#[derive(Clone, Copy)]
pub struct Pattern {
    pub kind: PatternKind,
    pub span: Span,
}

#[derive(Debug, Clone, Copy, PartialEq, Eq)]
pub enum PatternKind {
    /// `_`: anything.
    Wild,
    /// `true` or `false`, matching a `bool`.
    Bool(bool),
    /// `Phase::Braking`, matching that variant of an `enum`.
    Variant(EnumId, VariantIdx),
    /// `Some(x)`, matching an `Option` that has a value, and binding it to `x`, or to nothing for
    /// `Some(_)`.
    Some(Option<LocalId>),
    /// `None`, matching an `Option` that has no value.
    None,
}

pub struct Arg {
    /// Which of the callee's parameters it's for.
    pub param: ParamIdx,
    pub value: Expr,
}

/// One field of a record literal.
pub struct FieldValue {
    pub field: FieldIdx,
    pub value: Expr,
}

#[derive(Debug, Clone, Copy, PartialEq, Eq)]
pub enum UnOp {
    /// `-x`, on a number.
    Neg,
    /// `abs(x)`, on a number.
    Abs,
    /// `unit(v)`, on a `vec`: its direction, on the interpreter's `UNIT`.
    Unit,
    /// `transpose(m)`, on a `mat`: its columns as rows, an 18-word move.
    Transpose,
    /// `sin(x)`, on an `Angle`: `SPSIN`, an `sp<B0>`.
    Sin,
    /// `cos(x)`, on an `Angle`: `SPCOS`, an `sp<B0>`.
    Cos,
    /// `not b`, on a `bool`.
    Not,
}

/// A product of two `vec`s, on the interpreter.
#[derive(Debug, Clone, Copy, PartialEq, Eq)]
pub enum VecProduct {
    /// `dot(a, b)`: `DOT`, a `dp`.
    Dot,
    /// `cross(a, b)`: `VXV`, a `vec`.
    Cross,
    /// `m * v`, a `mat` times a `vec`: `MXV`, a `vec`.
    Mxv,
    /// `transpose(m) * v`: `VXM` on `m`, a `vec`.
    Vxm,
}

impl VecProduct {
    /// The intrinsic's name.
    #[must_use]
    pub fn name(self) -> &'static str {
        match self {
            VecProduct::Dot => "dot",
            VecProduct::Cross => "cross",
            VecProduct::Mxv => "m * v",
            VecProduct::Vxm => "transpose(m) * v",
        }
    }

    /// Whether its left operand is a `mat`.
    #[must_use]
    pub fn matrix(self) -> bool {
        matches!(self, VecProduct::Mxv | VecProduct::Vxm)
    }
}

#[derive(Debug, Clone, Copy, PartialEq, Eq)]
pub enum ArithOp {
    Add,
    Sub,
}

/// What `+` or `-` does when its result doesn't fit its type (semantics 3.2).
#[derive(Debug, Clone, Copy, PartialEq, Eq)]
pub enum ArithMode {
    /// A failed check: the overflow alarm, with the saturated value as the result.
    Checked,
    /// `saturate(a + b)`: the type's largest value of the result's sign.
    Saturate,
    /// `wrap(a + b)`: the carry out of the top bit is lost, as the hardware does.
    Wrap,
}

/// What a division or a narrowing `as` does when its result doesn't fit. `wrap` doesn't apply
/// to them.
#[derive(Debug, Clone, Copy, PartialEq, Eq)]
pub enum Guard {
    /// A failed check: its alarm, with the saturated value as the result.
    Checked,
    /// `saturate(…)`.
    Saturate,
}

impl ArithMode {
    /// The intrinsic that asks for it, or `None` for the default.
    #[must_use]
    pub fn intrinsic(self) -> Option<&'static str> {
        match self {
            ArithMode::Checked => None,
            ArithMode::Saturate => Some("saturate"),
            ArithMode::Wrap => Some("wrap"),
        }
    }

    /// The guard a result that doesn't fit gets: what the two modes besides `Wrap` share.
    #[must_use]
    pub fn guard(self) -> Option<Guard> {
        match self {
            ArithMode::Checked => Some(Guard::Checked),
            ArithMode::Saturate => Some(Guard::Saturate),
            ArithMode::Wrap => None,
        }
    }
}

impl Guard {
    /// The intrinsic that asks for it, or `None` for the default.
    #[must_use]
    pub fn intrinsic(self) -> Option<&'static str> {
        match self {
            Guard::Checked => None,
            Guard::Saturate => Some("saturate"),
        }
    }
}

#[derive(Debug, Clone, Copy, PartialEq, Eq)]
pub enum CmpOp {
    Lt,
    Le,
    Gt,
    Ge,
    Eq,
    Ne,
}

#[derive(Debug, Clone, Copy, PartialEq, Eq)]
pub enum LogicOp {
    And,
    Or,
}

impl UnOp {
    #[must_use]
    pub fn symbol(self) -> &'static str {
        match self {
            UnOp::Neg => "-",
            UnOp::Not => "not ",
            UnOp::Abs => "abs",
            UnOp::Unit => "unit",
            UnOp::Transpose => "transpose",
            UnOp::Sin => "sin",
            UnOp::Cos => "cos",
        }
    }
}

impl ArithOp {
    #[must_use]
    pub fn symbol(self) -> &'static str {
        match self {
            ArithOp::Add => "+",
            ArithOp::Sub => "-",
        }
    }
}

impl CmpOp {
    #[must_use]
    pub fn symbol(self) -> &'static str {
        match self {
            CmpOp::Lt => "<",
            CmpOp::Le => "<=",
            CmpOp::Gt => ">",
            CmpOp::Ge => ">=",
            CmpOp::Eq => "==",
            CmpOp::Ne => "!=",
        }
    }

    /// Whether it compares order, which only numbers have. `==` and `!=` work on any value.
    #[must_use]
    pub fn is_ordering(self) -> bool {
        !matches!(self, CmpOp::Eq | CmpOp::Ne)
    }

    /// The comparison that holds exactly when this one doesn't.
    #[must_use]
    pub fn negated(self) -> CmpOp {
        match self {
            CmpOp::Lt => CmpOp::Ge,
            CmpOp::Le => CmpOp::Gt,
            CmpOp::Gt => CmpOp::Le,
            CmpOp::Ge => CmpOp::Lt,
            CmpOp::Eq => CmpOp::Ne,
            CmpOp::Ne => CmpOp::Eq,
        }
    }

    /// Whether it holds when the left side is `order` to the right, for constant folding.
    #[must_use]
    pub fn holds(self, order: Ordering) -> bool {
        match self {
            CmpOp::Lt => order.is_lt(),
            CmpOp::Le => order.is_le(),
            CmpOp::Gt => order.is_gt(),
            CmpOp::Ge => order.is_ge(),
            CmpOp::Eq => order.is_eq(),
            CmpOp::Ne => order.is_ne(),
        }
    }
}

impl LogicOp {
    #[must_use]
    pub fn symbol(self) -> &'static str {
        match self {
            LogicOp::And => "and",
            LogicOp::Or => "or",
        }
    }
}

impl Hir {
    /// `name` or `$module::name`.
    #[must_use]
    pub fn qualified_name(&self, f: FnId, interner: &Interner) -> String {
        let f = &self.fns[f];
        let name = match f.owner {
            Some(owner) => format!("{}.{}", interner.get(self.owner_name(owner)), interner.get(f.name)),
            None => interner.get(f.name).to_string(),
        };
        match self.modules[f.module].name {
            ModuleName::Named(module) => format!("{}::{name}", interner.get(module)),
            ModuleName::Entry => name,
        }
    }

    /// The name of the job or task `owner` is.
    #[must_use]
    pub fn owner_name(&self, owner: Owner) -> Symbol {
        match owner {
            Owner::Job(job) => self.jobs[job].name,
            Owner::Task(task) => self.tasks[task].name,
        }
    }

    /// The module of the job or task `owner` is.
    #[must_use]
    pub fn owner_module(&self, owner: Owner) -> ModuleId {
        match owner {
            Owner::Job(job) => self.jobs[job].module,
            Owner::Task(task) => self.tasks[task].module,
        }
    }

    /// The stable text form behind `--dump=hir`.
    #[must_use]
    pub fn dump(&self, interner: &Interner, types: &Types) -> String {
        let mut d = Dumper {
            hir: self,
            interner,
            types,
            out: String::new(),
        };
        for (id, c) in self.consts.iter_enumerated() {
            let _ = write!(d.out, "{id}: const {}: {} = ", interner.get(c.name), types.display(c.ty));
            d.expr(&c.value);
            d.out.push('\n');
        }
        for (id, g) in self.globals.iter_enumerated() {
            match &g.value {
                Some(value) => {
                    let _ = write!(d.out, "{id}: var {}: {} = ", interner.get(g.name), types.display(g.ty));
                    d.expr(value);
                }
                None => {
                    let _ = write!(d.out, "{id}: pad var {}: {}", interner.get(g.name), types.display(g.ty));
                }
            }
            d.out.push('\n');
        }
        for (id, job) in self.jobs.iter_enumerated() {
            let _ = write!(d.out, "{id}: job {}(priority: ", interner.get(job.name));
            d.expr(&job.priority.value);
            if let Some(on_error) = &job.on_error {
                d.out.push_str(", on_error: ");
                d.expr(&on_error.value);
            }
            let main = if id == self.main { "  // a fresh start starts it" } else { "" };
            let _ = writeln!(d.out, ") start {}{main}", job.start);
        }
        for (id, task) in self.tasks.iter_enumerated() {
            let _ = write!(d.out, "{id}: task {}(", interner.get(task.name));
            let fields = [("every", &task.every), ("on_error", &task.on_error), ("timer", &task.timer)];
            for (i, (field, value)) in fields.into_iter().filter_map(|(f, v)| Some((f, v.as_ref()?))).enumerate() {
                let _ = write!(d.out, "{}{field}: ", if i > 0 { ", " } else { "" });
                d.expr(&value.value);
            }
            let _ = writeln!(d.out, ") run {}", task.run);
        }
        for (id, f) in self.fns.iter_enumerated() {
            let params: Vec<String> = f.params().map(|p| d.local(f, p)).collect();
            let ret = if f.ret == TyId::UNIT {
                String::new()
            } else {
                format!(" -> {}", types.display(f.ret))
            };
            let effect = if f.effect == Effect::Once { " once" } else { "" };
            let _ = write!(
                d.out,
                "{id}: {} {}({}){effect}{ret}",
                f.kind.keyword(),
                self.qualified_name(id, interner),
                params.join(", ")
            );
            for requires in &f.requires {
                d.out.push_str(" requires ");
                d.expr(requires);
            }
            if !f.exits.is_empty() {
                let exits: Vec<String> = f
                    .exits
                    .iter_enumerated()
                    .map(|(i, e)| {
                        let values: Vec<String> = e
                            .values
                            .iter()
                            .map(|v| format!("{}: {}", interner.get(v.name), types.display(v.ty)))
                            .collect();
                        format!("{i} {}({})", interner.get(e.name), values.join(", "))
                    })
                    .collect();
                let _ = write!(d.out, " exits {{ {} }}", exits.join(", "));
            }
            if let Some(arm) = &f.arm {
                let captures: Vec<String> = arm
                    .captures
                    .iter()
                    .map(|(a, c)| format!("{a} = {} {c}", arm.caller))
                    .collect();
                let keeps = if arm.keeps_return { ", keeps return" } else { "" };
                let _ = write!(
                    d.out,
                    "  // arm {} of {} {}, home {}, captures [{}]{keeps}",
                    arm.exit,
                    arm.target,
                    arm.site,
                    arm.home,
                    captures.join(", ")
                );
            }
            if f.wait.is_some() {
                d.out.push_str("  // entry waits until p0");
            }
            d.out.push('\n');
            d.block(f, &f.body, 1);
        }
        d.out
    }
}

struct Dumper<'a> {
    hir: &'a Hir,
    interner: &'a Interner,
    types: &'a Types,
    out: String,
}

impl Dumper<'_> {
    /// `l0 name: type`.
    fn local(&self, f: &Function, l: LocalId) -> String {
        let local = &f.locals[l];
        format!("{l} {}: {}", self.interner.get(local.name), self.types.display(local.ty))
    }

    fn block(&mut self, f: &Function, block: &Block, depth: usize) {
        for stmt in &block.stmts {
            self.stmt(f, stmt, depth);
        }
    }

    /// ` {`, the block's statements, and the indented `}`.
    fn braced(&mut self, f: &Function, block: &Block, depth: usize) {
        self.out.push_str(" {\n");
        self.block(f, block, depth + 1);
        let _ = write!(self.out, "{}}}", "    ".repeat(depth));
    }

    fn stmt(&mut self, f: &Function, stmt: &Stmt, depth: usize) {
        self.out.push_str(&"    ".repeat(depth));
        match &stmt.kind {
            StmtKind::Let { local, init } => {
                let keyword = if f.locals[*local].kind == LocalKind::Var {
                    "var"
                } else {
                    "let"
                };
                let _ = write!(self.out, "{keyword} {} = ", self.local(f, *local));
                self.expr(init);
            }
            StmtKind::Assign { target, value } => {
                self.expr(target);
                self.out.push_str(" = ");
                self.expr(value);
            }
            StmtKind::Expr(e) => self.expr(e),
            StmtKind::If { cond, then, else_ } => {
                self.out.push_str("if ");
                self.expr(cond);
                self.braced(f, then, depth);
                if let Some(else_) = else_ {
                    self.out.push_str(" else");
                    self.braced(f, else_, depth);
                }
            }
            StmtKind::For { local, lo, hi, body } => {
                let _ = write!(self.out, "for {} in {lo}..{hi}", self.local(f, *local));
                self.braced(f, body, depth);
            }
            StmtKind::While {
                cond,
                bound,
                body,
                else_,
            } => {
                self.out.push_str("while ");
                self.expr(cond);
                let _ = write!(self.out, " bound {bound}");
                self.braced(f, body, depth);
                if let Some(else_) = else_ {
                    self.out.push_str(" else");
                    self.braced(f, else_, depth);
                }
            }
            StmtKind::Match { scrutinee, arms } => {
                self.out.push_str("match ");
                self.expr(scrutinee);
                self.out.push_str(" {\n");
                for arm in arms {
                    let _ = write!(self.out, "{}{} =>", "    ".repeat(depth + 1), self.pattern(&arm.pattern));
                    self.braced(f, &arm.body, depth + 1);
                    self.out.push('\n');
                }
                let _ = write!(self.out, "{}}}", "    ".repeat(depth));
            }
            StmtKind::Return(None) => self.out.push_str("return"),
            StmtKind::Return(Some(e)) => {
                self.out.push_str("return ");
                self.expr(e);
            }
            StmtKind::Done => self.out.push_str("done"),
            StmtKind::Goto {
                state,
                args,
                else_,
                then,
            } => {
                let _ = write!(self.out, "goto {state} {}", self.hir.qualified_name(*state, self.interner));
                self.args(*state, args);
                if let Some(else_) = else_ {
                    self.out.push_str(" else");
                    self.braced(f, else_, depth);
                }
                match then {
                    Then::None => {}
                    Then::Pass => self.out.push_str(" then pass"),
                    Then::Arms { site, arms } => {
                        let arms: Vec<String> = arms.iter().map(ToString::to_string).collect();
                        let _ = write!(self.out, " then {site} [{}]", arms.join(", "));
                    }
                }
            }
            StmtKind::Exit { exit, args } => {
                let def = &f.arm.as_ref().map_or(f, |arm| &self.hir.fns[arm.home]).exits[*exit];
                let names: Vec<Symbol> = def.values.iter().map(|v| v.name).collect();
                let _ = write!(self.out, "exit {exit} {}", self.interner.get(def.name));
                self.named_args(&names, args);
            }
            StmtKind::GotoRuntime { state, alarm } => {
                let _ = write!(self.out, "goto {}(alarm: {alarm})", state.name());
            }
            StmtKind::GotoTest(end) => {
                let _ = write!(self.out, "goto {end}");
            }
            StmtKind::Asm { op, operand, effect } => {
                match effect {
                    Effect::Once => self.out.push_str("@asm"),
                    Effect::Repeatable => self.out.push_str("@asm(effect: repeatable)"),
                }
                let _ = write!(self.out, " {op}");
                match operand {
                    AsmOperand::None => {}
                    AsmOperand::Runtime(symbol) => {
                        let _ = write!(self.out, " {symbol}");
                    }
                    AsmOperand::Local(l) => {
                        let _ = write!(self.out, " ({l})");
                    }
                }
            }
        }
        self.out.push('\n');
    }

    /// `(name: value, …)`, the arguments of a call or a `goto` to `to`.
    fn args(&mut self, to: FnId, args: &[Arg]) {
        let to = &self.hir.fns[to];
        let names: Vec<Symbol> = to.params().map(|p| to.locals[p].name).collect();
        self.named_args(&names, args);
    }

    /// `(name: value, …)`, each `Arg`'s `param` an index into `names`.
    fn named_args(&mut self, names: &[Symbol], args: &[Arg]) {
        self.out.push('(');
        for (i, arg) in args.iter().enumerate() {
            if i > 0 {
                self.out.push_str(", ");
            }
            let _ = write!(self.out, "{}: ", self.interner.get(names[arg.param.index()]));
            self.expr(&arg.value);
        }
        self.out.push(')');
    }

    fn expr(&mut self, e: &Expr) {
        match &e.kind {
            ExprKind::Num(n) => {
                let _ = write!(self.out, "{}", num_text(*n));
            }
            ExprKind::Bool(b) => {
                let _ = write!(self.out, "{b}");
            }
            ExprKind::Local(l) => {
                let _ = write!(self.out, "{l}");
            }
            ExprKind::Const(c) => {
                let _ = write!(self.out, "{c}");
            }
            ExprKind::Global(g) => {
                let _ = write!(self.out, "{g}");
            }
            ExprKind::Variant { of, variant } => {
                let _ = write!(self.out, "{}", self.variant(*of, *variant));
            }
            ExprKind::Field { base, field } => {
                self.expr(base);
                let name = match self.types.get(base.ty) {
                    Ty::Record(r) => self.interner.get(self.types.record_def(r).fields[*field].name).to_string(),
                    _ => field.to_string(),
                };
                let _ = write!(self.out, ".{name}");
            }
            ExprKind::FieldName { base, name, .. } => {
                self.expr(base);
                let _ = write!(self.out, ".{}?", self.interner.get(*name));
            }
            ExprKind::Component { base, component } => {
                self.expr(base);
                let _ = write!(self.out, "[{component}]");
            }
            ExprKind::Index { base, index } => {
                self.expr(base);
                self.out.push('[');
                self.expr(index);
                self.out.push_str("]?");
            }
            ExprKind::Vector(components) => {
                self.out.push('[');
                for (i, c) in components.iter().enumerate() {
                    if i > 0 {
                        self.out.push_str(", ");
                    }
                    self.expr(c);
                }
                self.out.push(']');
            }
            ExprKind::Some(value) => {
                self.out.push_str("Some(");
                self.expr(value);
                self.out.push(')');
            }
            ExprKind::None => self.out.push_str("None"),
            ExprKind::Record { of, fields } => {
                let def = self.types.record_def(*of);
                let _ = write!(self.out, "{} {{ ", def.text);
                for (i, fv) in fields.iter().enumerate() {
                    if i > 0 {
                        self.out.push_str(", ");
                    }
                    let _ = write!(self.out, "{}: ", self.interner.get(def.fields[fv.field].name));
                    self.expr(&fv.value);
                }
                self.out.push_str(" }");
            }
            ExprKind::Match { scrutinee, arms } => {
                self.out.push_str("match ");
                self.expr(scrutinee);
                self.out.push_str(" { ");
                for arm in arms {
                    let _ = write!(self.out, "{} => ", self.pattern(&arm.pattern));
                    self.expr(&arm.body);
                    self.out.push_str(", ");
                }
                self.out.push('}');
            }
            ExprKind::Call { callee, args } => {
                let _ = write!(self.out, "{callee} {}", self.hir.qualified_name(*callee, self.interner));
                self.args(*callee, args);
            }
            ExprKind::Unary {
                op: op @ (UnOp::Abs | UnOp::Unit | UnOp::Transpose | UnOp::Sin | UnOp::Cos),
                operand,
            } => {
                self.out.push_str(op.symbol());
                self.out.push('(');
                self.expr(operand);
                self.out.push(')');
            }
            ExprKind::Unary { op, operand } => {
                self.out.push_str(op.symbol());
                self.expr(operand);
            }
            ExprKind::Binary { op, mode, lhs, rhs } => {
                self.out.push_str(mode.intrinsic().unwrap_or(""));
                self.infix(lhs, op.symbol(), rhs);
            }
            ExprKind::Mul { lhs, rhs } => self.infix(lhs, "*", rhs),
            ExprKind::VecProduct {
                op: op @ (VecProduct::Mxv | VecProduct::Vxm),
                lhs,
                rhs,
            } => {
                let transpose = *op == VecProduct::Vxm;
                self.out.push_str(if transpose { "(transpose(" } else { "(" });
                self.expr(lhs);
                self.out.push_str(if transpose { ") * " } else { " * " });
                self.expr(rhs);
                self.out.push(')');
            }
            ExprKind::VecProduct { op, lhs, rhs } => {
                self.out.push_str(op.name());
                self.out.push('(');
                self.expr(lhs);
                self.out.push_str(", ");
                self.expr(rhs);
                self.out.push(')');
            }
            ExprKind::Div { lhs, rhs, guard } => {
                self.out.push_str(guard.intrinsic().unwrap_or(""));
                self.infix(lhs, "/", rhs);
                let _ = write!(self.out, ": {}", self.types.display(e.ty));
            }
            ExprKind::Convert { operand, kind } => {
                let how = match kind {
                    Conversion::Widen => "widen",
                    Conversion::Narrow(Guard::Checked) => "as",
                    Conversion::Narrow(Guard::Saturate) => "saturate_as",
                };
                let _ = write!(self.out, "{how}<{}>(", self.types.display(e.ty));
                self.expr(operand);
                self.out.push(')');
            }
            ExprKind::Compare { op, lhs, rhs } => self.infix(lhs, op.symbol(), rhs),
            ExprKind::Logic { op, lhs, rhs } => self.infix(lhs, op.symbol(), rhs),
            ExprKind::SetRaw { slot, value } => {
                let _ = write!(self.out, "set_raw({slot}, ");
                self.expr(value);
                self.out.push(')');
            }
            ExprKind::Alarm(code) => {
                let _ = write!(self.out, "alarm({code})");
            }
            ExprKind::Now => self.out.push_str("$clock::now()"),
            ExprKind::Job(job) => {
                let _ = write!(self.out, "{job}");
            }
            ExprKind::Task(task) => {
                let _ = write!(self.out, "{task}");
            }
            ExprKind::Program(program) => {
                let _ = write!(self.out, "{program}");
            }
            ExprKind::Request { request, target } => {
                let _ = write!(self.out, "{}(", request.written());
                self.expr(target);
                self.out.push(')');
            }
            ExprKind::Arm { task, at } => {
                self.out.push_str("$core::arm(");
                self.expr(task);
                self.out.push_str(", at: ");
                self.expr(at);
                self.out.push(')');
            }
            ExprKind::Check { cond, code } => {
                self.out.push_str("check(");
                self.expr(cond);
                let _ = write!(self.out, ", alarm: {code})");
            }
            ExprKind::Clamp { value, lo, hi } => {
                self.out.push_str("clamp(");
                self.expr(value);
                self.out.push_str(", lo: ");
                self.expr(lo);
                self.out.push_str(", hi: ");
                self.expr(hi);
                self.out.push(')');
            }
            ExprKind::Literal(literal) => {
                let _ = write!(self.out, "{literal}");
            }
            ExprKind::As { operand, to, guard } => {
                self.out
                    .push_str(if *guard == Guard::Checked { "as<" } else { "saturate_as<" });
                let _ = write!(self.out, "{}>(", self.types.display(*to));
                self.expr(operand);
                self.out.push(')');
            }
            ExprKind::SaturateProduct(product) => {
                self.out.push_str("saturate(");
                self.expr(product);
                self.out.push(')');
            }
            ExprKind::Error(_) => self.out.push_str("<error>"),
        }
    }

    /// `Phase::Braking`.
    fn variant(&self, of: EnumId, variant: VariantIdx) -> String {
        let def = self.types.enum_def(of);
        format!("{}::{}", def.text, self.interner.get(def.variants[variant]))
    }

    fn pattern(&self, p: &Pattern) -> String {
        match p.kind {
            PatternKind::Wild => "_".to_string(),
            PatternKind::Bool(b) => b.to_string(),
            PatternKind::Variant(of, variant) => self.variant(of, variant),
            PatternKind::Some(Some(l)) => format!("Some({l})"),
            PatternKind::Some(None) => "Some(_)".to_string(),
            PatternKind::None => "None".to_string(),
        }
    }

    fn infix(&mut self, lhs: &Expr, op: &str, rhs: &Expr) {
        self.out.push('(');
        self.expr(lhs);
        let _ = write!(self.out, " {op} ");
        self.expr(rhs);
        self.out.push(')');
    }
}
/// A number as the dumps print it: an `int` as a whole number, anything else exactly, with its
/// type.
pub(crate) fn num_text(n: Fixed) -> String {
    if n.ty() == agc::arith::Ty::INT {
        n.units().to_string()
    } else {
        n.to_string()
    }
}

impl Hir {
    /// Checks the invariants later passes rely on, and returns every one that's broken. A
    /// failure is a compiler bug. Within a statement, checking stops at the first broken
    /// expression, since what is under it may not make sense.
    #[must_use]
    pub fn verify(&self, types: &Types) -> Vec<VerifyError> {
        let mut errors = Vec::new();
        let program_wide = |errors: &mut Vec<VerifyError>, what: String| errors.push(VerifyError::new(Where::Hir(None), what));
        for (id, m) in self.modules.iter_enumerated() {
            if (m.name == ModuleName::Entry) != (id == ModuleId::ENTRY) {
                program_wide(
                    &mut errors,
                    format!("{id} is the entry module but not the first, or the reverse"),
                );
            }
        }
        if !self.jobs.contains(self.main) || self.jobs[self.main].module != ModuleId::ENTRY {
            program_wide(&mut errors, format!("MAIN, {}, isn't a job in the entry module", self.main));
        }
        if !self.jobs.contains(self.dsky) || self.jobs[self.dsky].module != ModuleId::ENTRY || self.dsky == self.main {
            program_wide(
                &mut errors,
                format!("DSKY, {}, isn't a job in the entry module other than MAIN", self.dsky),
            );
        }
        for (id, job) in self.jobs.iter_enumerated() {
            let start = self.fns.get(job.start);
            if !start.is_some_and(|f| {
                f.kind == FnKind::State && f.param_count == 0 && f.arm.is_none() && f.owner == Some(Owner::Job(id))
            }) {
                program_wide(
                    &mut errors,
                    format!("{id}'s start {} isn't a state of its own with no parameters", job.start),
                );
            }
            let fields = std::iter::once(&job.priority).chain(&job.on_error);
            if fields
                .into_iter()
                .any(|h| !matches!(h.value.kind, ExprKind::Num(_) | ExprKind::Variant { .. }) || h.value.ty != h.ty)
            {
                program_wide(
                    &mut errors,
                    format!("{id}'s header has a value that isn't one of its field's type"),
                );
            }
        }
        for (id, task) in self.tasks.iter_enumerated() {
            let run = self.fns.get(task.run);
            if !run.is_some_and(|f| {
                f.kind == FnKind::Sub
                    && f.param_count == 0
                    && f.ret == TyId::UNIT
                    && f.effect != Effect::Once
                    && f.owner == Some(Owner::Task(id))
            }) {
                program_wide(
                    &mut errors,
                    format!(
                        "{id}'s run {} isn't a repeatable sub of its own with no parameters or result",
                        task.run
                    ),
                );
            }
            let fields = task.every.iter().chain(&task.on_error).chain(&task.timer);
            if fields
                .into_iter()
                .any(|h| !matches!(h.value.kind, ExprKind::Num(_) | ExprKind::Variant { .. }) || h.value.ty != h.ty)
            {
                program_wide(
                    &mut errors,
                    format!("{id}'s header has a value that isn't one of its field's type"),
                );
            }
            if task.every.is_some()
                && task
                    .every()
                    .is_none_or(|cs| !i32::try_from(cs).is_ok_and(|cs| Task::EVERY.contains(&cs)))
            {
                program_wide(&mut errors, format!("{id}'s `every` is out of range"));
            }
            if task.on_error() == OnError::Restart {
                program_wide(&mut errors, format!("{id}'s `on_error` is `Restart`"));
            }
        }
        for (id, c) in self.consts.iter_enumerated() {
            // Each use is a copy of the value, checked where it's used.
            let folded = matches!(c.value.kind, ExprKind::Num(_) | ExprKind::Bool(_) | ExprKind::Error(_));
            if !folded || (c.value.ty != c.ty && c.value.ty != TyId::ERROR) {
                program_wide(&mut errors, format!("{id}'s value isn't one of its type"));
            }
        }
        for (id, g) in self.globals.iter_enumerated() {
            if g.value.as_ref().is_some_and(|value| !folded(types, value, g.ty)) {
                program_wide(&mut errors, format!("{id}'s value isn't one of its type"));
            }
        }
        let v = Verifier { hir: self, types };
        for (id, f) in self.fns.iter_enumerated() {
            let mut fail = |what: String| errors.push(VerifyError::new(Where::Hir(Some(id)), what));
            if !self.modules.contains(f.module) {
                fail(format!("its module {} doesn't exist", f.module));
            }
            let owner_exists = |owner: Owner| match owner {
                Owner::Job(job) => self.jobs.contains(job),
                Owner::Task(task) => self.tasks.contains(task),
            };
            if f.owner
                .is_some_and(|owner| !owner_exists(owner) || self.owner_module(owner) != f.module)
            {
                fail("its owner isn't a job or task in its module".to_string());
            }
            let params = f.locals.iter().take_while(|l| l.kind == LocalKind::Param).count();
            if params != f.params().len() || f.locals.iter().skip(params).any(|l| l.kind == LocalKind::Param) {
                fail("the parameters aren't the first locals".to_string());
            }
            if let Some((l, _)) = f.locals.iter_enumerated().find(|(_, l)| l.ty == TyId::UNKNOWN) {
                fail(format!("{l} has no type"));
            }
            if !f.requires.is_empty() && f.kind != FnKind::State {
                fail("a sub has a requires".to_string());
            }
            if !f.exits.is_empty() && (f.kind != FnKind::State || f.arm.is_some()) {
                fail("only a named state has exits".to_string());
            }
            if f.wait.is_some() {
                let one_time = f.param_count == 1 && types.is_time(f.locals[LocalId::new(0)].ty);
                let one_exit = f.exits.len() == 1 && f.exits.iter().all(|e| e.values.is_empty());
                if f.kind != FnKind::State || f.arm.is_some() || !one_time || !one_exit {
                    fail("a wait isn't a named state of one `time`, with one exit and no values".to_string());
                }
            }
            let captured = || f.locals.iter_enumerated().filter(|(_, l)| l.kind == LocalKind::Captured);
            match &f.arm {
                None if captured().count() > 0 => fail("a function that isn't an arm captures".to_string()),
                None => {}
                Some(arm) => {
                    let caller = &self.fns[arm.caller];
                    if f.kind != FnKind::State || arm.caller >= id || arm.home > arm.caller {
                        fail("an arm isn't a state after its caller".to_string());
                    }
                    let listed = captured().map(|(l, _)| l).eq(arm.captures.iter().map(|&(l, _)| l));
                    let typed = arm
                        .captures
                        .iter()
                        .all(|&(l, c)| caller.locals.get(c).is_some_and(|c| c.ty == f.locals[l].ty));
                    if !listed || !typed {
                        fail("its captured locals aren't its captures, of the caller's types".to_string());
                    }
                }
            }
            for r in &f.requires {
                if r.ty != TyId::BOOL {
                    fail("its requires isn't a bool".to_string());
                } else if let Err(what) = v.expr(f, r) {
                    fail(what);
                }
            }
            v.block(f, &f.body, &mut fail);
        }
        errors
    }
}

/// Whether `e`, a `var`'s first value, is constants or enum variants of type `ty`, or a record,
/// `vec` or `Option` of them with each part of the type its place in `ty` says.
fn folded(types: &Types, e: &Expr, ty: TyId) -> bool {
    if e.ty != ty {
        return false;
    }
    match (&e.kind, types.get(ty)) {
        (ExprKind::Num(n), Ty::Num(num)) => n.ty() == num.repr,
        (ExprKind::Bool(_), Ty::Bool) | (ExprKind::None, Ty::Option(_)) => true,
        (ExprKind::Variant { of, .. }, Ty::Enum(e)) => *of == e,
        (ExprKind::Some(payload), Ty::Option(of)) => folded(types, payload, of),
        (ExprKind::Vector(components), Ty::Vec(lane) | Ty::Mat(lane)) => components.iter().all(|c| folded(types, c, lane)),
        (ExprKind::Record { of, fields }, Ty::Record(r)) => {
            *of == r
                && fields
                    .iter()
                    .all(|f| folded(types, &f.value, types.record_def(r).fields[f.field].ty))
        }
        _ => false,
    }
}

struct Verifier<'a> {
    hir: &'a Hir,
    types: &'a Types,
}

impl Verifier<'_> {
    fn num(&self, ty: TyId) -> Option<agc::arith::Ty> {
        self.types.get(ty).num()
    }

    /// The number type of `ty`, or of its components, and whether it's a `vec`.
    fn lanes(&self, ty: TyId) -> Option<(agc::arith::Ty, bool)> {
        match self.types.get(ty) {
            Ty::Vec(c) => self.num(c).map(|n| (n, true)),
            t => t.num().map(|n| (n, false)),
        }
    }

    /// Checks that each pattern can match a value of type `ty`, and that there is at least one.
    fn arms<'p>(&self, f: &Function, patterns: impl ExactSizeIterator<Item = &'p Pattern>, ty: TyId) -> Result<(), String> {
        if patterns.len() == 0 {
            return Err("a match has no arms".to_string());
        }
        for p in patterns {
            let fits = match (p.kind, self.types.get(ty)) {
                (PatternKind::Wild, _) | (PatternKind::Bool(_), Ty::Bool) => true,
                (PatternKind::Variant(of, v), Ty::Enum(e)) => of == e && v.index() < self.types.enum_def(e).variants.len(),
                (PatternKind::None | PatternKind::Some(None), Ty::Option(_)) => true,
                (PatternKind::Some(Some(l)), Ty::Option(payload)) => {
                    f.locals.get(l).is_some_and(|l| l.kind == LocalKind::Bound && l.ty == payload)
                }
                _ => false,
            };
            if !fits {
                return Err(format!("a pattern can't match a `{}`", self.types.display(ty)));
            }
        }
        Ok(())
    }

    fn block(&self, f: &Function, block: &Block, fail: &mut impl FnMut(String)) {
        for stmt in &block.stmts {
            if let Err(what) = self.stmt(f, stmt, fail) {
                fail(what);
            }
        }
    }

    /// Checks one statement. Errors in the blocks it holds go to `fail`, so each is reported.
    /// The state whose exits an `exit` in `f` takes: `f`, or its home if it's an arm.
    fn home_of<'f>(&'f self, f: &'f Function) -> &'f Function {
        f.arm.as_ref().map_or(f, |arm| &self.hir.fns[arm.home])
    }

    fn stmt(&self, f: &Function, stmt: &Stmt, fail: &mut impl FnMut(String)) -> Result<(), String> {
        let local = |l: LocalId, kinds: &[LocalKind]| match f.locals.get(l) {
            Some(local) if kinds.contains(&local.kind) => Ok(local.ty),
            _ => Err(format!("{l} isn't a local of the right kind")),
        };
        let cond = |e: &Expr| match e.ty {
            TyId::BOOL => self.expr(f, e),
            _ => Err("a condition isn't a bool".to_string()),
        };
        match &stmt.kind {
            StmtKind::Let { local: l, init } => {
                if local(*l, &[LocalKind::Let, LocalKind::Var])? != init.ty {
                    return Err(format!("bad let of {l}"));
                }
                self.expr(f, init)
            }
            StmtKind::Assign { target, value } => {
                let mut root = target;
                while let ExprKind::Field { base, .. } | ExprKind::Component { base, .. } = &root.kind {
                    root = base;
                }
                match root.kind {
                    ExprKind::Local(l) => {
                        local(l, &[LocalKind::Var])?;
                    }
                    // A module-level `var` is a number or a `bool`: it has no parts.
                    ExprKind::Global(_) if std::ptr::eq(root, target) => (),
                    _ => return Err("an assignment's target isn't a variable or a part of one".to_string()),
                }
                if target.ty != value.ty {
                    return Err("an assignment has the wrong type".to_string());
                }
                self.expr(f, target)?;
                self.expr(f, value)
            }
            StmtKind::Expr(e) => self.expr(f, e),
            StmtKind::If { cond: c, then, else_ } => {
                self.block(f, then, fail);
                if let Some(else_) = else_ {
                    self.block(f, else_, fail);
                }
                cond(c)
            }
            StmtKind::For { local: l, lo, hi, body } => {
                self.block(f, body, fail);
                let counter = self.types.get(local(*l, &[LocalKind::For])?).number();
                let ends = counter.filter(|n| n.base() == Num::plain(arith::Ty::INT)).map(|n| {
                    let (lo, hi) = n.bounds();
                    (lo.units(), hi.units())
                });
                if ends != Some((i32::from(*lo), i32::from(*hi))) {
                    return Err(format!("the counter {l} isn't an `int in {lo}..{hi}`"));
                }
                if lo > hi {
                    return Err(format!("the range {lo}..{hi} is empty"));
                }
                Ok(())
            }
            StmtKind::While {
                cond: c,
                bound,
                body,
                else_,
            } => {
                self.block(f, body, fail);
                if let Some(else_) = else_ {
                    self.block(f, else_, fail);
                }
                if *bound == 0 {
                    return Err("a while has bound 0".to_string());
                }
                cond(c)
            }
            StmtKind::Match { scrutinee, arms } => {
                for arm in arms {
                    self.block(f, &arm.body, fail);
                }
                self.arms(f, arms.iter().map(|a| &a.pattern), scrutinee.ty)?;
                self.expr(f, scrutinee)
            }
            StmtKind::Return(value) => match value {
                _ if f.kind == FnKind::State => Err("a state returns".to_string()),
                None if f.ret == TyId::UNIT => Ok(()),
                Some(e) if f.ret != TyId::UNIT && e.ty == f.ret => self.expr(f, e),
                _ => Err("return doesn't match the return type".to_string()),
            },
            StmtKind::Done if f.kind == FnKind::Sub => Err("a sub is done".to_string()),
            StmtKind::Done => Ok(()),
            StmtKind::Goto { .. } | StmtKind::GotoRuntime { .. } | StmtKind::GotoTest(_) if f.kind == FnKind::Sub => {
                Err("a sub has a goto".to_string())
            }
            StmtKind::GotoRuntime { .. } => Ok(()),
            StmtKind::GotoTest(TestEnd::Fail { code }) if !(1..=TestEnd::MAX_CODE).contains(code) => {
                Err(format!("a test fails with code {code}"))
            }
            StmtKind::GotoTest(_) => Ok(()),
            StmtKind::Goto {
                state,
                args,
                else_,
                then,
            } => match self.hir.fns.get(*state) {
                Some(s) if s.kind == FnKind::State && s.arm.is_none() => {
                    if let Some(else_) = else_ {
                        self.block(f, else_, fail);
                        if s.requires.is_empty() {
                            return Err(format!("goto {state} has an else, but {state} has no requires"));
                        }
                    }
                    self.then(f, *state, then)?;
                    self.args(f, "goto", *state, args)
                }
                _ => Err(format!("goto to {state}, which isn't a named state")),
            },
            StmtKind::Exit { .. } if f.arm.as_ref().is_some_and(|arm| !arm.keeps_return) => {
                Err("an arm exits, but doesn't keep its home's return".to_string())
            }
            StmtKind::Exit { exit, args } => match self.home_of(f).exits.get(*exit) {
                Some(def) => {
                    let tys: Vec<TyId> = def.values.iter().map(|v| v.ty).collect();
                    self.values(f, &format!("exit {exit}"), &tys, args)
                }
                None => Err(format!("exit {exit}, which it doesn't declare")),
            },
            StmtKind::Asm { op, operand, .. } => match operand {
                AsmOperand::Local(l) if !f.locals.contains(*l) => Err(format!("@asm names unknown {l}")),
                AsmOperand::Local(l) if op.writes_operand() && f.locals[*l].kind != LocalKind::Var => {
                    Err(format!("@asm writes {l}, which isn't a var"))
                }
                _ => Ok(()),
            },
        }
    }

    /// The arguments of a call or a `goto` to `to`: each parameter once, with its type.
    fn args(&self, f: &Function, what: &str, to: FnId, args: &[Arg]) -> Result<(), String> {
        let to_fn = &self.hir.fns[to];
        let tys: Vec<TyId> = to_fn.params().map(|p| to_fn.locals[p].ty).collect();
        self.values(f, &format!("{what} to {to}"), &tys, args)
    }

    /// Arguments for parameters of the types `tys`: each once, with its type.
    fn values(&self, f: &Function, what: &str, tys: &[TyId], args: &[Arg]) -> Result<(), String> {
        let mut given = vec![false; tys.len()];
        for arg in args {
            match given.get_mut(arg.param.index()) {
                Some(seen @ false) => *seen = true,
                _ => return Err(format!("{what}: bad parameter {}", arg.param)),
            }
            if arg.value.ty != tys[arg.param.index()] {
                return Err(format!("{what}: argument {} has the wrong type", arg.param));
            }
            self.expr(f, &arg.value)?;
        }
        if given.contains(&false) {
            return Err(format!("{what} is missing an argument"));
        }
        Ok(())
    }

    /// A `goto`'s `then` matches its target's exits: an arm for each, made for this `goto`.
    fn then(&self, f: &Function, state: FnId, then: &Then) -> Result<(), String> {
        let target = &self.hir.fns[state];
        let home = f.arm.as_ref().map(|arm| arm.home);
        match then {
            Then::None if target.exits.is_empty() => Ok(()),
            Then::None => Err(format!("goto {state}, which has exits, has no then")),
            Then::Pass if target.exits.is_empty() => Err(format!("goto {state} passes exits it doesn't have")),
            Then::Pass if home == Some(state) && f.arm.as_ref().is_some_and(|arm| arm.keeps_return) => Ok(()),
            Then::Pass if home.is_none() && std::ptr::eq(f, target) => Ok(()),
            Then::Pass => Err(format!("goto {state} passes on exits that aren't pending here")),
            Then::Arms { arms, .. } if arms.len() != target.exits.len() => {
                Err(format!("goto {state} has an arm count that isn't its exit count"))
            }
            Then::Arms { site, arms } => {
                for (exit, &a) in arms.iter_enumerated() {
                    let Some(arm) = self.hir.fns.get(a).and_then(|a| a.arm.as_ref().map(|arm| (a, arm))) else {
                        return Err(format!("goto {state}'s arm {a} isn't an arm"));
                    };
                    let (a_fn, arm) = arm;
                    if arm.target != state || arm.exit != exit || arm.site != *site {
                        return Err(format!("{a} isn't the arm of {state} {site} for {exit}"));
                    }
                    let values = &target.exits[exit].values;
                    let params = a_fn.params().map(|p| a_fn.locals[p].ty);
                    if params.len() != values.len() || !params.eq(values.iter().map(|v| v.ty)) {
                        return Err(format!("{a}'s parameters aren't {exit}'s values"));
                    }
                }
                Ok(())
            }
        }
    }

    fn expr(&self, f: &Function, e: &Expr) -> Result<(), String> {
        let both = |lhs: &Expr, rhs: &Expr| {
            self.expr(f, lhs)?;
            self.expr(f, rhs)
        };
        let num = |e: &Expr| self.num(e.ty).ok_or_else(|| "an operand isn't a number".to_string());
        let lanes = |e: &Expr| {
            self.lanes(e.ty)
                .ok_or_else(|| "an operand isn't a number or a vec".to_string())
        };
        match &e.kind {
            ExprKind::Num(n) if self.num(e.ty) == Some(n.ty()) => Ok(()),
            ExprKind::Bool(_) if e.ty == TyId::BOOL => Ok(()),
            ExprKind::Num(_) | ExprKind::Bool(_) => Err("a literal has the wrong type".to_string()),
            ExprKind::Local(l) => match f.locals.get(*l) {
                Some(local) if local.ty == e.ty => Ok(()),
                _ => Err(format!("bad use of {l}")),
            },
            ExprKind::Global(g) => match self.hir.globals.get(*g) {
                Some(global) if global.ty == e.ty => Ok(()),
                _ => Err(format!("bad use of {g}")),
            },
            ExprKind::Variant { of, variant } => {
                if self.types.get(e.ty) != Ty::Enum(*of) || variant.index() >= self.types.enum_def(*of).variants.len() {
                    return Err(format!("bad variant {variant} of {of}"));
                }
                Ok(())
            }
            ExprKind::Field { base, field } => {
                let Ty::Record(r) = self.types.get(base.ty) else {
                    return Err("a field of something that isn't a record".to_string());
                };
                match self.types.record_def(r).fields.get(*field) {
                    Some(def) if def.ty == e.ty => self.expr(f, base),
                    _ => Err(format!("bad field {field} of {r}")),
                }
            }
            ExprKind::Component { base, .. } => match self.types.components(base.ty) {
                Some(c) if c == e.ty => self.expr(f, base),
                _ => Err("a component of something that isn't a vec or mat of its type".to_string()),
            },
            ExprKind::Vector(components) => {
                let lanes = |c: &Expr| match self.types.get(c.ty) {
                    Ty::Num(_) => Ty::Vec(c.ty),
                    _ => Ty::Mat(c.ty),
                };
                if components.iter().any(|c| self.types.get(e.ty) != lanes(c)) {
                    return Err("a vec literal has the wrong type".to_string());
                }
                components.iter().try_for_each(|c| self.expr(f, c))
            }
            ExprKind::Some(value) => match self.types.get(e.ty) {
                Ty::Option(payload) if payload == value.ty => self.expr(f, value),
                _ => Err("a `Some` has the wrong type".to_string()),
            },
            ExprKind::None if matches!(self.types.get(e.ty), Ty::Option(_)) => Ok(()),
            ExprKind::None => Err("a `None` that isn't an `Option`".to_string()),
            ExprKind::Record { of, fields } => {
                let def = self.types.record_def(*of);
                if self.types.get(e.ty) != Ty::Record(*of) {
                    return Err(format!("a record literal of {of} has the wrong type"));
                }
                let mut given = vec![false; def.fields.len()];
                for fv in fields {
                    match (given.get_mut(fv.field.index()), def.fields.get(fv.field)) {
                        (Some(seen @ false), Some(d)) if d.ty == fv.value.ty => *seen = true,
                        _ => return Err(format!("a record literal of {of}: bad field {}", fv.field)),
                    }
                    self.expr(f, &fv.value)?;
                }
                if given.contains(&false) {
                    return Err(format!("a record literal of {of} is missing a field"));
                }
                Ok(())
            }
            ExprKind::Match { scrutinee, arms } => {
                self.arms(f, arms.iter().map(|a| &a.pattern), scrutinee.ty)?;
                if arms.iter().any(|a| a.body.ty != e.ty) {
                    return Err("a match arm has the wrong type".to_string());
                }
                self.expr(f, scrutinee)?;
                arms.iter().try_for_each(|a| self.expr(f, &a.body))
            }
            ExprKind::Call { callee, args } => {
                let Some(callee_fn) = self.hir.fns.get(*callee) else {
                    return Err(format!("call to unknown {callee}"));
                };
                if e.ty != callee_fn.ret {
                    return Err(format!("call to {callee} has the wrong type"));
                }
                self.args(f, "call", *callee, args)
            }
            // `abs` of a `vec<dp>` is its length, a `dp` at its scale.
            ExprKind::Unary { op: UnOp::Abs, operand } if matches!(self.lanes(operand.ty), Some((_, true))) => {
                let (lane, _) = lanes(operand)?;
                if lane.precision != Precision::Double || self.lanes(e.ty) != Some((lane, false)) {
                    return Err("`abs` of a `vec` has the wrong types".to_string());
                }
                self.expr(f, operand)
            }
            // `unit` of a `vec<dp>` is a dimensionless `vec<dp<B1>>`.
            ExprKind::Unary { op: UnOp::Unit, operand } => {
                let (lane, vector) = lanes(operand)?;
                let unit = agc::arith::Ty::dp(Scale::new(1));
                if !vector || lane.precision != Precision::Double || self.lanes(e.ty) != Some((unit, true)) {
                    return Err("`unit` has the wrong types".to_string());
                }
                self.expr(f, operand)
            }
            // `sin` and `cos` take an `sp<B-1>` and give an `sp<B0>`.
            ExprKind::Unary {
                op: op @ (UnOp::Sin | UnOp::Cos),
                operand,
            } => {
                let (lane, vector) = lanes(operand)?;
                let (Some(num), false) = (self.num(e.ty), vector) else {
                    return Err(format!("`{}` has the wrong types", op.symbol()));
                };
                if lane != agc::arith::Ty::sp(Scale::new(-1)) || num != agc::arith::Ty::sp(Scale::new(0)) {
                    return Err(format!("`{}` has the wrong types", op.symbol()));
                }
                self.expr(f, operand)
            }
            ExprKind::Unary { op, operand } => {
                let fits = match op {
                    UnOp::Neg => self.lanes(operand.ty).is_some(),
                    UnOp::Abs => self.num(operand.ty).is_some(),
                    UnOp::Not => operand.ty == TyId::BOOL,
                    UnOp::Transpose => matches!(self.types.get(operand.ty), Ty::Mat(_)),
                    UnOp::Unit | UnOp::Sin | UnOp::Cos => unreachable!("matched above"),
                };
                if !fits || operand.ty != e.ty {
                    return Err(format!("`{}` has the wrong types", op.symbol().trim()));
                }
                self.expr(f, operand)
            }
            // On a `vec`, arithmetic is component by component: `+` and `-` on two, and `*` and
            // `/` by a number.
            ExprKind::Binary { lhs, rhs, .. } => {
                lanes(lhs)?;
                if lhs.ty != rhs.ty || e.ty != lhs.ty {
                    return Err("`+` or `-` has mismatched types".to_string());
                }
                both(lhs, rhs)
            }
            ExprKind::Mul { lhs, rhs } => {
                let ((a, va), (b, vb)) = (lanes(lhs)?, lanes(rhs)?);
                let want = agc::arith::Ty::dp(Scale::product(a.scale, b.scale));
                if (va && vb) || self.lanes(e.ty) != Some((want, va || vb)) {
                    return Err("`*` has the wrong types".to_string());
                }
                both(lhs, rhs)
            }
            ExprKind::VecProduct { op, lhs, rhs } => {
                let left = if op.matrix() {
                    match self.types.get(lhs.ty) {
                        Ty::Mat(row) => self.lanes(row).ok_or_else(|| "a `mat`'s rows aren't vecs".to_string())?,
                        _ => return Err(format!("`{}` of something that isn't a mat", op.name())),
                    }
                } else {
                    lanes(lhs)?
                };
                let ((a, va), (b, vb)) = (left, lanes(rhs)?);
                let double = a.precision == Precision::Double && b.precision == Precision::Double;
                let want = agc::arith::Ty::dp(Scale::product(a.scale, b.scale));
                if !(va && vb && double) || self.lanes(e.ty) != Some((want, *op != VecProduct::Dot)) {
                    return Err(format!("`{}` has the wrong types", op.name()));
                }
                both(lhs, rhs)
            }
            ExprKind::Div { lhs, rhs, .. } => {
                let (_, vector) = lanes(lhs)?;
                let divisor = num(rhs)?;
                let (quotient, vq) = lanes(e)?;
                // A quotient by a `dp` is a `dp`; one by an `sp` may be either, but a `vec`'s has its divisor's.
                let sp_of_dp = divisor.precision == Precision::Double && quotient.precision == Precision::Single;
                if sp_of_dp || (vector && divisor.precision != quotient.precision) || vq != vector {
                    return Err("`/` has the wrong types".to_string());
                }
                both(lhs, rhs)
            }
            ExprKind::Convert { operand, kind } => {
                let ((from, vf), (to, vt)) = (lanes(operand)?, lanes(e)?);
                if vf != vt {
                    return Err("a conversion between a number and a vec".to_string());
                }
                if *kind == Conversion::Widen && !to.holds(from) {
                    return Err(format!("a widening from {from} to {to} narrows"));
                }
                self.expr(f, operand)
            }
            ExprKind::Compare { op, lhs, rhs } => {
                let comparable = match self.types.get(lhs.ty) {
                    Ty::Num(_) => true,
                    Ty::Bool | Ty::Enum(_) => !op.is_ordering(),
                    Ty::Unit
                    | Ty::Error
                    | Ty::Unknown
                    | Ty::Record(_)
                    | Ty::Option(_)
                    | Ty::Vec(_)
                    | Ty::Mat(_)
                    | Ty::Job
                    | Ty::Task
                    | Ty::Program => false,
                };
                if !comparable || lhs.ty != rhs.ty || e.ty != TyId::BOOL {
                    return Err(format!("`{}` compares the wrong types", op.symbol()));
                }
                both(lhs, rhs)
            }
            ExprKind::Logic { op, lhs, rhs } => {
                if lhs.ty != TyId::BOOL || rhs.ty != TyId::BOOL || e.ty != TyId::BOOL {
                    return Err(format!("`{}` has operands that aren't bools", op.symbol()));
                }
                both(lhs, rhs)
            }
            ExprKind::SetRaw { slot, value } => {
                let words = self.types.words(value.ty);
                if num(value).is_err() || e.ty != TyId::UNIT || u32::from(*slot) + words > u32::from(TEST_WORDS) {
                    return Err(format!("set_raw of slot {slot} is malformed"));
                }
                self.expr(f, value)
            }
            ExprKind::Alarm(_) => {
                if e.ty != TyId::UNIT {
                    return Err("`alarm` has a value".to_string());
                }
                Ok(())
            }
            ExprKind::Now => {
                if !self.types.is_time(e.ty) {
                    return Err("`$clock::now()` isn't a `time`".to_string());
                }
                Ok(())
            }
            ExprKind::Job(_) => {
                if e.ty != TyId::JOB {
                    return Err("a job's handle isn't a `Job`".to_string());
                }
                Ok(())
            }
            ExprKind::Task(_) => {
                if e.ty != TyId::TASK {
                    return Err("a task's handle isn't a `Task`".to_string());
                }
                Ok(())
            }
            ExprKind::Program(_) => {
                if e.ty != TyId::PROGRAM {
                    return Err("a program's handle isn't a `Program`".to_string());
                }
                Ok(())
            }
            ExprKind::Request { request, target } => {
                if target.ty != request.handle() || e.ty != TyId::UNIT {
                    return Err(format!("`{}` has the wrong types", request.written()));
                }
                self.expr(f, target)
            }
            ExprKind::Arm { task, at } => {
                if task.ty != TyId::TASK || !self.types.is_time(at.ty) || e.ty != TyId::UNIT {
                    return Err("`$core::arm` has the wrong types".to_string());
                }
                both(task, at)
            }
            ExprKind::Check { cond, .. } => {
                if cond.ty != TyId::BOOL || e.ty != TyId::UNIT {
                    return Err("`check` has the wrong types".to_string());
                }
                self.expr(f, cond)
            }
            ExprKind::Clamp { value, lo, hi } => {
                // The ends are of the value's type without its range; the result may have a
                // narrower one.
                num(value)?;
                let base = |x: &Expr| self.types.get(x.ty).number().map(Num::base);
                let want = base(value);
                if self.types.get(lo.ty).number() != want || hi.ty != lo.ty || base(e) != want {
                    return Err("`clamp` has mismatched types".to_string());
                }
                self.expr(f, value)?;
                both(lo, hi)
            }
            ExprKind::Literal(_)
            | ExprKind::Const(_)
            | ExprKind::As { .. }
            | ExprKind::SaturateProduct(_)
            | ExprKind::FieldName { .. }
            | ExprKind::Index { .. } => Err("an expression typeck didn't check".to_string()),
            ExprKind::Error(_) => Err("error expression".to_string()),
        }
    }
}
