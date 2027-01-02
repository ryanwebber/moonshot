//! Roots (proposal jobs-and-scheduler, 2.3, 2.4 and 3.1): the jobs and tasks a program runs.
//!
//! Each job has its own row of the job table, its own resume table, and its own copy of every
//! state and sub its code reaches: its context. Each task has its own row of the task table and
//! its own timer entry, but all tasks share one context, the interrupt context: T3RUPT runs one
//! task at a time to its end, so a sub that tasks reach has one copy for all of them, beside any
//! copies jobs have.
//!
//! `MAIN` is a root, and so is each job and task a root's code names. A name counts wherever a
//! path reaches it, whether or not it ever gets to a request: that's conservative, giving a root
//! that may never run a row and its code, never the other way round.
//!
//! A handle is a constant, a `let`, a parameter or an argument (E0903), and every value of one
//! comes from a name in the same context's code. So the jobs and tasks a context's handles can be
//! are the ones its code names, and its saves look at the request words for those rows only.
//!
//! [`check_requests`] is E0904: a save applies stops before starts, so starting and stopping one
//! job before the same save would read as either order and do only one. It's E0910 for a task
//! too, but only for a disarm after an arm: a save applies disarms before arms, which is the
//! order `$task::schedule_at` writes them in.
//!
//! A module-level `var` has one writer in each program, the job or task whose code stores to it
//! (E0905, [`Roots::check_writers`]): it works on a copy of the `var`, and its saves publish the
//! copy, so the others see only what a save has committed (proposal jobs-and-scheduler, 4.1 and
//! 4.3). Each task is a writer of its own, though tasks share a context. Writers that never run
//! together, roots that no one program lists both of, share the one copy.
//!
//! An output has one writer in each program, and only a root some program lists commands one
//! ([`Roots::check_outputs`], E0905 and E0917): an abort stops what its abort program doesn't list,
//! so the abort program's job makes the output safe with nothing else commanding it, and a root in
//! no program would go on commanding it.
//!
//! A start or arm of a root that some program lists takes only while one of those programs is
//! selected, so one that no program its caller runs in lists is refused every time
//! ([`Roots::check_refusals`], E0918).

use std::collections::{BTreeMap, BTreeSet, HashMap};

use agc::{Op, runtime::Symbol};
use syntax::{
    Code, Diagnostic, Diagnostics, Span,
    index::{Idx, IndexVec},
};

use crate::{
    analysis::ranges::Facts,
    hir::{GlobalId, JobId, ProgramId, Request, SiteIdx, TaskId},
    mir::{AsmOperand, BlockId, Body, BodyId, BodyKind, Const, Mir, Operand, Rvalue, Stmt, Terminator},
    symbol::Interner,
    types::Types,
};

/// Whose copy of a body some code is: a job's, by its index into [`Roots::jobs`], or the one copy
/// all tasks share.
#[derive(Debug, Clone, Copy, PartialEq, Eq, Hash, PartialOrd, Ord)]
pub enum Context {
    Job(usize),
    Interrupt,
}

/// Who stores to a module-level `var`: a job or a task, by its index into [`Roots::jobs`] or
/// [`Roots::tasks`].
#[derive(Debug, Clone, Copy, PartialEq, Eq, Hash, PartialOrd, Ord)]
pub enum Writer {
    Job(usize),
    Task(usize),
}

/// An output the runtime latches and re-issues on restart (semantics 13): the routines that
/// command it name one latch.
#[derive(Debug, Clone, Copy, PartialEq, Eq, Hash, PartialOrd, Ord)]
pub enum Output {
    /// The descent engine: `ENGINEON` and `ENGINOFF`, latched in `ENGONFLG`.
    Engine,
    /// The throttle: `SETTHRST`, journaled in `THRJRNL`.
    Thrust,
    /// The RCS jets: `SETJETS`, held by channels 5 and 6 alone.
    Jets,
    /// The landing radar's requests: `LRREQ`, which nothing latches (a restart loses a reading in
    /// flight, and the rerun asks again).
    Radar,
    /// The landing radar antenna's position: `LRMOVE`, journaled in `LRPOSJ`.
    LrAntenna,
    /// The DPS trim gimbal: `SETTRIM`, held by channel 12 bits 9-12.
    Trim,
    /// The FDAI error needles: `NEEDSET` (channel 12 bit 6) and `NEEDGO`, held by channel 12 and
    /// the CDU error counters alone. `NEEDSET` is `SETTRIM`, under another name: the trim's bits
    /// and bit 6 are two outputs.
    Needles,
}

impl Output {
    /// The output the runtime routine `symbol` commands, if it commands one.
    #[must_use]
    pub fn of(symbol: Symbol) -> Option<Output> {
        match symbol {
            Symbol::Engineon | Symbol::Enginoff => Some(Output::Engine),
            Symbol::Setthrst => Some(Output::Thrust),
            Symbol::Setjets => Some(Output::Jets),
            Symbol::Lrreq => Some(Output::Radar),
            Symbol::Lrmove => Some(Output::LrAntenna),
            Symbol::Settrim => Some(Output::Trim),
            Symbol::Needset | Symbol::Needgo => Some(Output::Needles),
            _ => None,
        }
    }

    /// The output `stmt` commands, if it's a call of a routine that commands one.
    fn commanded(stmt: &Stmt) -> Option<Output> {
        match stmt {
            Stmt::Asm {
                op: Op::Tc,
                operand: AsmOperand::Runtime(symbol),
                ..
            } => Output::of(*symbol),
            _ => None,
        }
    }

    /// How a diagnostic names it.
    #[must_use]
    pub fn describe(self) -> &'static str {
        match self {
            Output::Engine => "the engine (`$dps::engine_on` and `engine_off`)",
            Output::Thrust => "the throttle (`$dps::set_thrust`)",
            Output::Jets => "the RCS jets (`$rcs::fire` and `off`)",
            Output::Radar => "the landing radar's requests (`$lr::request`)",
            Output::LrAntenna => "the landing radar antenna (`$lr::move_antenna`)",
            Output::Trim => "the trim gimbal (`$dps::trim`)",
            Output::Needles => "the FDAI error needles (`$fdai::show`)",
        }
    }
}

/// The roots of a program, `MAIN` first, and the programs that can be selected, `P00` first.
pub struct Roots {
    /// `MAIN`, then the other jobs in the order they're declared: job `i` has row `i + 1`.
    pub jobs: Vec<JobId>,
    /// The tasks in the order they're declared, the T5 tasks last: task `i` has row `i + 1` of the
    /// task table.
    pub tasks: Vec<TaskId>,
    /// `P00`, then the other programs code names, or a named program names as its `abort`, in
    /// the order they're declared: program `i` has row `i` of the program table.
    pub programs: Vec<ProgramId>,
    /// What each job's code reaches, then what the tasks' code does, if there are tasks.
    contexts: Vec<Reached>,
    /// What each task's own code reaches, in task order: what its end save applies.
    task_reached: Vec<Reached>,
    /// The module-level `var`s each job's code stores to, then each task's, each with its first
    /// store.
    stores: Vec<BTreeMap<GlobalId, Span>>,
    /// The module-level `var`s each job's code reads, then each task's, in the same order.
    reads: Vec<BTreeSet<GlobalId>>,
    /// The outputs each job's code commands, then each task's, each with its first command.
    outputs: Vec<BTreeMap<Output, Span>>,
    /// The jobs each job's code starts and the tasks it arms by name, then each task's, each
    /// with its first request.
    requested: Vec<BTreeMap<Writer, Span>>,
    /// The programs each job's code names, then each task's: the ones it may select.
    named: Vec<BTreeSet<ProgramId>>,
    /// What each body a root reaches stages before its saves.
    staged: HashMap<BodyId, Staged>,
}

/// What a context's code reaches.
#[derive(Default)]
pub struct Reached {
    /// The bodies it reaches, from its jobs' `start` or its tasks' `run`, in body order.
    pub bodies: Vec<BodyId>,
    /// The jobs it names, by index into [`Roots::jobs`], in order.
    pub jobs: Vec<usize>,
    /// The tasks it names, by index into [`Roots::tasks`], in order.
    pub tasks: Vec<usize>,
    /// What it requests.
    pub requests: Requests,
    /// The rows each kind of its requests may name.
    pub targets: Targets,
}

/// The rows a context's requests of each kind may name, by index into [`Roots::jobs`] or
/// [`Roots::tasks`], in order: the constants, and every row the context names where one isn't.
#[derive(Default)]
pub struct Targets {
    pub start: Vec<usize>,
    pub stop: Vec<usize>,
    pub arm: Vec<usize>,
    pub disarm: Vec<usize>,
}

/// What a body's saves may find pending (its code's and its subs', not its states'): each kind it
/// makes, and the rows each may name, by index into [`Roots::jobs`] or [`Roots::tasks`], in order;
/// `None` where a target isn't a constant, so any row its context names.
#[derive(Default)]
pub struct Staged {
    pub requests: Requests,
    pub start: Option<Vec<usize>>,
    pub stop: Option<Vec<usize>>,
    pub arm: Option<Vec<usize>>,
    pub disarm: Option<Vec<usize>>,
}

/// One root's [`Targets`]: the constants of each kind, and in `other` the kinds with a target that
/// isn't one.
#[derive(Default)]
struct Targeted {
    start: BTreeSet<JobId>,
    stop: BTreeSet<JobId>,
    arm: BTreeSet<TaskId>,
    disarm: BTreeSet<TaskId>,
    other: Requests,
}

/// Which requests a context's code makes.
#[derive(Debug, Clone, Copy, Default, PartialEq, Eq)]
pub struct Requests {
    pub start: bool,
    pub stop: bool,
    pub arm: bool,
    pub disarm: bool,
    pub select: bool,
}

impl Requests {
    #[must_use]
    pub fn any(self) -> bool {
        self.start || self.stop || self.arm || self.disarm || self.select
    }

    fn of(&mut self, request: Request) -> &mut bool {
        match request {
            Request::Start => &mut self.start,
            Request::Stop => &mut self.stop,
            Request::Disarm => &mut self.disarm,
            Request::Select => &mut self.select,
        }
    }

    /// The kinds both make.
    #[must_use]
    pub fn both(self, other: Requests) -> Requests {
        Requests {
            start: self.start && other.start,
            stop: self.stop && other.stop,
            arm: self.arm && other.arm,
            disarm: self.disarm && other.disarm,
            select: self.select && other.select,
        }
    }

    fn union(self, other: Requests) -> Requests {
        Requests {
            start: self.start || other.start,
            stop: self.stop || other.stop,
            arm: self.arm || other.arm,
            disarm: self.disarm || other.disarm,
            select: self.select || other.select,
        }
    }
}

/// What one root's code reaches.
struct Reach {
    /// The jobs it starts and the tasks it arms by name, each with its first request.
    requested: BTreeMap<Root, Span>,
    bodies: BTreeSet<BodyId>,
    jobs: BTreeSet<JobId>,
    tasks: BTreeSet<TaskId>,
    programs: BTreeSet<ProgramId>,
    requests: Requests,
    targeted: Targeted,
    stores: BTreeMap<GlobalId, Span>,
    reads: BTreeSet<GlobalId>,
    outputs: BTreeMap<Output, Span>,
}

fn reach(mir: &Mir, facts: &Facts, start: BodyId) -> Reach {
    let mut r = Reach {
        requested: BTreeMap::new(),
        bodies: BTreeSet::new(),
        jobs: BTreeSet::new(),
        tasks: BTreeSet::new(),
        programs: BTreeSet::new(),
        requests: Requests::default(),
        targeted: Targeted::default(),
        stores: BTreeMap::new(),
        reads: BTreeSet::new(),
        outputs: BTreeMap::new(),
    };
    // An `exit` goes to the arm of every site of its state, but in this root only to those of
    // the `goto … then`s its live code makes: an arm waits here until a live block saves its
    // site. Lowering numbers the same sites (lower::exit_tables).
    let mut arms: Vec<BodyId> = Vec::new();
    let mut made: BTreeSet<(BodyId, SiteIdx)> = BTreeSet::new();
    let mut stack = vec![start];
    loop {
        while let Some(id) = stack.pop() {
            if let Some(of) = mir.bodies[id].arm_of
                && !made.contains(&(of.state, of.site))
            {
                arms.push(id);
                continue;
            }
            if !r.bodies.insert(id) {
                continue;
            }
            for (block, b) in mir.bodies[id].blocks.iter_enumerated() {
                if !facts.live(id, block) {
                    continue;
                }
                for op in b.operands() {
                    if let Operand::Const(Const::Site(state, site)) = op {
                        made.insert((state, site));
                    }
                }
                for stmt in &b.stmts {
                    match stmt {
                        // A command is reported at the call of the sub that makes it, such
                        // as `$dps::engine_on`, which the walk reaches next.
                        Stmt::Call { callee, .. } => {
                            let commands = mir.bodies[*callee].blocks.iter().flat_map(|b| &b.stmts);
                            for output in commands.filter_map(Output::commanded) {
                                r.outputs.entry(output).or_insert(stmt.span());
                            }
                            stack.push(*callee);
                        }
                        Stmt::Asm { .. } => {
                            if let Some(output) = Output::commanded(stmt) {
                                r.outputs.entry(output).or_insert(stmt.span());
                            }
                        }
                        Stmt::Request { request, target, span } => {
                            if let (Request::Start, Operand::Const(Const::Job(job))) = (request, target) {
                                r.requested.entry(Root::Job(*job)).or_insert(*span);
                            }
                            note(stmt, &mut r.requests, &mut r.targeted);
                        }
                        Stmt::Arm { task, span, .. } => {
                            if let Operand::Const(Const::Task(task)) = task {
                                r.requested.entry(Root::Task(*task)).or_insert(*span);
                            }
                            note(stmt, &mut r.requests, &mut r.targeted);
                        }
                        Stmt::StoreGlobal { global, span, .. } => {
                            r.stores.entry(*global).or_insert(*span);
                        }
                        Stmt::Assign {
                            rv: Rvalue::Global(global),
                            ..
                        } => {
                            r.reads.insert(*global);
                        }
                        _ => {}
                    }
                }
                if let Terminator::GotoState { state, .. } = b.term {
                    stack.push(state);
                }
                for op in b.operands() {
                    match op {
                        Operand::Const(Const::Job(job)) => {
                            r.jobs.insert(job);
                        }
                        Operand::Const(Const::Task(task)) => {
                            r.tasks.insert(task);
                        }
                        Operand::Const(Const::Program(program)) => {
                            r.programs.insert(program);
                        }
                        _ => {}
                    }
                }
            }
        }
        let (ready, waiting): (Vec<BodyId>, Vec<BodyId>) = arms
            .drain(..)
            .partition(|&arm| mir.bodies[arm].arm_of.is_some_and(|of| made.contains(&(of.state, of.site))));
        arms = waiting;
        if ready.is_empty() {
            return r;
        }
        stack = ready;
    }
}

/// Records the request `stmt` makes, if it makes one: its kind, and its target when that's a
/// constant, or in `t.other` that it may name any row.
fn note(stmt: &Stmt, requests: &mut Requests, t: &mut Targeted) {
    match stmt {
        Stmt::Request { request, target, .. } => {
            *requests.of(*request) = true;
            match (request, target) {
                (Request::Start, Operand::Const(Const::Job(job))) => _ = t.start.insert(*job),
                (Request::Stop, Operand::Const(Const::Job(job))) => _ = t.stop.insert(*job),
                (Request::Disarm, Operand::Const(Const::Task(task))) => _ = t.disarm.insert(*task),
                (Request::Select, _) => {}
                _ => *t.other.of(*request) = true,
            }
        }
        Stmt::Arm { task, .. } => {
            requests.arm = true;
            if let Operand::Const(Const::Task(task)) = task {
                t.arm.insert(*task);
            } else {
                t.other.arm = true;
            }
        }
        _ => {}
    }
}

/// What `body`'s live code and the subs it calls stage, but not the states it goes to: what can
/// be pending at its saves, since a state or a run starts with no requests made, and each save
/// applies what was made before it.
fn staged(mir: &Mir, facts: &Facts, body: BodyId) -> (Requests, Targeted) {
    let (mut requests, mut targeted) = (Requests::default(), Targeted::default());
    let mut seen = BTreeSet::new();
    let mut stack = vec![body];
    while let Some(id) = stack.pop() {
        if !seen.insert(id) {
            continue;
        }
        for (block, b) in mir.bodies[id].blocks.iter_enumerated() {
            if !facts.live(id, block) {
                continue;
            }
            for stmt in &b.stmts {
                if let Stmt::Call { callee, .. } = stmt {
                    stack.push(*callee);
                }
                note(stmt, &mut requests, &mut targeted);
            }
        }
    }
    (requests, targeted)
}

/// A job or a task, while the roots are being found.
#[derive(Clone, Copy, PartialEq, Eq, Hash, PartialOrd, Ord)]
enum Root {
    Job(JobId),
    Task(TaskId),
}

impl Roots {
    #[must_use]
    pub fn find(mir: &Mir, facts: &Facts) -> Roots {
        let mut reached: HashMap<Root, Reach> = HashMap::new();
        let mut selectable: BTreeSet<ProgramId> = BTreeSet::new();
        // `DSKY` is a root of every program: KEYRUPT1 and T4RUPT start it by its fixed row.
        let mut work = vec![Root::Job(mir.dsky), Root::Job(mir.main)];
        // A named program's roots are roots, and so is its `abort` and what that lists.
        let mut named = vec![mir.idle];
        loop {
            while let Some(program) = named.pop() {
                if selectable.insert(program) {
                    let p = &mir.programs[program];
                    work.extend(p.jobs.iter().map(|&j| Root::Job(j)));
                    work.extend(p.tasks.iter().map(|&t| Root::Task(t)));
                    named.push(p.abort);
                }
            }
            let Some(root) = work.pop() else {
                break;
            };
            if reached.contains_key(&root) {
                continue;
            }
            let start = match root {
                Root::Job(job) => mir.jobs[job].start,
                Root::Task(task) => mir.tasks[task].run,
            };
            let r = reach(mir, facts, start);
            work.extend(r.jobs.iter().map(|&j| Root::Job(j)));
            work.extend(r.tasks.iter().map(|&t| Root::Task(t)));
            named.extend(r.programs.iter().copied());
            reached.insert(root, r);
        }
        selectable.remove(&mir.idle);
        let programs: Vec<ProgramId> = std::iter::once(mir.idle).chain(selectable).collect();
        let mut others: Vec<JobId> = reached
            .keys()
            .filter_map(|&r| match r {
                Root::Job(j) if j != mir.main && j != mir.dsky => Some(j),
                _ => None,
            })
            .collect();
        others.sort();
        let jobs: Vec<JobId> = [mir.main, mir.dsky].into_iter().chain(others).collect();
        let mut tasks: Vec<TaskId> = reached
            .keys()
            .filter_map(|&r| match r {
                Root::Task(t) => Some(t),
                Root::Job(_) => None,
            })
            .collect();
        // The T5 tasks last, for T5RUPT's round (runtime/adapted/t5disp.agc).
        tasks.sort_by_key(|&t| (mir.tasks[t].timer == crate::hir::Timer::T5, t));
        let job_index: HashMap<JobId, usize> = jobs.iter().enumerate().map(|(i, &j)| (j, i)).collect();
        let task_index: HashMap<TaskId, usize> = tasks.iter().enumerate().map(|(i, &t)| (t, i)).collect();
        let named = |rs: &[&Reach]| Reached {
            bodies: rs
                .iter()
                .flat_map(|r| r.bodies.iter().copied())
                .collect::<BTreeSet<_>>()
                .into_iter()
                .collect(),
            jobs: rs
                .iter()
                .flat_map(|r| r.jobs.iter().map(|j| job_index[j]))
                .collect::<BTreeSet<_>>()
                .into_iter()
                .collect(),
            tasks: rs
                .iter()
                .flat_map(|r| r.tasks.iter().map(|t| task_index[t]))
                .collect::<BTreeSet<_>>()
                .into_iter()
                .collect(),
            requests: rs.iter().fold(Requests::default(), |a, r| a.union(r.requests)),
            targets: {
                let jobs = |of: fn(&Targeted) -> &BTreeSet<JobId>, other: fn(Requests) -> bool| -> Vec<usize> {
                    rs.iter()
                        .flat_map(|r| if other(r.targeted.other) { &r.jobs } else { of(&r.targeted) })
                        .map(|j| job_index[j])
                        .collect::<BTreeSet<_>>()
                        .into_iter()
                        .collect()
                };
                let tasks = |of: fn(&Targeted) -> &BTreeSet<TaskId>, other: fn(Requests) -> bool| -> Vec<usize> {
                    rs.iter()
                        .flat_map(|r| if other(r.targeted.other) { &r.tasks } else { of(&r.targeted) })
                        .map(|t| task_index[t])
                        .collect::<BTreeSet<_>>()
                        .into_iter()
                        .collect()
                };
                Targets {
                    start: jobs(|t| &t.start, |o| o.start),
                    stop: jobs(|t| &t.stop, |o| o.stop),
                    arm: tasks(|t| &t.arm, |o| o.arm),
                    disarm: tasks(|t| &t.disarm, |o| o.disarm),
                }
            },
        };
        let job_reach: Vec<&Reach> = jobs.iter().map(|&j| &reached[&Root::Job(j)]).collect();
        let task_reach: Vec<&Reach> = tasks.iter().map(|&t| &reached[&Root::Task(t)]).collect();
        let mut contexts: Vec<Reached> = job_reach.iter().map(|&r| named(&[r])).collect();
        if !tasks.is_empty() {
            contexts.push(named(&task_reach));
        }
        let task_reached = task_reach.iter().map(|&r| named(&[r])).collect();
        let staged = reached
            .values()
            .flat_map(|r| r.bodies.iter().copied())
            .collect::<BTreeSet<_>>()
            .into_iter()
            .map(|body| {
                let (requests, t) = staged(mir, facts, body);
                let jobs = |set: &BTreeSet<JobId>, other: bool| (!other).then(|| set.iter().map(|j| job_index[j]).collect());
                let tasks = |set: &BTreeSet<TaskId>, other: bool| (!other).then(|| set.iter().map(|t| task_index[t]).collect());
                let s = Staged {
                    requests,
                    start: jobs(&t.start, t.other.start),
                    stop: jobs(&t.stop, t.other.stop),
                    arm: tasks(&t.arm, t.other.arm),
                    disarm: tasks(&t.disarm, t.other.disarm),
                };
                (body, s)
            })
            .collect();
        let writer = |root: &Root| match root {
            Root::Job(j) => Writer::Job(job_index[j]),
            Root::Task(t) => Writer::Task(task_index[t]),
        };
        Roots {
            stores: job_reach.iter().chain(&task_reach).map(|r| r.stores.clone()).collect(),
            reads: job_reach.iter().chain(&task_reach).map(|r| r.reads.clone()).collect(),
            outputs: job_reach.iter().chain(&task_reach).map(|r| r.outputs.clone()).collect(),
            requested: job_reach
                .iter()
                .chain(&task_reach)
                .map(|r| r.requested.iter().map(|(root, &at)| (writer(root), at)).collect())
                .collect(),
            named: job_reach.iter().chain(&task_reach).map(|r| r.programs.clone()).collect(),
            staged,
            contexts,
            task_reached,
            jobs,
            tasks,
            programs,
        }
    }

    /// The contexts: each job's, then the interrupt context if there are tasks.
    pub fn contexts(&self) -> impl Iterator<Item = Context> + '_ {
        (0..self.jobs.len())
            .map(Context::Job)
            .chain((!self.tasks.is_empty()).then_some(Context::Interrupt))
    }

    /// What `context`'s code reaches.
    #[must_use]
    pub fn reached(&self, context: Context) -> &Reached {
        match context {
            Context::Job(i) => &self.contexts[i],
            Context::Interrupt => self
                .contexts
                .get(self.jobs.len())
                .expect("a program with tasks has an interrupt context"),
        }
    }

    /// What task `i`'s own code reaches, by index into [`Roots::tasks`]: of the interrupt
    /// context's, the part its end save applies.
    #[must_use]
    pub fn task_reached(&self, i: usize) -> &Reached {
        &self.task_reached[i]
    }

    /// What `body`, a body some root reaches, stages before its saves.
    #[must_use]
    pub fn staged(&self, body: BodyId) -> &Staged {
        &self.staged[&body]
    }

    /// Every root: each job, then each task.
    fn every_root(&self) -> impl Iterator<Item = Writer> + '_ {
        (0..self.jobs.len())
            .map(Writer::Job)
            .chain((0..self.tasks.len()).map(Writer::Task))
    }

    /// The module-level `var`s `writer`'s code stores to, each with its first store.
    #[must_use]
    pub fn stores(&self, writer: Writer) -> &BTreeMap<GlobalId, Span> {
        match writer {
            Writer::Job(i) => &self.stores[i],
            Writer::Task(i) => &self.stores[self.jobs.len() + i],
        }
    }

    /// The programs `writer`'s code names: the ones it may select.
    #[must_use]
    pub fn names(&self, writer: Writer) -> &BTreeSet<ProgramId> {
        &self.named[self.slot(writer)]
    }

    /// Whether `writer`'s code reads or stores to `global`.
    #[must_use]
    pub fn touches(&self, writer: Writer, global: GlobalId) -> bool {
        let i = match writer {
            Writer::Job(i) => i,
            Writer::Task(i) => self.jobs.len() + i,
        };
        self.stores[i].contains_key(&global) || self.reads[i].contains(&global)
    }

    /// Whether any root's code reads or stores to `global`: one none does takes no erasable.
    #[must_use]
    pub fn touched(&self, global: GlobalId) -> bool {
        self.every_root().any(|w| self.touches(w, global))
    }

    /// The roots that store to `global`, jobs then tasks: [`Roots::check_writers`] has kept them
    /// to one in each program, and to all jobs or all tasks, so they share its working copy.
    pub fn writers(&self, global: GlobalId) -> impl Iterator<Item = Writer> + '_ {
        self.every_root().filter(move |&w| self.stores(w).contains_key(&global))
    }

    /// Whether `writer` stores to any module-level `var`, so that its saves publish them.
    #[must_use]
    pub fn writes(&self, writer: Writer) -> bool {
        !self.stores(writer).is_empty()
    }

    /// Reports each module-level `var` that two roots' code stores to (E0905), and each over two
    /// words that a task's does (E0919).
    pub fn check_writers(&self, mir: &Mir, types: &Types, interner: &Interner, diagnostics: &mut Diagnostics) {
        for (g, global) in mir.globals.iter_enumerated() {
            let words = types.words(global.ty);
            if let Some((Writer::Task(i), &at)) = self.every_root().find_map(|w| Some((w, self.stores(w).get(&g)?)))
                && words > 2
            {
                let name = interner.get(global.name);
                let task = interner.get(mir.tasks[self.tasks[i]].name);
                diagnostics.emit(
                    Diagnostic::error(
                        Code::TaskVarTooLong,
                        format!("task `{task}` stores to `{name}`, which is {words} words"),
                        at,
                        format!("`{task}` stores to it here"),
                    )
                    .with_secondary(global.span, format!("`{name}` is declared here"))
                    .with_note(
                        "a job reads a task's `var` with one `DCA`, which a task's save can't come between: \
                         two words at most",
                    )
                    .with_help("store it in a job, or split it into `var`s of a word or two"),
                );
            }
            let writers: Vec<(Writer, Span)> = self
                .every_root()
                .filter_map(|w| Some((w, *self.stores(w).get(&g)?)))
                .collect();
            let clash = writers.iter().enumerate().find_map(|(i, &(first, at))| {
                writers[i + 1..].iter().find_map(|&(second, again)| {
                    let why = self.together(mir, interner, first, second)?;
                    Some((first, at, second, again, why))
                })
            });
            let Some((first, at, second, again, why)) = clash else {
                continue;
            };
            let name = interner.get(global.name);
            let root = |w: Writer| self.name(mir, interner, w);
            diagnostics.emit(
                Diagnostic::error(
                    Code::TwoWriters,
                    format!("`{name}` is stored to by both `{}` and `{}`{why}", root(first), root(second)),
                    again,
                    format!("`{}` stores to it here", root(second)),
                )
                .with_secondary(at, format!("`{}` stores to it here", root(first)))
                .with_secondary(global.span, format!("`{name}` is declared here"))
                .with_note(
                    "a module-level `var` has one writer in each program, and its writers are all jobs or all tasks: \
                     the others read what its saves commit",
                )
                .with_help(format!(
                    "let one of them store to `{name}`, or list them in programs that never run together"
                )),
            );
        }
    }

    /// How a diagnostic names `w`.
    fn name<'i>(&self, mir: &Mir, interner: &'i Interner, w: Writer) -> &'i str {
        match w {
            Writer::Job(i) => interner.get(mir.jobs[self.jobs[i]].name),
            Writer::Task(i) => interner.get(mir.tasks[self.tasks[i]].name),
        }
    }

    /// Why `a` and `b` can't both write one `var`, as the end of E0905's message, or `None` if
    /// they can. A root some program lists runs only while one of those is selected: a select
    /// stops it, with its uncommitted stores, in the save that starts the next program's roots,
    /// and a start of it is refused in another. So two jobs that no program lists both of never
    /// run together, and share the `var`'s one working copy, each entry loading it from what the
    /// last save committed. A root in no program, `MAIN` among them, runs in every program. A
    /// job and a task never share a writer's copy: a task in the interrupt context reads and
    /// loads the copy the tasks share, which would be the job's.
    fn together(&self, mir: &Mir, interner: &Interner, a: Writer, b: Writer) -> Option<String> {
        if matches!(a, Writer::Job(_)) != matches!(b, Writer::Job(_)) {
            return Some(", a job and a task".to_string());
        }
        let (in_a, in_b) = (self.listing(mir, a), self.listing(mir, b));
        if let Some(w) = [a, b].into_iter().find(|&w| self.listing(mir, w).is_empty()) {
            // With no programs but `P00`, every root is in none, which goes without saying.
            if self.programs.len() == 1 {
                return Some(String::new());
            }
            return Some(format!(
                ", and `{}` is in no program, so runs in every one",
                self.name(mir, interner, w)
            ));
        }
        let &row = in_a.intersection(&in_b).next()?;
        Some(format!(
            ", which `{}` lists",
            interner.get(mir.programs[self.programs[row]].name)
        ))
    }

    /// Whether program `p` lists `writer`.
    fn lists(&self, mir: &Mir, p: ProgramId, writer: Writer) -> bool {
        match writer {
            Writer::Job(i) => mir.programs[p].jobs.contains(&self.jobs[i]),
            Writer::Task(i) => mir.programs[p].tasks.contains(&self.tasks[i]),
        }
    }

    /// Reports each output two roots of one program command (E0905), and each a root in no
    /// program commands (E0917).
    pub fn check_outputs(&self, mir: &Mir, interner: &Interner, diagnostics: &mut Diagnostics) {
        let root = |w: Writer| match w {
            Writer::Job(i) => interner.get(mir.jobs[self.jobs[i]].name),
            Writer::Task(i) => interner.get(mir.tasks[self.tasks[i]].name),
        };
        let commands = |w: Writer| match w {
            Writer::Job(i) => &self.outputs[i],
            Writer::Task(i) => &self.outputs[self.jobs.len() + i],
        };
        for w in self.every_root() {
            if self.programs.iter().any(|&p| self.lists(mir, p, w)) {
                continue;
            }
            for (output, &at) in commands(w) {
                diagnostics.emit(
                    Diagnostic::error(
                        Code::OutputOutsidePrograms,
                        format!("`{}` commands {}, but no program lists it", root(w), output.describe()),
                        at,
                        format!("`{}` commands it here", root(w)),
                    )
                    .with_note("no abort program would make the output safe, and an abort doesn't stop a root in no program")
                    .with_help("command it from a job or task that a program lists"),
                );
            }
        }
        for &p in &self.programs {
            let mut reported: BTreeSet<Output> = BTreeSet::new();
            let listed: Vec<Writer> = self.every_root().filter(|&w| self.lists(mir, p, w)).collect();
            for (i, &first) in listed.iter().enumerate() {
                for &second in &listed[i + 1..] {
                    for (&output, &at) in commands(first) {
                        let Some(&again) = commands(second).get(&output) else {
                            continue;
                        };
                        if !reported.insert(output) {
                            continue;
                        }
                        let program = interner.get(mir.programs[p].name);
                        diagnostics.emit(
                            Diagnostic::error(
                                Code::TwoWriters,
                                format!(
                                    "{} is commanded by both `{}` and `{}`, which `{program}` lists",
                                    output.describe(),
                                    root(first),
                                    root(second)
                                ),
                                again,
                                format!("`{}` commands it here", root(second)),
                            )
                            .with_secondary(at, format!("`{}` commands it here", root(first)))
                            .with_note("an output has one writer in each program, so its abort program's job is the only one making it safe")
                            .with_help(format!("let one of them command it, or take one out of `{program}`")),
                        );
                    }
                }
            }
        }
    }

    /// Where `writer`'s entries are in the per-root lists: each job's, then each task's.
    fn slot(&self, writer: Writer) -> usize {
        match writer {
            Writer::Job(i) => i,
            Writer::Task(i) => self.jobs.len() + i,
        }
    }

    /// The program rows that list `writer`.
    fn listing(&self, mir: &Mir, writer: Writer) -> BTreeSet<usize> {
        (0..self.programs.len())
            .filter(|&row| self.lists(mir, self.programs[row], writer))
            .collect()
    }

    /// Reports each start of a job and arm of a task by name that the runtime refuses every time
    /// (E0918): a root some program lists starts or arms only while one of those is selected,
    /// and the caller runs only while a program that lists it is selected, unless no program
    /// does, or its own save selects a program. With none of those in common, the request never
    /// takes.
    pub fn check_refusals(&self, mir: &Mir, interner: &Interner, diagnostics: &mut Diagnostics) {
        let root = |w: Writer| match w {
            Writer::Job(i) => interner.get(mir.jobs[self.jobs[i]].name),
            Writer::Task(i) => interner.get(mir.tasks[self.tasks[i]].name),
        };
        for caller in self.every_root() {
            let mut runs = self.listing(mir, caller);
            if runs.is_empty() {
                continue;
            }
            runs.extend(self.named[self.slot(caller)].iter().filter_map(|&p| self.program_index(p)));
            for (&target, &at) in &self.requested[self.slot(caller)] {
                let listed = self.listing(mir, target);
                if listed.is_empty() || !listed.is_disjoint(&runs) {
                    continue;
                }
                let (verb, noun) = match target {
                    Writer::Job(_) => ("starts", "a start"),
                    Writer::Task(_) => ("arms", "an arm"),
                };
                let names = |rows: &BTreeSet<usize>| {
                    rows.iter()
                        .map(|&row| format!("`{}`", interner.get(mir.programs[self.programs[row]].name)))
                        .collect::<Vec<_>>()
                        .join(", ")
                };
                diagnostics.emit(
                    Diagnostic::error(
                        Code::AlwaysRefused,
                        format!(
                            "`{}` {verb} `{}`, which no program it runs in lists",
                            root(caller),
                            root(target)
                        ),
                        at,
                        format!("refused every time: `{}` runs only in {}", root(caller), names(&runs)),
                    )
                    .with_note(format!(
                        "{noun} of a root some program lists takes only while one of those is selected: `{}` is in {}",
                        root(target),
                        names(&listed)
                    ))
                    .with_help(format!(
                        "list `{}` in a program `{}` runs in, or select one of its programs first",
                        root(target),
                        root(caller)
                    )),
                );
            }
        }
    }

    /// Reports each `@asm RELINT` that a task's code reaches (E0909).
    pub fn check_interrupt_code(&self, mir: &Mir, types: &Types, interner: &Interner, diagnostics: &mut Diagnostics) {
        if self.tasks.is_empty() {
            return;
        }
        for &id in &self.reached(Context::Interrupt).bodies {
            for b in mir.bodies[id].blocks.iter() {
                for stmt in &b.stmts {
                    if let Some(op) = mir.bodies[id].interprets(stmt, types) {
                        diagnostics.emit(
                            Diagnostic::error(
                                Code::InterpreterInInterrupt,
                                format!("{op} in code a task reaches"),
                                stmt.span(),
                                format!(
                                    "this runs on the interpreter, and `{}` is reached from a task's `run`",
                                    interner.get(mir.bodies[id].name)
                                ),
                            )
                            .with_note(
                                "a task runs in T3RUPT, inhibited, and the interpreter is the interrupted job's: it would use and switch away that job's state",
                            )
                            .with_help("compute it in a job and publish it through a `var`; `dp` times an `sp` runs in a task"),
                        );
                    }
                    if let Stmt::Asm {
                        op: Op::Relint, span, ..
                    } = stmt
                    {
                        diagnostics.emit(
                            Diagnostic::error(
                                Code::RelintInInterrupt,
                                "`RELINT` in code a task reaches",
                                *span,
                                format!("`{}` is reached from a task's `run`", interner.get(mir.bodies[id].name)),
                            )
                            .with_note("a task runs in T3RUPT, with interrupts inhibited until it ends: interrupts don't nest")
                            .with_help("leave interrupts to the runtime in code a task can reach"),
                        );
                    }
                }
            }
        }
    }

    /// The job root `job` is, if it's one.
    #[must_use]
    pub fn index(&self, job: JobId) -> Option<usize> {
        self.jobs.iter().position(|&j| j == job)
    }

    /// The row of the program table `program` has, if it can be selected.
    #[must_use]
    pub fn program_index(&self, program: ProgramId) -> Option<usize> {
        self.programs.iter().position(|&p| p == program)
    }

    /// The task root `task` is, if it's one.
    #[must_use]
    pub fn task_index(&self, task: TaskId) -> Option<usize> {
        self.tasks.iter().position(|&t| t == task)
    }
}
/// The requests of named jobs a body may make, each with where it's made first.
type Made = BTreeMap<(Request, JobId), Span>;

/// Reports each job that a state or a task's `run` may both start and stop by name before one
/// save (E0904): a state's `goto` or `done`, a task's end. A call counts as every request its sub
/// may make.
pub fn check_requests(mir: &Mir, facts: &Facts, interner: &Interner, diagnostics: &mut Diagnostics) {
    // What each sub may request, wherever it's called: no recursion, so this ends.
    let mut subs: IndexVec<BodyId, Made> = mir.bodies.iter().map(|_| Made::new()).collect();
    let mut changed = true;
    while changed {
        changed = false;
        for (id, body) in mir.bodies.iter_enumerated() {
            if body.kind != BodyKind::Sub {
                continue;
            }
            let mut made = Made::new();
            for (block, b) in body.blocks.iter_enumerated() {
                if facts.live(id, block) {
                    for stmt in &b.stmts {
                        add(&mut made, stmt, &subs);
                    }
                }
            }
            if made.len() != subs[id].len() {
                subs[id] = made;
                changed = true;
            }
        }
    }
    for (id, body) in mir.bodies.iter_enumerated() {
        if matches!(body.kind, BodyKind::State | BodyKind::Run) {
            check_state(mir, facts, id, body, &subs, interner, diagnostics);
            check_arms(mir, facts, id, interner, diagnostics);
        }
    }
}

fn add(made: &mut Made, stmt: &Stmt, subs: &IndexVec<BodyId, Made>) {
    match stmt {
        Stmt::Request {
            request,
            target: Operand::Const(Const::Job(job)),
            span,
        } => {
            made.entry((*request, *job)).or_insert(*span);
        }
        Stmt::Call { callee, span, .. } => {
            for &key in subs[*callee].keys() {
                made.entry(key).or_insert(*span);
            }
        }
        _ => {}
    }
}

fn check_state(
    mir: &Mir,
    facts: &Facts,
    id: BodyId,
    body: &Body,
    subs: &IndexVec<BodyId, Made>,
    interner: &Interner,
    diagnostics: &mut Diagnostics,
) {
    // What may have been requested by the start of each block, since the state's entry.
    let mut entry: IndexVec<BlockId, Option<Made>> = body.blocks.iter().map(|_| None).collect();
    entry[BlockId::new(0)] = Some(Made::new());
    let mut work = vec![BlockId::new(0)];
    let mut reported = BTreeSet::new();
    while let Some(block) = work.pop() {
        let mut made = entry[block].clone().expect("a block on the list has an entry");
        let b = &body.blocks[block];
        for stmt in &b.stmts {
            add(&mut made, stmt, subs);
        }
        let saves = match b.term {
            Terminator::GotoState { .. } | Terminator::Done { .. } => true,
            Terminator::Return { .. } => body.kind == BodyKind::Run,
            _ => false,
        };
        if saves {
            for (&(request, job), &stop) in &made {
                if request == Request::Stop
                    && let Some(&start) = made.get(&(Request::Start, job))
                    && reported.insert(job)
                {
                    diagnostics.emit(start_and_stop(mir, interner, job, start, stop, b.term.span()));
                }
            }
        }
        let next = match facts.decided(id, block) {
            Some(only) => vec![only],
            None => b.term.successors(),
        };
        for to in next {
            let first = entry[to].is_none();
            let known = entry[to].get_or_insert_with(Made::new);
            let before = known.len();
            for (&key, &span) in &made {
                known.entry(key).or_insert(span);
            }
            if first || known.len() != before {
                work.push(to);
            }
        }
    }
}

fn start_and_stop(mir: &Mir, interner: &Interner, job: JobId, start: Span, stop: Span, save: Span) -> Diagnostic {
    let name = interner.get(mir.jobs[job].name);
    Diagnostic::error(
        Code::StartAndStop,
        format!("`{name}` may be both started and stopped before one save"),
        stop,
        "stopped here",
    )
    .with_secondary(start, "and started here")
    .with_secondary(save, "before this save, which would apply both")
    .with_note("a save applies its stops before its starts, so the job would only start")
    .with_help("start it in one state and stop it in another, so that each save does one")
}

/// Where a task's arms and disarms stand on one path since a state's entry. No stand is no arm.
#[derive(Clone, Copy, PartialEq, Eq)]
enum Stand {
    /// Its last request was an arm.
    Armed(Span),
    /// A disarm came after the arm, which the save would apply all the same.
    Undone { arm: Span, disarm: Span },
}

/// The stands each task may have, over the paths that reach a point.
type Stands = BTreeMap<TaskId, Vec<Stand>>;

/// Adds `from`'s stands to `into`'s, saying whether that added any.
fn join(into: &mut Stands, from: &Stands) -> bool {
    let mut changed = false;
    for (&task, stands) in from {
        let known = into.entry(task).or_default();
        for &stand in stands {
            if !known.contains(&stand) {
                known.push(stand);
                changed = true;
            }
        }
    }
    changed
}

/// Reports each task that a state or a task's `run` may disarm after arming it, before one save
/// (E0910). It follows calls into their subs, with the tasks their handle parameters name.
fn check_arms(mir: &Mir, facts: &Facts, id: BodyId, interner: &Interner, diagnostics: &mut Diagnostics) {
    let mut reported = BTreeSet::new();
    walk_arms(mir, facts, id, Stands::new(), &[], None, &mut |stands, save| {
        for (&task, stands) in stands {
            for stand in stands {
                if let &Stand::Undone { arm, disarm } = stand
                    && reported.insert(task)
                {
                    diagnostics.emit(arm_and_disarm(mir, interner, task, arm, disarm, save));
                }
            }
        }
    });
}

/// The stands at `id`'s returns, from `entry` at its start, calling `save` with the stands at
/// each save. `handles` are the tasks its parameters name, where they're known; `call` is the
/// call in the state that got here, which stands for every request made under it.
fn walk_arms(
    mir: &Mir,
    facts: &Facts,
    id: BodyId,
    entry: Stands,
    handles: &[Option<TaskId>],
    call: Option<Span>,
    save: &mut dyn FnMut(&Stands, Span),
) -> Stands {
    let body = &mir.bodies[id];
    let task = |op: &Operand| match *op {
        Operand::Const(Const::Task(task)) => Some(task),
        Operand::Slot(slot) => handles.get(slot.index()).copied().flatten(),
        _ => None,
    };
    let mut at: IndexVec<BlockId, Option<Stands>> = body.blocks.iter().map(|_| None).collect();
    at[BlockId::new(0)] = Some(entry);
    let mut work = vec![BlockId::new(0)];
    let mut out = Stands::new();
    while let Some(block) = work.pop() {
        let mut stands = at[block].clone().expect("a block on the list has stands");
        let b = &body.blocks[block];
        for stmt in &b.stmts {
            match stmt {
                Stmt::Arm { task: op, span, .. } => {
                    if let Some(t) = task(op) {
                        stands.insert(t, vec![Stand::Armed(call.unwrap_or(*span))]);
                    }
                }
                Stmt::Request {
                    request: Request::Disarm,
                    target,
                    span,
                } => {
                    if let Some(t) = task(target)
                        && let Some(known) = stands.get_mut(&t)
                    {
                        let mut undone = Vec::new();
                        for &stand in known.iter() {
                            let stand = match stand {
                                Stand::Armed(arm) => Stand::Undone {
                                    arm,
                                    disarm: call.unwrap_or(*span),
                                },
                                undone => undone,
                            };
                            if !undone.contains(&stand) {
                                undone.push(stand);
                            }
                        }
                        *known = undone;
                    }
                }
                Stmt::Call { callee, args, span, .. } => {
                    let named: Vec<Option<TaskId>> = args.iter().map(task).collect();
                    stands = walk_arms(mir, facts, *callee, stands, &named, Some(call.unwrap_or(*span)), save);
                }
                _ => {}
            }
        }
        match b.term {
            Terminator::GotoState { .. } | Terminator::Done { .. } => save(&stands, b.term.span()),
            Terminator::Return { .. } if body.kind == BodyKind::Run => save(&stands, b.term.span()),
            Terminator::Return { .. } => {
                join(&mut out, &stands);
            }
            _ => {}
        }
        let next = match facts.decided(id, block) {
            Some(only) => vec![only],
            None => b.term.successors(),
        };
        for to in next {
            let first = at[to].is_none();
            let known = at[to].get_or_insert_with(Stands::new);
            if join(known, &stands) || first {
                work.push(to);
            }
        }
    }
    out
}

fn arm_and_disarm(mir: &Mir, interner: &Interner, task: TaskId, arm: Span, disarm: Span, save: Span) -> Diagnostic {
    let name = interner.get(mir.tasks[task].name);
    Diagnostic::error(
        Code::ArmAndDisarm,
        format!("`{name}` may be disarmed after it's armed, before one save"),
        disarm,
        "disarmed here",
    )
    .with_secondary(arm, "after it's armed here")
    .with_secondary(save, "before this save, which would apply both")
    .with_note("a save applies its disarms before its arms, so the task would stay armed")
    .with_help("arm it in one state and disarm it in another, or don't arm it before this save")
}
