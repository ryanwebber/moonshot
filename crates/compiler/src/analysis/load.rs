//! The load check (load.md 6 and 7): how much of the CPU each root takes in the worst case, and
//! each program's sum, against its `load_limit`.
//!
//! A job's share is its activations' WCET (`Timing::activations`) times how often they come:
//! its starts, from its requesters' rates, and its wakes, from its sleeps' least gaps. Each
//! start can bring one wake of its own (the first wake after a start comes as little as 1 cs
//! short), so a job with starts `S` and a least gap `d` is released `2S + 1/d` times a cs at
//! most. Every release pays two switches, the first carrying the dispatch into it, which its
//! activation counts too and the share counts once. That's simpler than load.md 6.6's cycle
//! ratio, and looser, and sound: an activation is never longer than the longest one from its kind of
//! release, and two releases of a job are never closer than its least gap, but for the wake a
//! start brings.
//!
//! A job's requests and selects come once an activation from each state on a cycle of its
//! states, and once a start from each state off every cycle, which a start passes once at most.
//!
//! A task's share is its run, at the `TASKNEXT` steps its response gives it (load.md 8.4),
//! T3RUPT's way in for it and T3RUPT itself, times its rate: its `every`, plus its arms'. The
//! interrupts and the counters take their own share; a program's
//! `background` is the rest.
//!
//! What this can't bound is a finding: an untimed sleep or starts with no rate, and no `period:`
//! (E1003), a `period:` with nothing to declare (E1004), a way round with no sleep in any job
//! but the strictly lowest (E1005), a load over the limit (E1006).

use std::collections::{BTreeMap, BTreeSet};

use syntax::{Code, Diagnostic};

use crate::{
    analysis::{
        ranges::Facts,
        roots::{Context, Roots, Writer},
        wcet::{STEPS, SegmentKind, Start, Timing},
    },
    hir::{Hir, JobId, ProgramId, Request, TaskId},
    interface::{Behaviour, Interface, Items, Rupt},
    lir::Lir,
    mir::{AsmOperand, BodyId, BodyKind, Const, Mir, Operand, Stmt, Terminator},
    symbol::{Interner, Symbol},
};

mod alarms;
mod latency;
mod rta;
#[cfg(test)]
mod tests;

pub use alarms::{Alarms, HANDLER, STRETCH, WATCH};
pub use latency::{Latency, ORDER};
pub use rta::{Bound, Limit, Release, Response, Responses};

/// Thirds of an MCT in a centisecond: 1 cs is 2560/3 MCT.
const CS: f64 = 2560.0;

/// What the load check found.
#[derive(Debug, Clone, PartialEq)]
pub struct Load {
    /// Each job, in `Lir::jobs` order, then each task, in `Lir::tasks` order.
    pub roots: Vec<RootLoad>,
    /// Each program set, `P00`'s first: the roots in no program, then each named program with
    /// them.
    pub programs: Vec<ProgramLoad>,
    /// The interrupts with an `every`, and the counters: in every program's load.
    pub interrupts: f64,
    /// The response times (load.md 8).
    pub responses: Responses,
    /// What the check would report, in the order it found them.
    pub findings: Vec<Diagnostic>,
}

/// One root's share of the CPU.
#[derive(Debug, Clone, PartialEq)]
pub struct RootLoad {
    pub name: Symbol,
    pub kind: RootKind,
    /// What it costs and how often, as the report writes it.
    pub how: String,
    /// Its share of the CPU, `0` to `1` and past: `None` where it can't be bounded.
    pub share: Option<f64>,
    /// The part of it at interrupt level: a task's runs, a job's wakes' T3RUPT work.
    pub interrupt: f64,
}

#[derive(Debug, Clone, Copy, PartialEq, Eq)]
pub enum RootKind {
    Job,
    /// The strictly lowest job, with a way round with no sleep: it takes the slack, and isn't in
    /// the sum.
    Slack,
    /// The job whose code calls the runtime entry with `items` (`<stdlib>`'s DSKY, load.md 15):
    /// a pass each item, at the rates the runtime declares and its requesters'.
    Dsky,
    Task,
}

/// One program's load: its own roots and every root in no program.
#[derive(Debug, Clone, PartialEq)]
pub struct ProgramLoad {
    pub name: Symbol,
    pub limit: u16,
    pub background: u16,
    /// Indices into [`Load::roots`].
    pub roots: Vec<usize>,
    /// Its load, `None` where a root's can't be bounded.
    pub total: Option<f64>,
    /// The part at interrupt level: its tasks, its jobs' wakes, the interrupts and the counters.
    pub interrupt: f64,
}

/// How often something comes, a cs: `None` when nothing bounds it.
type Rate = Option<f64>;

/// The requests a body's code makes, with the subs it calls.
#[derive(Default, Clone)]
struct Makes {
    starts: BTreeSet<JobId>,
    arms: BTreeSet<TaskId>,
    /// A start or an arm whose target isn't a constant: it may be any.
    any_start: bool,
    any_arm: bool,
    select: bool,
    /// The programs its selects name, where the target is a constant; `any_select` where one isn't.
    selected: BTreeSet<ProgramId>,
    any_select: bool,
    /// The jobs its stops name; `any_stop` where a target isn't a constant.
    stops: BTreeSet<JobId>,
    any_stop: bool,
    /// The body's own code can end its job (`done`) in the save that commits what it makes: a
    /// select there stops the job and may start it again, where one in a state that goes on to
    /// another leaves it running, so undisturbed (semantics 9.1).
    ends: bool,
    /// The body's own code ends the test (`goto $tests::pass` or `$tests::fail`): what it stops
    /// then is the test's teardown, not the flight's.
    test_end: bool,
    /// A call of the entry that hands the DSKY job its items (`items:`).
    items: Option<agc::runtime::Symbol>,
    /// A call that brings the DSKY job a round (`dsky_round`).
    dsky_round: bool,
    /// A call that shows a noun in the DSKY job (`dsky_show`).
    dsky_show: bool,
    /// A call that sleeps: the activation ends there, and the job goes on in its next.
    sleeps: bool,
}

/// The DSKY job's costs, in mct, its switches and their dispatch apart: an item's, its pass and the pass that may
/// end the job after it; a round's, which also passes each of the job's other states once.
#[derive(Debug, Clone, Copy)]
struct Dsky {
    items: Items,
    /// `Err` with why one has no bound.
    costs: Result<(u64, u64), &'static str>,
}

/// How many of a job's states may commit a request, as [`Check::job_burst`] splits them: those on a
/// cycle, those off every cycle, and the DSKY job's gated ones. A task's is `(n, 0, 0)`.
type Burst = (u32, u32, u32);

struct Check<'a> {
    hir: &'a Hir,
    mir: &'a Mir,
    lir: &'a Lir,
    roots: &'a Roots,
    timing: &'a Timing,
    interner: &'a Interner,
    makes: BTreeMap<BodyId, Makes>,
    /// The jobs some program lists: what a select may start.
    listed: BTreeSet<usize>,
    /// Each job's least gap between two wakes on a cycle, in cs, `None` if no cycle sleeps.
    gaps: Vec<Option<u32>>,
    /// Each job's sleeps the compiler can't time: whether it has one.
    untimed: Vec<bool>,
    /// Each job's sleeps off every cycle, at most: each sleeps once a start.
    sites: Vec<u32>,
    /// Each job's least sleep, in cs, of all its sleeps, on a cycle or off: `None` where one is
    /// untimed or can be under 2 cs. Its wake entry is one, re-armed only by a sleep after it
    /// fires, so its wakes come at least this less 1 cs apart.
    spacing: Vec<Option<u32>>,
    /// Each job's states on a cycle of its states: those off every cycle run at most once a start.
    cyclic: Vec<BTreeSet<BodyId>>,
    /// The DSKY job's costs, for the job whose code calls the entry with `items`.
    dsky: Vec<Option<Dsky>>,
    /// The DSKY job's states that only a key's answer selecting a program reaches: its
    /// `change_program` and where that goes, short of the states that take items. Pinball gives
    /// that answer at most once each `select` of its `items`, so what they commit comes that often.
    gated: Vec<BTreeSet<BodyId>>,
    /// Each job's most selects in one activation ([`Check::activation_selects`]).
    own_selects: Vec<Option<u32>>,
    /// Each job's least time between two of its releases, in cs, that the check can count on:
    /// where a sleep on a cycle is one it can't time, the `period:` that declares it (the least
    /// time between two releases) or a timed sleep's `spacing`, whichever is less; else `spacing`.
    release_gap: Vec<Option<u32>>,
    /// Each job's starts a cs, worked out once: `Err(())` while it's being worked out.
    starts: BTreeMap<usize, Result<Rate, ()>>,
    tasks: BTreeMap<usize, Result<Rate, ()>>,
    slack: Vec<bool>,
    /// Each program set's interrupts, in `sets` order: at 100% or more (E1006) their latency has no
    /// bound to give.
    filled: Vec<bool>,
    /// Each job's requesters for the response times, worked out once (`rta::bursts`): the
    /// roots, jobs and then tasks, whose states may start it, each with its burst.
    requesters: Vec<Vec<(usize, Burst)>>,
    /// Each task's armers, the same way.
    armers: Vec<Vec<(usize, Burst)>>,
    findings: Vec<Diagnostic>,
}

/// The load of each program. `timing` is the program's, which WCET found; the interrupts'
/// costs are the runtime's [`interface`](crate::interface::interface).
#[must_use]
pub fn check(hir: &Hir, mir: &Mir, facts: &Facts, roots: &Roots, lir: &Lir, timing: &Timing, interner: &Interner) -> Load {
    let interface = crate::interface::interface();
    assert_eq!(lir.jobs.len(), roots.jobs.len(), "LIR has a row for each job");
    let mut c = Check {
        hir,
        mir,
        lir,
        roots,
        timing,
        interner,
        makes: makes(mir, facts),
        listed: lir
            .programs
            .iter()
            .flat_map(|p| &p.jobs)
            .map(|r| usize::from(r.number()) - 1)
            .collect(),
        gaps: Vec::new(),
        untimed: Vec::new(),
        dsky: Vec::new(),
        gated: Vec::new(),
        own_selects: Vec::new(),
        release_gap: Vec::new(),
        sites: Vec::new(),
        spacing: Vec::new(),
        cyclic: Vec::new(),
        starts: BTreeMap::new(),
        tasks: BTreeMap::new(),
        slack: Vec::new(),
        filled: Vec::new(),
        requesters: Vec::new(),
        armers: Vec::new(),
        findings: Vec::new(),
    };
    c.sleeps(facts);
    c.slack = (0..lir.jobs.len()).map(|j| c.is_slack(j)).collect();
    let mut loads: Vec<RootLoad> = (0..lir.jobs.len()).map(|j| c.job(j, interface)).collect();
    loads.extend((0..lir.tasks.len()).map(|t| c.task(t, interface, STEPS)));
    let interrupts = interrupts(interface, c.t5rupt(interface));
    // The program sets first, for the responses; then each task's load at the `TASKNEXT` steps
    // they give it (8.4), and the programs' loads with those.
    let found = c.findings.len();
    let first = c.programs(&loads, interrupts);
    let sets: Vec<(Vec<usize>, u16)> = first.iter().map(|p| (p.roots.clone(), p.background)).collect();
    c.filled = first.iter().map(|p| p.interrupt >= 1.0).collect();
    c.findings.truncate(found);
    let responses = c.responses(interface, &sets);
    let nj = lir.jobs.len();
    for t in 0..lir.tasks.len() {
        loads[nj + t] = c.task(t, interface, responses.steps[t].map_or(1, u64::from));
    }
    let programs = c.programs(&loads, interrupts);
    c.misses(&responses);
    Load {
        roots: loads,
        programs,
        interrupts,
        responses,
        findings: c.findings,
    }
}

/// The share of the interrupts that always come, T5RUPT's at its round `t5`, and of the
/// counters.
#[expect(clippy::cast_precision_loss, reason = "a period is far below 2^52 cs")]
fn interrupts(interface: &Interface, t5: rta::T5Round) -> f64 {
    let mut share = thirds(t5.runs * t5.cost) / (t5.every as f64 * CS);
    for rupt in Rupt::ALL.into_iter().filter(|&r| r != Rupt::T5) {
        let handler = interface.handler(rupt);
        if let Some(every) = handler.every {
            // Its cost at no jobs or tasks: T4RUPT's doesn't grow with them. With a `tick`, its
            // runs by kind (interface::Tick): a `pass` each run, a send's more each other run and
            // the 120 ms run's more each tick.
            let cost = handler.cost.base.get();
            match handler.tick {
                Some(tick) => {
                    share += thirds(tick.pass.get()) / (every as f64 * CS);
                    share += thirds(tick.send.get() - tick.pass.get()) / (2.0 * every as f64 * CS);
                    share += thirds(cost.saturating_sub(tick.send.get())) / (tick.every as f64 * CS);
                }
                None => share += thirds(cost) / (every as f64 * CS),
            }
        }
    }
    let counters = interface.counters();
    share += thirds(counters.cost.get()) * counters.clocks as f64 / (counters.every as f64 * CS);
    share + thirds(counters.cost.get()) / (counters.overflow as f64 * CS)
}

#[expect(clippy::cast_precision_loss, reason = "a WCET is far below 2^52 MCT")]
fn thirds(mct: u64) -> f64 {
    (mct * 3) as f64
}

/// The requests each body makes, with what the subs it calls make, in live code.
fn makes(mir: &Mir, facts: &Facts) -> BTreeMap<BodyId, Makes> {
    let mut own: BTreeMap<BodyId, (Makes, Vec<BodyId>)> = BTreeMap::new();
    for (id, body) in mir.bodies.iter_enumerated() {
        let (m, calls) = own.entry(id).or_default();
        for (block, b) in body.blocks.iter_enumerated() {
            if !facts.live(id, block) {
                continue;
            }
            m.ends |= matches!(b.term, Terminator::Done { .. });
            for stmt in &b.stmts {
                match stmt {
                    Stmt::TestEnd { .. } => m.test_end = true,
                    Stmt::Call { callee, .. } => calls.push(*callee),
                    Stmt::Request { request, target, .. } => match (request, target) {
                        (Request::Start, Operand::Const(Const::Job(job))) => _ = m.starts.insert(*job),
                        (Request::Start, _) => m.any_start = true,
                        (Request::Stop, Operand::Const(Const::Job(job))) => _ = m.stops.insert(*job),
                        (Request::Stop, _) => m.any_stop = true,
                        (Request::Select, Operand::Const(Const::Program(p))) => {
                            m.select = true;
                            m.selected.insert(*p);
                        }
                        (Request::Select, _) => {
                            m.select = true;
                            m.any_select = true;
                        }
                        _ => {}
                    },
                    Stmt::Arm { task, .. } => match task {
                        Operand::Const(Const::Task(task)) => _ = m.arms.insert(*task),
                        _ => m.any_arm = true,
                    },
                    Stmt::Asm {
                        operand: AsmOperand::Runtime(symbol),
                        ..
                    } => {
                        let call = crate::interface::interface().call(*symbol);
                        if call.is_some_and(|c| c.items.is_some()) {
                            m.items = Some(*symbol);
                        }
                        m.dsky_round |= call.is_some_and(|c| c.dsky_round);
                        m.dsky_show |= call.is_some_and(|c| c.dsky_show);
                        m.sleeps |= call.is_some_and(|c| matches!(c.behaviour, Behaviour::Sleeps(_)));
                    }
                    _ => {}
                }
            }
        }
    }
    // With what each sub it calls makes: a sub's requests are its caller's state's.
    let ids: Vec<BodyId> = own.keys().copied().collect();
    let mut all = BTreeMap::new();
    for id in ids {
        let mut m = Makes {
            ends: own[&id].0.ends,
            test_end: own[&id].0.test_end,
            ..Makes::default()
        };
        let mut stack = vec![id];
        let mut seen = BTreeSet::new();
        while let Some(b) = stack.pop() {
            if !seen.insert(b) {
                continue;
            }
            let (made, calls) = &own[&b];
            m.starts.extend(&made.starts);
            m.arms.extend(&made.arms);
            m.any_start |= made.any_start;
            m.any_arm |= made.any_arm;
            m.select |= made.select;
            m.selected.extend(&made.selected);
            m.any_select |= made.any_select;
            m.stops.extend(&made.stops);
            m.any_stop |= made.any_stop;
            m.items = m.items.or(made.items);
            m.dsky_round |= made.dsky_round;
            m.dsky_show |= made.dsky_show;
            m.sleeps |= made.sleeps;
            stack.extend(calls);
        }
        all.insert(id, m);
    }
    all
}

/// A job's states and arms and where each goes: a `goto` to the state, and on to the arm of
/// that `goto … then` when the state exits (load.md 6.2).
struct Graph {
    gotos: BTreeMap<BodyId, Vec<BodyId>>,
    next: BTreeMap<BodyId, Vec<BodyId>>,
    /// The arms of each caller's `goto state … then`, by caller and state.
    arms: BTreeMap<(BodyId, BodyId), Vec<BodyId>>,
}

impl Graph {
    fn of(mir: &Mir, facts: &Facts, reached: &[BodyId]) -> Graph {
        let mut gotos = BTreeMap::new();
        let mut next = BTreeMap::new();
        let mut arms = BTreeMap::new();
        for &id in reached {
            let body = &mir.bodies[id];
            let targets: Vec<BodyId> = body
                .blocks
                .iter_enumerated()
                .filter(|&(block, _)| facts.live(id, block))
                .filter_map(|(_, b)| match b.term {
                    // An `exit` goes on to an arm through a `goto` of it; the arm's caller has
                    // the edge, to its own arm only.
                    Terminator::GotoState { state, .. } if mir.bodies[state].arm_of.is_none() => Some(state),
                    _ => None,
                })
                .collect();
            let mut to = targets.clone();
            for &state in &targets {
                let of_goto: Vec<BodyId> = reached
                    .iter()
                    .copied()
                    .filter(|&arm| {
                        mir.bodies[arm]
                            .arm_of
                            .is_some_and(|of| of.state == state && Some(of.caller) == body.origin)
                    })
                    .collect();
                to.extend(&of_goto);
                arms.insert((id, state), of_goto);
            }
            gotos.insert(id, targets);
            next.insert(id, to);
        }
        Graph { gotos, next, arms }
    }

    /// Whether `caller`'s `goto state` is on a cycle: whether its arms, or the state if it has
    /// none, lead back to `caller`.
    fn goto_on_cycle(&self, caller: BodyId, state: BodyId) -> bool {
        match self.arms.get(&(caller, state)) {
            Some(arms) if !arms.is_empty() => self.leads(arms.clone(), caller),
            _ => self.leads(vec![state], caller),
        }
    }

    /// Whether some path from `body` comes back to it.
    fn on_cycle(&self, body: BodyId) -> bool {
        self.leads(self.next.get(&body).cloned().unwrap_or_default(), body)
    }

    /// Whether some path from `from` reaches `body`.
    fn leads(&self, from: Vec<BodyId>, body: BodyId) -> bool {
        let mut seen = BTreeSet::new();
        let mut stack = from;
        while let Some(b) = stack.pop() {
            if b == body {
                return true;
            }
            if seen.insert(b) {
                stack.extend(self.next.get(&b).into_iter().flatten());
            }
        }
        false
    }
}

impl Check<'_> {
    fn job_name(&self, j: usize) -> &str {
        self.interner.get(self.lir.jobs[j].name)
    }

    /// Each job's least wake gap, and whether it has a sleep the compiler can't time on a cycle
    /// of its states (load.md 6.4): a `wait_until`, a `for:` that can be under 1 cs, or a sleep
    /// in `@asm`. One off every cycle sleeps at most once a start, which `sites` counts.
    fn sleeps(&mut self, facts: &Facts) {
        // The waits' own bodies: their sleep is timed where a `goto wait(for: d)` is.
        let mut waits = BTreeSet::new();
        for body in self.mir.bodies.iter() {
            for w in &body.waits {
                if let Terminator::GotoState { state, .. } = body.blocks[w.block].term {
                    waits.insert(state);
                }
            }
        }
        // A sleep in a body's own code: `Some` with the least gap between two wakes its entries
        // declare (`gap:`), `Some(None)` if one declares none, `None` if it has none.
        let sleeper = |body: BodyId| -> Option<Option<u32>> {
            let mut found: Option<Option<u32>> = None;
            for s in self.mir.bodies[body].blocks.iter().flat_map(|b| &b.stmts) {
                if let Stmt::Asm {
                    operand: AsmOperand::Runtime(symbol @ (agc::runtime::Symbol::Sleepjob | agc::runtime::Symbol::Jobsleep)),
                    ..
                } = s
                {
                    let declared = crate::interface::interface().call(*symbol).and_then(|c| c.gap);
                    found = Some(match (found, declared) {
                        (None, g) => g,
                        (Some(Some(a)), Some(b)) => Some(a.min(b)),
                        _ => None,
                    });
                }
            }
            found
        };
        for j in 0..self.lir.jobs.len() {
            let reached = &self.roots.reached(Context::Job(j)).bodies;
            let graph = Graph::of(self.mir, facts, reached);
            let mut gap: Option<u32> = None;
            let mut untimed = false;
            let mut sites = 0;
            // The least sleep of them all, and whether one has no least time.
            let mut least: Option<u32> = None;
            let mut timeless = false;
            // A sleep on a cycle with a declared gap wakes once a gap; one with none is untimed.
            let mut on_cycle = |declared: Option<u32>| match declared {
                Some(g) => gap = Some(gap.map_or(g, |d| d.min(g))),
                None => untimed = true,
            };
            for &body in reached {
                // A sleep on a cycle wakes once a gap; one off them, once a start (`sites`).
                for (block, values) in facts.waits(body) {
                    let Terminator::GotoState { state, .. } = self.mir.bodies[body].blocks[*block].term else {
                        continue;
                    };
                    match u32::try_from(values.interval.lo()) {
                        Ok(lo) if lo >= 2 => least = Some(least.map_or(lo, |l| l.min(lo))),
                        _ => timeless = true,
                    }
                    if !graph.goto_on_cycle(body, state) {
                        continue;
                    }
                    on_cycle(u32::try_from(values.interval.lo()).ok().filter(|&lo| lo >= 1));
                }
                // A goto into a sleep: its caller sleeps there, once each time it passes it, which
                // a cycle's gap counts and `sites` counts off them.
                for &state in &graph.gotos[&body] {
                    if let Some(declared) = sleeper(state) {
                        let cycle = graph.goto_on_cycle(body, state);
                        if !cycle {
                            sites += 1;
                        }
                        if !waits.contains(&state) {
                            timeless = true;
                            if cycle {
                                on_cycle(declared);
                            }
                        }
                    }
                }
                // A state that sleeps in its own code and that no `goto` enters (a job's start),
                // which the gotos above don't count.
                if let Some(declared) = sleeper(body)
                    && !waits.contains(&body)
                    && !reached.iter().any(|b| graph.gotos[b].contains(&body))
                {
                    timeless = true;
                    if graph.on_cycle(body) {
                        on_cycle(declared);
                    } else {
                        sites += 1;
                    }
                }
            }
            if untimed {
                let job = &self.hir.jobs[self.roots.jobs[j]];
                if let Some(period) = job.period() {
                    gap = Some(gap.map_or(period, |g| g.min(period)));
                } else {
                    let d = Diagnostic::error(
                        Code::PeriodNeeded,
                        format!(
                            "job {} sleeps for a time the compiler can't bound, so it needs a `period:`",
                            self.job_name(j)
                        ),
                        job.span,
                        "no `period:`",
                    )
                    .with_note("a cycle of its states passes a `wait_until`, a `wait(for:)` that can be under 1 cs, or a sleep in `@asm` with no `gap:`, which have no gap the compiler knows")
                    .with_help("declare `period:`, the least time between two of its releases, or wait `for:` a time of 1 cs or more");
                    // MAIN, first in Roots::jobs, comes from the prelude and can't declare one.
                    let d = if j == 0 {
                        d.with_note("MAIN comes from the prelude and can't declare `period:`: move the loop into a job that declares one, and start that job from `main`")
                    } else {
                        d
                    };
                    self.findings.push(d);
                }
            }
            self.gaps.push(gap);
            self.untimed.push(untimed);
            self.sites.push(sites);
            self.spacing.push(if timeless { None } else { least.map(|l| l - 1) });
            let timed = least.map(|l| l - 1);
            let period = self.hir.jobs[self.roots.jobs[j]].period().filter(|_| untimed);
            self.release_gap.push(match (period, timed) {
                (Some(p), Some(t)) => Some(p.min(t)),
                (Some(p), None) => Some(p),
                (None, _) if timeless => None,
                (None, t) => t,
            });
            self.cyclic
                .push(reached.iter().copied().filter(|&b| graph.on_cycle(b)).collect());
            let dsky = self.dsky_costs(j, &graph, reached);
            let gated = if dsky.is_some() {
                self.gated_states(&graph, reached)
            } else {
                BTreeSet::new()
            };
            self.dsky.push(dsky);
            self.gated.push(gated);
            let own = self.activation_selects(&graph, reached);
            self.own_selects.push(own);
        }
    }

    /// Job `j`'s costs as the DSKY job, if its code calls the entry with `items`: the longest
    /// segment of a state that calls it, a pass; the pass after it that ends the job, which is
    /// that pass with the entry's leave for its return; and for a round, the longest way from the
    /// pass through the other states, each at its longest segment, back to the pass: a round that
    /// asks the hooks is one item. No bound if those states go round without a pass, or the item's
    /// states request anything, or the job brings itself rounds.
    fn dsky_costs(&self, j: usize, graph: &Graph, reached: &[BodyId]) -> Option<Dsky> {
        let states: Vec<BodyId> = reached
            .iter()
            .copied()
            .filter(|b| matches!(self.mir.bodies[*b].kind, BodyKind::State | BodyKind::Run))
            .collect();
        let symbol = states.iter().find_map(|b| self.makes.get(b)?.items)?;
        let call = crate::interface::interface().call(symbol)?;
        let items = call.items?;
        let (item, other): (Vec<BodyId>, Vec<BodyId>) = states
            .iter()
            .partition(|b| self.makes.get(b).is_some_and(|m| m.items.is_some()));
        let row = self.lir.jobs[j].row;
        // A segment from a dispatch has it, which the switch into the release carries.
        let dispatch = self.timing.dispatch.1.get();
        let mut longest: BTreeMap<BodyId, u64> = BTreeMap::new();
        for s in self.timing.segments.iter() {
            if let SegmentKind::State { job, how } = s.kind
                && job == row
            {
                let own = match how {
                    Start::Arrived => s.wcet.get(),
                    Start::Dispatched | Start::Woken(_) => s.wcet.get().saturating_sub(dispatch),
                };
                let e = longest.entry(self.lir.instances[s.start.instance].body).or_default();
                *e = (*e).max(own);
            }
        }
        let pass = item.iter().map(|b| longest.get(b).copied().unwrap_or(0)).max().unwrap_or(0);
        let end = match &call.behaviour {
            Behaviour::ReturnsOrLeaves { ret, leave } => {
                (pass + self.timing.at(leave).get()).saturating_sub(self.timing.at(ret).get())
            }
            _ => pass,
        };
        let requests = |m: &Makes| !m.starts.is_empty() || !m.arms.is_empty() || m.any_start || m.any_arm || m.select;
        let costs = if item
            .iter()
            .any(|b| self.makes.get(b).is_some_and(|m| requests(m) || m.dsky_round))
        {
            Err("a state that takes its items makes a request")
        } else if other.iter().any(|b| self.makes.get(b).is_some_and(|m| m.dsky_round)) {
            Err("its own code brings it rounds")
        } else if other.iter().any(|&b| {
            // A way round the other states that passes no item's state.
            let mut seen = BTreeSet::new();
            let mut stack: Vec<BodyId> = graph.next.get(&b).cloned().unwrap_or_default();
            while let Some(n) = stack.pop() {
                if n == b {
                    return true;
                }
                if !item.contains(&n) && seen.insert(n) {
                    stack.extend(graph.next.get(&n).into_iter().flatten());
                }
            }
            false
        }) {
            Err("its states can go round without taking an item")
        } else {
            // The longest way from a state through the others back to an item's: a DAG, as no
            // way round them passes no item's state.
            fn chain(
                b: BodyId,
                item: &[BodyId],
                graph: &Graph,
                longest: &BTreeMap<BodyId, u64>,
                memo: &mut BTreeMap<BodyId, u64>,
            ) -> u64 {
                if let Some(&c) = memo.get(&b) {
                    return c;
                }
                let next = graph.next.get(&b).into_iter().flatten().filter(|n| !item.contains(n));
                let rest = next.map(|&n| chain(n, item, graph, longest, memo)).max().unwrap_or(0);
                let c = longest.get(&b).copied().unwrap_or(0) + rest;
                memo.insert(b, c);
                c
            }
            let mut memo = BTreeMap::new();
            let others = item
                .iter()
                .flat_map(|b| graph.next.get(b).into_iter().flatten())
                .filter(|n| !item.contains(n))
                .map(|&n| chain(n, &item, graph, &longest, &mut memo))
                .max()
                .unwrap_or(0);
            Ok((pass + end, pass + others + end))
        };
        Some(Dsky { items, costs })
    }

    /// The DSKY job's states reached only from `change_program`, which only a key's answer that
    /// selects a program enters (<stdlib>/job.moon): where `change_program` goes, short of the
    /// states that take items, less what the job's other states reach the same way.
    fn gated_states(&self, graph: &Graph, reached: &[BodyId]) -> BTreeSet<BodyId> {
        let takes = |b: &BodyId| self.makes.get(b).is_some_and(|m| m.items.is_some());
        let hook = |b: &BodyId| {
            self.mir.bodies[*b].kind == BodyKind::State && self.interner.get(self.mir.bodies[*b].name) == "change_program"
        };
        let walk = |from: Vec<BodyId>| {
            let mut seen = BTreeSet::new();
            let mut stack = from;
            while let Some(b) = stack.pop() {
                if !takes(&b) && seen.insert(b) {
                    stack.extend(graph.next.get(&b).into_iter().flatten().filter(|n| !hook(n)));
                }
            }
            seen
        };
        let gated = walk(reached.iter().copied().filter(|b| hook(b)).collect());
        let others = walk(
            reached
                .iter()
                .filter(|b| takes(b))
                .flat_map(|b| graph.next.get(b).into_iter().flatten())
                .copied()
                .filter(|b| !hook(b))
                .collect(),
        );
        gated.difference(&others).copied().collect()
    }

    /// The most states that select on one activation's way through a job's states: from any
    /// state along `goto`s to the first that sleeps, which ends it. `None` where the way can go
    /// round without a sleep, or passes a state that exits to an arm without sleeping, whose way
    /// on the graph doesn't follow.
    fn activation_selects(&self, graph: &Graph, reached: &[BodyId]) -> Option<u32> {
        let made = |b: BodyId| self.makes.get(&b);
        let sel = |b: BodyId| {
            u32::from(matches!(self.mir.bodies[b].kind, BodyKind::State | BodyKind::Run) && made(b).is_some_and(|m| m.select))
        };
        let sleeps = |b: BodyId| made(b).is_some_and(|m| m.sleeps);
        // The most from `b` on, `b` the way's first or, past it, ending the way if it sleeps.
        fn most(
            b: BodyId,
            first: bool,
            graph: &Graph,
            (sel, sleeps): (&dyn Fn(BodyId) -> u32, &dyn Fn(BodyId) -> bool),
            on: &mut Vec<BodyId>,
        ) -> Option<u32> {
            if !first && sleeps(b) {
                return Some(sel(b));
            }
            if on.contains(&b) {
                return None;
            }
            on.push(b);
            let mut best = 0;
            for &s in graph.gotos.get(&b).into_iter().flatten() {
                if !sleeps(s) && graph.arms.get(&(b, s)).is_some_and(|a| !a.is_empty()) {
                    return None;
                }
                best = best.max(most(s, false, graph, (sel, sleeps), on)?);
            }
            on.pop();
            Some(sel(b) + best)
        }
        reached
            .iter()
            .map(|&b| most(b, true, graph, (&sel, &sleeps), &mut Vec::new()))
            .try_fold(0, |m, n| n.map(|n| m.max(n)))
    }

    /// The program sets a job is in: `P00`'s (the roots in no program) and each named program's.
    fn sets(&self) -> Vec<Vec<usize>> {
        let unlisted: Vec<usize> = (0..self.lir.jobs.len()).filter(|j| !self.listed.contains(j)).collect();
        let mut sets = vec![unlisted.clone()];
        for p in self.lir.programs.iter().filter(|p| !p.jobs.is_empty()) {
            let mut set = unlisted.clone();
            set.extend(p.jobs.iter().map(|r| usize::from(r.number()) - 1));
            sets.push(set);
        }
        sets
    }

    /// Whether `j` is the strictly lowest job of every set it's in, so that nothing runs below it.
    fn is_slack(&self, j: usize) -> bool {
        let priority = |k: usize| self.lir.jobs[k].priority;
        self.sets()
            .iter()
            .filter(|s| s.contains(&j))
            .all(|s| s.iter().all(|&k| k == j || priority(k) > priority(j)))
    }

    /// How many of `context`'s states may commit what `makes` says, at most, in one activation:
    /// each state's save commits its requests once, and an activation passes a state once.
    fn burst(&self, bodies: &[BodyId], makes: impl Fn(&Makes) -> bool) -> u32 {
        let states = bodies
            .iter()
            .filter(|b| matches!(self.mir.bodies[**b].kind, BodyKind::State | BodyKind::Run));
        u32::try_from(states.filter(|b| self.makes.get(b).is_some_and(&makes)).count()).expect("fewer than 2^32 states")
    }

    /// Job `j`'s states that may commit what `makes` says, as [`Self::burst`]: those on a cycle of
    /// its states, at most once an activation, and those off every cycle, at most once a start.
    /// The DSKY job's split by the rounds they run in instead: those that show a noun, in every
    /// round; the gated ones, once each `select`; and the rest, which answer only a key, in the
    /// display slot.
    fn job_burst(&self, j: usize, makes: impl Fn(&Makes) -> bool) -> Burst {
        let bodies = &self.roots.reached(Context::Job(j)).bodies;
        if self.dsky.get(j).is_some_and(Option::is_some) {
            let (on, rest): (Vec<BodyId>, Vec<BodyId>) =
                bodies.iter().partition(|b| self.makes.get(b).is_some_and(|m| m.dsky_show));
            let (gated, off): (Vec<BodyId>, Vec<BodyId>) = rest.iter().partition(|b| self.gated[j].contains(b));
            return (self.burst(&on, &makes), self.burst(&off, &makes), self.burst(&gated, &makes));
        }
        let (on, off): (Vec<BodyId>, Vec<BodyId>) = bodies.iter().partition(|b| self.cyclic[j].contains(b));
        (self.burst(&on, &makes), self.burst(&off, &makes), 0)
    }

    /// [`Self::job_burst`] of job `j`'s states that make what `makes` says or a select `select`
    /// takes. A job some program lists, whose selects name none that lists it, stops itself with
    /// each select it commits (the select stops the roots the program it selects doesn't list), so
    /// a state that only selects commits at most once a start, even on a cycle of its states.
    fn request_burst(&self, j: usize, makes: impl Fn(&Makes) -> bool, select: impl Fn(&Makes) -> bool) -> Burst {
        let all = self.job_burst(j, |m| makes(m) || (m.select && select(m)));
        let stops_itself = self.listed.contains(&j) && !self.selects(Writer::Job(j), j);
        if !stops_itself || self.dsky[j].is_some() {
            return all;
        }
        let on = self.job_burst(j, &makes).0;
        (on, all.0 - on + all.1, 0)
    }

    /// What job `r` commits a cs with `burst` from [`Self::job_burst`]: its releases times the
    /// states on a cycle, and its starts times those off them; the DSKY job's rounds times those
    /// that show a noun, its display slots times the rest, and each `select` times the gated.
    fn committed(&mut self, r: usize, (on, off, gated): Burst) -> Rate {
        if let Some(d) = self.dsky[r] {
            let rounds = if on > 0 { self.dsky_rounds(r)? } else { 0.0 };
            return Some(
                f64::from(on) * rounds + f64::from(off) / f64::from(d.items.slot) + f64::from(gated) / f64::from(d.items.select),
            );
        }
        let releases = if on > 0 { self.releases(r)? } else { 0.0 };
        let starts = if off > 0 { self.starts(r)? } else { 0.0 };
        Some(f64::from(on) * releases + f64::from(off) * starts)
    }

    /// Job `j`'s releases a cs: its starts and its wakes.
    fn releases(&mut self, j: usize) -> Rate {
        let a = self.timing.activations[j];
        if a.start.is_none() || a.wake.is_none() {
            return None;
        }
        let starts = self.starts(j)?;
        Some(starts + self.wakes(j, starts))
    }

    /// Job `j`'s wakes a cs at `starts` a cs: each sleep may wake once a start, and those on a
    /// cycle once a gap.
    fn wakes(&self, j: usize, starts: f64) -> f64 {
        f64::from(self.sites[j]) * starts + self.gaps[j].map_or(0.0, |g| 1.0 / f64::from(g))
    }

    /// Whether a select `writer` makes may start job `j`: a program it names lists `j`.
    fn selects(&self, writer: Writer, j: usize) -> bool {
        self.roots.names(writer).iter().any(|&p| self.lists(p, j))
    }

    fn lists(&self, p: ProgramId, j: usize) -> bool {
        self.roots
            .program_index(p)
            .is_some_and(|p| self.lir.programs[p].jobs.iter().any(|r| usize::from(r.number()) - 1 == j))
    }

    /// Whether job `j`'s starts are at least the DSKY job's `select` gap, less a walk, apart: it
    /// never ends (no state is `done`), nothing stops it but a test's teardown, only selects start
    /// it, and every select that names a program not listing it is a key's answer in the DSKY
    /// job's gated states (V37). Every select restarts V37's gap as its walk begins (`SELECTP1`'s
    /// `SELCNT`), so between two starts comes a stop, a V37 at least the gap after the select that
    /// made the first.
    fn held(&self, j: usize, first: impl Fn(usize) -> bool) -> bool {
        let job = self.roots.jobs[j];
        if j == 0 || self.dsky[j].is_some() || self.job_burst(j, |m| m.ends) != (0, 0, 0) {
            return false;
        }
        let nj = self.lir.jobs.len();
        (0..nj + self.lir.tasks.len()).all(|r| {
            let (bodies, gated) = if r < nj {
                (
                    &self.roots.reached(Context::Job(r)).bodies,
                    self.dsky[r].map(|_| &self.gated[r]),
                )
            } else {
                (&self.roots.task_reached(r - nj).bodies, None)
            };
            // A first select ([`rta`]'s `first_select`) comes before `j` can start.
            if r < nj && first(r) {
                return true;
            }
            let names = self.roots.names(if r < nj { Writer::Job(r) } else { Writer::Task(r - nj) });
            bodies.iter().all(|b| {
                self.makes.get(b).is_none_or(|m| {
                    let stops = !m.test_end && (m.any_stop || m.stops.contains(&job));
                    let starts = m.any_start || m.starts.contains(&job);
                    let elsewhere = (m.any_select && names.iter().any(|&p| !self.lists(p, j)))
                        || m.selected.iter().any(|&p| !self.lists(p, j));
                    !stops && !starts && (!elsewhere || gated.is_some_and(|g| g.contains(b)))
                })
            })
        })
    }

    /// Whether job `j`, once started, runs until a failure or a restart: none of its states is
    /// `done`, nothing stops it but a test's teardown (a state that ends the test), and every
    /// select names a program that lists it. A select then starts it only the first time, which
    /// counts as the one start of a job nothing requests.
    fn persistent(&self, j: usize) -> bool {
        let job = self.roots.jobs[j];
        let keeps = |m: &Makes| {
            (m.test_end || (!m.any_stop && !m.stops.contains(&job)))
                && !m.any_select
                && m.selected.iter().all(|&p| self.lists(p, j))
        };
        let jobs = (0..self.lir.jobs.len()).map(|r| &self.roots.reached(Context::Job(r)).bodies);
        let tasks = (0..self.lir.tasks.len()).map(|t| &self.roots.task_reached(t).bodies);
        self.job_burst(j, |m| m.ends) == (0, 0, 0) && jobs.chain(tasks).flatten().all(|b| self.makes.get(b).is_none_or(keeps))
    }

    /// Whether what a body of root `r` (a job, or task `r - jobs`) makes may start job `j`: a
    /// start of it, or a select [`Self::select_starts`] takes.
    fn starts_job(&self, r: usize, j: usize) -> impl Fn(&Makes) -> bool + '_ {
        let job = self.roots.jobs[j];
        let select = self.select_starts(r, j);
        move |m: &Makes| m.starts.contains(&job) || m.any_start || (m.select && select(m))
    }

    /// Whether a select a body of root `r` makes may start job `j`: it selects a program that
    /// lists `j` (or one whose target isn't a constant, of any program the root names), unless `j`
    /// is [`Self::persistent`] or runs whenever `r` does ([`Self::runs_beside`]); a select by `j`
    /// itself only if the save that commits it ends `j`: a running job goes on undisturbed
    /// (semantics 9.1).
    fn select_starts(&self, r: usize, j: usize) -> impl Fn(&Makes) -> bool + '_ {
        let nj = self.lir.jobs.len();
        let persistent = self.persistent(j) || (r < nj && self.runs_beside(r, j));
        let names = self.selects(if r < nj { Writer::Job(r) } else { Writer::Task(r - nj) }, j);
        move |m: &Makes| {
            let lists = (m.any_select && names) || m.selected.iter().any(|&p| self.lists(p, j));
            lists && !persistent && (r != j || m.ends)
        }
    }

    /// Whether job `j` runs whenever job `r` does, so no select `r` makes starts it: only selects
    /// start `r`, every program that lists `r` lists `j`, so the select that started `r` started
    /// `j` too or found it running, and `j` never ends: none of its states ends it and nothing
    /// stops it but a test's teardown. An abort of `j` selects the abort program, which stops `r`
    /// unless it lists both.
    fn runs_beside(&self, r: usize, j: usize) -> bool {
        let lists = |p: &crate::lir::Program, x: usize| p.jobs.iter().any(|row| usize::from(row.number()) - 1 == x);
        let (job_r, job_j) = (self.roots.jobs[r], self.roots.jobs[j]);
        r != j
            && self.listed.contains(&r)
            && self.lir.programs.iter().all(|p| !lists(p, r) || lists(p, j))
            && self
                .makes
                .values()
                .all(|m| !m.any_start && !m.starts.contains(&job_r) && (m.test_end || (!m.any_stop && !m.stops.contains(&job_j))))
            && self.job_burst(j, |m| m.ends) == (0, 0, 0)
    }

    /// Job `j`'s starts a cs: each requester's releases times its burst, summed.
    fn starts(&mut self, j: usize) -> Rate {
        match self.starts.get(&j) {
            Some(Ok(rate)) => return *rate,
            Some(Err(())) => return None,
            None => {}
        }
        self.starts.insert(j, Err(()));
        let job = self.roots.jobs[j];
        let makes = |m: &Makes| m.starts.contains(&job) || m.any_start;
        let nj = self.lir.jobs.len();
        let mut rate = Some(0.0);
        for r in 0..nj {
            let burst = self.request_burst(r, makes, self.select_starts(r, j));
            if burst != (0, 0, 0) {
                rate = rate.zip(self.committed(r, burst)).map(|(a, b)| a + b);
            }
        }
        for t in 0..self.lir.tasks.len() {
            let burst = self
                .burst(&self.roots.task_reached(t).bodies, self.starts_job(nj + t, j))
                .min(1);
            if burst > 0 {
                rate = rate.zip(self.task_rate(t)).map(|(a, b)| a + b);
            }
        }
        self.starts.insert(j, Ok(rate));
        rate
    }

    /// Task `t`'s runs a cs: its `every`'s, and one for each arm.
    fn task_rate(&mut self, t: usize) -> Rate {
        match self.tasks.get(&t) {
            Some(Ok(rate)) => return *rate,
            Some(Err(())) => return None,
            None => {}
        }
        self.tasks.insert(t, Err(()));
        let task = self.roots.tasks[t];
        let makes = |m: &Makes| m.arms.contains(&task) || m.any_arm;
        let mut rate = Some(self.lir.tasks[t].every.map_or(0.0, |e| 1.0 / f64::from(e)));
        for r in 0..self.lir.jobs.len() {
            let burst = self.job_burst(r, makes);
            if burst != (0, 0, 0) {
                rate = rate.zip(self.committed(r, burst)).map(|(a, b)| a + b);
            }
        }
        for u in 0..self.lir.tasks.len() {
            let arms = self.burst(&self.roots.task_reached(u).bodies, makes).min(1);
            if arms > 0 {
                // A task arming itself in its run's save moves nothing while it's armed.
                if u == t && self.lir.tasks[t].every.is_some() {
                    continue;
                }
                rate = rate.zip(self.task_rate(u)).map(|(a, b)| a + b);
            }
        }
        self.tasks.insert(t, Ok(rate));
        rate
    }

    /// The DSKY job's rounds a cs, which may ask its hooks: one each display slot, and one each
    /// call of an entry that brings one (`dsky_round`), at its callers' rates.
    fn dsky_rounds(&mut self, j: usize) -> Rate {
        let mut rate = Some(1.0 / f64::from(self.dsky[j]?.items.slot));
        for r in (0..self.lir.jobs.len()).filter(|&r| r != j) {
            let burst = self.job_burst(r, |m| m.dsky_round);
            if burst != (0, 0, 0) {
                rate = rate.zip(self.committed(r, burst)).map(|(a, b)| a + b);
            }
        }
        rate
    }

    /// The DSKY job's items a cs besides its rounds: a key each `refill` (pinball's bucket takes
    /// no more, past a first `burst` that adds nothing over time), the lights test's end, and each
    /// select's PROG.
    fn dsky_items(&mut self, j: usize) -> Rate {
        let items = self.dsky[j]?.items;
        let mut rate = Some(1.0 / f64::from(items.refill) + 1.0 / f64::from(items.lights));
        for r in 0..self.lir.jobs.len() {
            let burst = self.request_burst(r, |_| false, |_| true);
            if burst != (0, 0, 0) {
                rate = rate.zip(self.committed(r, burst)).map(|(a, b)| a + b);
            }
        }
        for t in 0..self.lir.tasks.len() {
            if self.burst(&self.roots.task_reached(t).bodies, |m| m.select) > 0 {
                rate = rate.zip(self.task_rate(t)).map(|(a, b)| a + b);
            }
        }
        rate
    }

    /// The DSKY job's load: its items' and its rounds', each with its two switches, and the
    /// walks of the selects its rounds make (load.md 15).
    fn dsky_job(&mut self, j: usize, d: Dsky) -> RootLoad {
        let name = self.lir.jobs[j].name;
        let unbounded = |how: String| RootLoad {
            name,
            kind: RootKind::Dsky,
            how,
            share: None,
            interrupt: 0.0,
        };
        let (item, round) = match d.costs {
            Ok(costs) => costs,
            Err(why) => {
                let span = self.hir.jobs[self.roots.jobs[j]].span;
                let d = Diagnostic::error(
                    Code::NeverSleeps,
                    format!("job {}'s rounds have no bound: {why}", self.job_name(j)),
                    span,
                    "its rounds have no bound",
                )
                .with_note("each of its items is a pass of the state that takes it, and each round that asks its hooks passes each other state once");
                self.findings.push(d);
                return unbounded(format!("no bound: {why}"));
            }
        };
        let (Some(items), Some(rounds)) = (self.dsky_items(j), self.dsky_rounds(j)) else {
            return unbounded("no bound: what brings it items has no rate".to_string());
        };
        let switches = thirds(2 * (self.timing.switch.get() - self.timing.walk.get()));
        let (on, off, gated) = self.job_burst(j, |m| m.select);
        let selects =
            f64::from(on) * rounds + f64::from(off) / f64::from(d.items.slot) + f64::from(gated) / f64::from(d.items.select);
        let walks = thirds(self.timing.walk.get()) * selects;
        let work = (thirds(item) + switches) * items + (thirds(round) + switches) * rounds + walks;
        let Items {
            key,
            refill,
            burst,
            slot,
            lights,
            select,
        } = d.items;
        // What comes on top of the job's own items and slot, as the gap between two: a select
        // another job makes, a round a job asks for.
        let more = |n: f64, base: f64, what: &str| {
            if n - base > 1e-12 {
                format!(", {what} each {:.0} cs", 1.0 / (n - base))
            } else {
                String::new()
            }
        };
        let v37 = if gated > 0 {
            format!(", V37 each {select} cs")
        } else {
            String::new()
        };
        let how = format!(
            "{item} mct a key each {refill} cs ({burst} at {key} cs) or lights each {lights} cs{v37}{}, {round} a round each {slot} cs{}",
            more(
                items,
                1.0 / f64::from(refill) + 1.0 / f64::from(lights) + f64::from(gated) / f64::from(select),
                "a select"
            ),
            more(rounds, 1.0 / f64::from(slot), "a round asked"),
        );
        RootLoad {
            name,
            kind: RootKind::Dsky,
            how,
            share: Some(work / CS),
            interrupt: 0.0,
        }
    }

    fn job(&mut self, j: usize, interface: &Interface) -> RootLoad {
        let job = &self.lir.jobs[j];
        let name = job.name;
        let activation = self.timing.activations[j];
        if let Some(d) = self.dsky[j] {
            return self.dsky_job(j, d);
        }
        let (Some(start), Some(wake)) = (activation.start, activation.wake) else {
            if self.slack[j] {
                return RootLoad {
                    name,
                    kind: RootKind::Slack,
                    how: "the slack: it never sleeps, and nothing runs below it".to_string(),
                    share: Some(0.0),
                    interrupt: 0.0,
                };
            }
            let span = self.hir.jobs[self.roots.jobs[j]].span;
            let d = Diagnostic::error(
                Code::NeverSleeps,
                format!("job {} can go round its code without sleeping", self.job_name(j)),
                span,
                "it never has to sleep",
            )
            .with_note("its load has no bound, and no job below it would run")
            .with_help("wait in the loop, or make it the lowest job of every program it runs in");
            self.findings.push(d);
            return RootLoad {
                name,
                kind: RootKind::Job,
                how: "no bound: it can go round without sleeping".to_string(),
                share: None,
                interrupt: 0.0,
            };
        };
        let hir_job = &self.hir.jobs[self.roots.jobs[j]];
        if let Some(period) = hir_job.period()
            && !self.untimed[j]
            && self.starts(j).is_some()
        {
            let d = Diagnostic::error(
                Code::PeriodUnneeded,
                format!(
                    "job {}'s `period:` declares nothing: the compiler times its every release",
                    self.job_name(j)
                ),
                hir_job.span,
                format!("a `period:` of {period} cs"),
            )
            .with_help("remove it");
            self.findings.push(d);
        }
        let starts = match self.starts(j) {
            Some(s) => Some(s),
            None => hir_job.period().map(|p| 1.0 / f64::from(p)),
        };
        let Some(starts) = starts else {
            let d = Diagnostic::error(
                Code::PeriodNeeded,
                format!(
                    "job {}'s starts have no rate the compiler can bound, so it needs a `period:`",
                    self.job_name(j)
                ),
                hir_job.span,
                "no `period:`",
            )
            .with_note("what starts it is in a cycle of requests, or never sleeps")
            .with_help("declare `period:`, the least time between two of its starts");
            self.findings.push(d);
            return RootLoad {
                name,
                kind: RootKind::Job,
                how: "no bound: its starts have no rate".to_string(),
                share: None,
                interrupt: 0.0,
            };
        };
        let wakes = self.wakes(j, starts);
        // A switch without the select walk, which comes once a select (`walks`). The switch into
        // a release carries its dispatch, so its activation's own isn't counted again.
        let dispatch = self.timing.dispatch.1.get();
        let (own_start, own_wake) = (start.get().saturating_sub(dispatch), wake.get().saturating_sub(dispatch));
        let switches = thirds(2 * (self.timing.switch.get() - self.timing.walk.get()));
        let t3 = interface.handler(Rupt::T3);
        let woken = thirds(self.timing.at(&t3.cost).get() + self.timing.at(&interface.per_due().wake).get());
        // A select off every cycle of its states walks at most once a start.
        let (on, off, _) = self.request_burst(j, |_| false, |_| true);
        let walks = thirds(self.timing.walk.get()) * (f64::from(on) * (starts + wakes) + f64::from(off) * starts);
        let work = (thirds(own_start) + switches) * starts + (thirds(own_wake) + switches) * wakes + walks;
        let interrupt = woken * wakes / CS;
        let how = match self.gaps[j] {
            Some(g) => format!("{} mct a start, {} mct a wake, every {g} cs", start.get(), wake.get()),
            None => format!("{} mct a start", start.get()),
        };
        RootLoad {
            name,
            kind: RootKind::Job,
            how,
            share: Some(work / CS + interrupt),
            interrupt,
        }
    }

    /// Task `t`'s load, with `TASKNEXT` taking `steps` steps a run.
    fn task(&mut self, t: usize, interface: &Interface, steps: u64) -> RootLoad {
        let task = &self.lir.tasks[t];
        let run = self
            .timing
            .segments
            .iter()
            .find(|s| s.kind == SegmentKind::Task(task.row))
            .map_or(0, |s| s.wcet_at(steps).get());
        let each = run + self.task_entry(interface, t);
        let rate = self.task_rate(t);
        let how = match (task.every, rate) {
            (Some(e), Some(r)) if (r - 1.0 / f64::from(e)).abs() < 1e-12 => format!("{each} mct every {e} cs"),
            (_, Some(r)) => format!("{each} mct, {r:.3} a cs"),
            (_, None) => format!("{each} mct, armed with no rate"),
        };
        // A select in its run: the walk is the next switch's, at job level.
        let selects = f64::from(self.burst(&self.roots.task_reached(t).bodies, |m| m.select).min(1));
        let interrupt = rate.map(|r| thirds(each) * r / CS);
        let walks = rate.map(|r| thirds(self.timing.walk.get()) * selects * r / CS);
        RootLoad {
            name: task.name,
            kind: RootKind::Task,
            how,
            share: interrupt.zip(walks).map(|(i, w)| i + w),
            interrupt: interrupt.unwrap_or(0.0),
        }
    }

    fn programs(&mut self, loads: &[RootLoad], interrupts: f64) -> Vec<ProgramLoad> {
        let jobs = self.lir.jobs.len();
        let listed_tasks: BTreeSet<usize> = self
            .lir
            .programs
            .iter()
            .flat_map(|p| &p.tasks)
            .map(|r| usize::from(r.number()) - 1)
            .collect();
        let unlisted: Vec<usize> = (0..jobs)
            .filter(|j| !self.listed.contains(j))
            .chain(
                (0..self.lir.tasks.len())
                    .filter(|t| !listed_tasks.contains(t))
                    .map(|t| jobs + t),
            )
            .collect();
        let mut out = Vec::new();
        for (i, p) in self.lir.programs.iter().enumerate() {
            // P00, and each program that lists something: one that lists nothing is P00's set.
            if i > 0 && p.jobs.is_empty() && p.tasks.is_empty() {
                continue;
            }
            let program = &self.hir.programs[self.roots.programs[i]];
            let mut roots = unlisted.clone();
            roots.extend(p.jobs.iter().map(|r| usize::from(r.number()) - 1));
            roots.extend(p.tasks.iter().map(|r| jobs + usize::from(r.number()) - 1));
            roots.sort_unstable();
            roots.dedup();
            let (limit, background) = (program.load_limit(), program.background());
            let total = roots
                .iter()
                .try_fold(0.0, |sum, &r| loads[r].share.map(|s| sum + s))
                .map(|s| s + interrupts + f64::from(background) / 100.0);
            let interrupt = roots.iter().map(|&r| loads[r].interrupt).sum::<f64>() + interrupts;
            let name = self.interner.get(p.name);
            if let Some(total) = total
                && total * 100.0 > f64::from(limit)
            {
                let d = Diagnostic::error(
                    Code::Overload,
                    format!(
                        "program {name}'s load is {}, over its load_limit of {limit}% by {}",
                        percent(total),
                        percent(total - f64::from(limit) / 100.0)
                    ),
                    program.span,
                    format!("{} in the worst case", percent(total)),
                )
                .with_help("make the code shorter, run it less often, or raise the load_limit");
                self.findings.push(d);
            }
            if interrupt >= 1.0 {
                let d = Diagnostic::error(
                    Code::Overload,
                    format!(
                        "program {name}'s interrupts take {} of the CPU: no job would run",
                        percent(interrupt)
                    ),
                    program.span,
                    "its tasks, wakes and interrupts",
                )
                .with_help("make the tasks shorter or run them less often");
                self.findings.push(d);
            }
            out.push(ProgramLoad {
                name: p.name,
                limit,
                background,
                roots,
                total,
                interrupt,
            });
        }
        out
    }
}

/// A share as a percent to one place, rounded up: `40.2%`.
#[must_use]
pub fn percent(share: f64) -> String {
    format!("{:.1}%", (share * 1000.0).ceil() / 10.0)
}
