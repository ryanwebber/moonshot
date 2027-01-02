//! Response times (load.md 8): the interrupt-level busy period, each task's response from its due
//! tick, each job release's from the release, and `TASKNEXT`'s steps, solved together in one
//! monotone loop (8.7).
//!
//! Times are in thirds of an MCT, whole numbers, so nothing is rounded but the background's share,
//! which rounds up. Each count of releases in a window `w` is an upper bound:
//! - a periodic task's grid comes `⌈w / every⌉` times;
//! - a requester's requests come at most its releases in `w` widened by its response, times its
//!   burst (its starts, for its states off every cycle): a release at `t` commits its requests by
//!   `t + R`;
//! - a job's starts are those requests, a select's its root's, or one if nothing requests it: MAIN's
//!   fresh start, or an abort's, which is a failure (15);
//! - a job's wakes are one a start for each sleep off every cycle, and on a cycle one more a start
//!   (the first wake may come 1 cs early, 6.3) and `⌈(w + I_busy) / gap⌉`: wakes on a cycle are a
//!   gap apart at their ticks, and run up to the busy period after them. A job has one wake entry,
//!   re-armed only by a sleep after it fires, so where every sleep it has is a `wait(for:)` of at
//!   least 2 cs its wakes are at most `1 + (w + I_busy) / (least - 1 cs)`, whatever its starts.
//!
//! A T5 task is above every interrupt but T6RUPT's stub, and handlers don't nest: it waits for
//! one of the blocking stretch, T4RUPT, a T3 batch or another T5 task's run, then the stub, its
//! own run and T5RUPT's, and the counters.
//!
//! Interrupts-off stretches block everything: the longest one of the job code's, and the
//! runtime's dispatch, idle loop and select steps (each row of a walk is its own). A stretch that
//! runs into a restart or the exit isn't blocking (8.1): the Rupt Lock check covers it.
//!
//! Each program set has its own busy period, of the interrupt-level work its roots bring; a root
//! takes the longest of the sets it's in. A response with no bound after an E1006 or E1003 isn't
//! reported again (8.7).
//!
//! Simpler than load.md 8 in two ways, both conservative: `TASKNEXT`'s lateness is taken as the
//! task's whole response rather than its response up to the call, and every program's highest
//! `background` applies to a root in it.
//!
//! A wake's T3 latency is in the interrupt-level work counted from its release, so its jitter is
//! only the blocking, which a lower job's run may already hold. A select that comes once, before
//! the job's first start and its only way to start (MAIN's, in most programs), is in the start's
//! window and none of the wakes'. What inflates a job's bound most, in a small program, is then
//! the DSKY job's items and rounds and, for a start, the walk and MAIN's run.

use super::{Check, Interface, Rupt};
use crate::analysis::{
    roots::Context,
    wcet::{SELSTEP_WORD, STEPS, SegmentKind},
};
use crate::hir::Timer;
use crate::mir::BodyId;
use crate::symbol::Symbol;
use syntax::{Code, Diagnostic};

/// Thirds of an MCT in a centisecond.
const CS: u64 = 2560;

/// The largest `time`, 1_296_000 s: no response is worth following past it.
const LIMIT: u64 = 1_296_000 * 100 * CS;

/// A response's bound.
#[derive(Debug, Clone, Copy, PartialEq, Eq)]
pub enum Bound {
    /// At most this, in thirds of an MCT.
    Met(u64),
    /// Past its check's limit: at least this. What depends on it has no bound.
    Over(u64),
    /// No bound: something it depends on has none, or the loop didn't settle.
    Unbounded,
}

impl Bound {
    pub(super) fn value(self) -> Option<u64> {
        match self {
            Bound::Met(v) => Some(v),
            Bound::Over(_) | Bound::Unbounded => None,
        }
    }
}

/// What a response is measured from.
#[derive(Debug, Clone, Copy, PartialEq, Eq)]
pub enum Release {
    /// A job's start.
    Start,
    /// A job's wake.
    Wake,
    /// A task's due tick.
    Run,
}

/// What a response is checked against.
#[derive(Debug, Clone, Copy, PartialEq, Eq)]
pub enum Limit {
    Deadline(u32),
    Period(u32),
    Every(u32),
}

impl Limit {
    #[must_use]
    pub fn cs(self) -> u32 {
        match self {
            Limit::Deadline(n) | Limit::Period(n) | Limit::Every(n) => n,
        }
    }

    #[must_use]
    pub fn name(self) -> &'static str {
        match self {
            Limit::Deadline(_) => "deadline",
            Limit::Period(_) => "period",
            Limit::Every(_) => "every",
        }
    }
}

#[derive(Debug, Clone, PartialEq, Eq)]
pub struct Response {
    pub name: Symbol,
    /// Its root, an index into [`super::Load::roots`].
    pub root: usize,
    pub release: Release,
    pub bound: Bound,
    pub limit: Option<Limit>,
    /// The most it was seen past its limit in a round, where a later round lost its bound.
    pub over: Option<u64>,
    /// Past its limit: the least to cut for it to fit, with what's past its limit counted at
    /// it, where those rounds settle.
    pub cut: Option<u64>,
}

#[derive(Debug, Clone, PartialEq, Eq, Default)]
pub struct Responses {
    /// The longest interrupts-off stretch, which blocks every root.
    pub blocking: u64,
    /// Each program set's interrupt-level busy period (8.1), in `sets` order: `None` where it
    /// has no bound.
    pub busy: Vec<Option<u64>>,
    /// Each task's run, then each job's start and wake, for the jobs whose activations have a
    /// bound or that declare a limit.
    pub of: Vec<Response>,
    /// `TASKNEXT`'s steps, 1 to 4, for each task in `Lir::tasks` order (8.4): `None` for the T5
    /// task, which T5RUPT runs without `TASKNEXT`.
    pub steps: Vec<Option<u8>>,
    /// The hardware alarms' checks (load.md 9).
    pub alarms: super::Alarms,
}

/// T5RUPT's round (`Check::t5rupt`): its runs each `every` centiseconds, at least `gap` apart,
/// each `cost` mct besides its task's code.
#[derive(Debug, Clone, Copy)]
pub(super) struct T5Round {
    pub every: u64,
    pub runs: u64,
    pub gap: u64,
    pub cost: u64,
}

impl T5Round {
    /// Its runs in a window of `w` thirds: no more than one a gap, nor `runs` each `every`.
    pub fn passes(self, w: u64) -> u64 {
        w.div_ceil(self.gap * CS).min(self.runs * w.div_ceil(self.every * CS))
    }
}

/// One response to solve: its root, release and limit.
struct Item {
    root: usize,
    release: Release,
    limit: Option<Limit>,
}

/// What [`Check::rounds`] ends with.
struct Rounds {
    state: State,
    /// The first round's state, all zeros.
    first: State,
    bounds: Vec<Bound>,
    settled: bool,
    /// Each program set's busy period in the last round.
    last_sets: Vec<Option<u64>>,
    /// Each item's most past its limit in any round.
    over: Vec<Option<u64>>,
}

/// What a round reads: the last round's values.
#[derive(Clone)]
pub(super) struct State {
    /// Each root's busy period: the longest of the sets it's in.
    busy: Vec<Option<u64>>,
    /// Each root's longest response, any release: `None` where it has no bound or is over,
    /// unless the rounds are [`Check::rounds`]'s `fitted`.
    resp: Vec<Option<u64>>,
    /// A select's walk, its steps and the interrupt-level work in them: `None` where that has no
    /// bound.
    walk: Option<u64>,
    /// Each job's [`super::Check::held`] at these values.
    held: Vec<bool>,
    pub(super) steps: Vec<u64>,
}

impl Check<'_> {
    /// Works out [`super::Check`]'s `requesters` and `armers`: who may start each job and arm each
    /// task, and with what burst, which every step of a fixpoint below asks.
    fn bursts(&mut self) {
        let (nj, nt) = (self.lir.jobs.len(), self.lir.tasks.len());
        let burst = |r: usize, makes: &dyn Fn(&super::Makes) -> bool, select: &dyn Fn(&super::Makes) -> bool| {
            if r < nj {
                self.request_burst(r, makes, select)
            } else {
                let b = self.burst(&self.roots.task_reached(r - nj).bodies, |m| {
                    makes(m) || (m.select && select(m))
                });
                (b.min(1), 0, 0)
            }
        };
        let requesters = (0..nj)
            .map(|j| {
                (0..nj + nt)
                    .filter_map(|r| {
                        let job = self.roots.jobs[j];
                        let b = burst(r, &|m| m.starts.contains(&job) || m.any_start, &self.select_starts(r, j));
                        (b != (0, 0, 0)).then_some((r, b))
                    })
                    .collect()
            })
            .collect();
        let armers = (0..nt)
            .map(|t| {
                let task = self.roots.tasks[t];
                let every = self.lir.tasks[t].every;
                (0..nj + nt)
                    // A task arming itself in its run's save moves nothing while it's armed.
                    .filter(|&r| r != nj + t || every.is_none())
                    .filter_map(|r| {
                        let b = burst(r, &|m| m.arms.contains(&task) || m.any_arm, &|_| false);
                        (b != (0, 0, 0)).then_some((r, b))
                    })
                    .collect()
            })
            .collect();
        self.requesters = requesters;
        self.armers = armers;
    }

    /// The response times, with the roots each program set holds (`sets`, as [`super::ProgramLoad::roots`]).
    pub(super) fn responses(&mut self, interface: &Interface, sets: &[(Vec<usize>, u16)]) -> Responses {
        self.bursts();
        let (nj, nt) = (self.lir.jobs.len(), self.lir.tasks.len());
        let at = |c| 3 * self.timing.at(c).get();
        // A select's walk is a step a row a program lists, each its own stretch, and the last
        // word scan (wcet::select_walk). A switch's yield is in its job's stretch, and its
        // dispatch apart.
        let words = SELSTEP_WORD * u64::try_from(self.lir.select_words()).expect("words fit");
        let rows = u64::try_from(self.lir.listed_rows().max(1)).expect("rows fit");
        let step = self.timing.walk.get().saturating_sub(words) / rows;
        let blocking = self
            .timing
            .stretches
            .iter()
            .filter_map(|s| s.wcet)
            .map(|m| 3 * m.get())
            .chain([3 * self.timing.dispatch.1.get(), at(interface.idle()), 3 * step])
            .max()
            .unwrap_or(0);
        let mut items = Vec::new();
        for t in 0..nt {
            items.push(Item {
                root: nj + t,
                release: Release::Run,
                limit: self.lir.tasks[t].every.map(Limit::Every),
            });
        }
        for j in 0..nj {
            let a = self.timing.activations[j];
            let job = &self.hir.jobs[self.roots.jobs[j]];
            let deadline = job.deadline().map(Limit::Deadline);
            // A job with no bound on its activations, such as the lowest one going round without
            // sleeping, is listed only where it declares a limit, which it then can't be shown
            // within. The DSKY job's items are counted where it interferes, from the rates that bring them.
            let unbounded = a.start.is_none() || a.wake.is_none();
            let declared = deadline.is_some() || job.period().is_some();
            if self.dsky[j].is_some() || (unbounded && !declared) {
                continue;
            }
            items.push(Item {
                root: j,
                release: Release::Start,
                limit: deadline,
            });
            if self.sites[j] > 0 || self.gaps[j].is_some() {
                items.push(Item {
                    root: j,
                    release: Release::Wake,
                    limit: deadline.or(job.period().map(Limit::Period)),
                });
            }
        }
        let Rounds {
            mut state,
            first,
            mut bounds,
            settled,
            mut last_sets,
            over,
        } = self.rounds(interface, sets, blocking, &items, false);
        // What each one past its limit must cut: the rounds again, with each such one counted at
        // its limit, as it will be once cut to fit, so what waits on it keeps a bound. Those
        // rounds give only these cuts: every other finding is the program's as it is. The cut
        // takes a grid of windows, so it's solved once, where they settle.
        let past = |(b, o): (&Bound, &Option<u64>)| matches!(b, Bound::Over(_)) || (*b == Bound::Unbounded && o.is_some());
        let cuts: Vec<Option<u64>> = if bounds.iter().zip(&over).any(past) {
            let mut fitted = self.rounds(interface, sets, blocking, &items, true);
            fitted.state.held = self.held_at(&fitted.state);
            let (_, busy) = self.busy(interface, &fitted.state, blocking, sets);
            items
                .iter()
                .zip(bounds.iter().zip(&over))
                .zip(&fitted.bounds)
                .map(|((item, was), &fit)| match fit {
                    Bound::Over(_) if fitted.settled && past(was) => {
                        let b = (blocking, busy[item.root]);
                        match self.respond(interface, &fitted.state, item, b, sets, (fit, true)) {
                            Bound::Over(v) => Some(v),
                            _ => None,
                        }
                    }
                    _ => None,
                })
                .collect()
        } else {
            vec![None; items.len()]
        };
        if !settled {
            bounds.fill(Bound::Unbounded);
            state.busy.fill(None);
            last_sets.fill(None);
            state.steps.fill(STEPS);
        }
        if settled {
            self.storms(interface, &state, &first, sets);
        }
        let alarms = self.alarms(interface, settled.then_some(&state), sets, &last_sets);
        let of: Vec<Response> = items
            .iter()
            .zip(bounds.iter().zip(&over).zip(&cuts))
            .map(|(item, ((&bound, &over), &cut))| Response {
                name: if item.root < nj {
                    self.lir.jobs[item.root].name
                } else {
                    self.lir.tasks[item.root - nj].name
                },
                root: item.root,
                release: item.release,
                bound,
                limit: item.limit,
                over: over.filter(|_| bound == Bound::Unbounded),
                cut,
            })
            .collect();
        Responses {
            blocking,
            busy: last_sets,
            of,
            steps: (self.lir.tasks.iter().zip(&state.steps))
                .map(|(t, &k)| (t.timer == Timer::T3).then(|| u8::try_from(k).expect("1 to 4")))
                .collect(),
            alarms,
        }
    }

    /// The rounds of [`Self::responses`] from all zeros, until they settle or reach their cap.
    /// With `fitted`, a response past its limit counts as at it from the next round on.
    fn rounds(&self, interface: &Interface, sets: &[(Vec<usize>, u16)], blocking: u64, items: &[Item], fitted: bool) -> Rounds {
        let (nj, nt) = (self.lir.jobs.len(), self.lir.tasks.len());
        let mut state = State {
            busy: vec![Some(0); nj + nt],
            resp: vec![Some(0); nj + nt],
            steps: vec![1; nt],
            walk: Some(3 * self.timing.walk.get()),
            held: vec![false; nj],
        };
        state.held = self.held_at(&state);
        let first = state.clone();
        let mut bounds = vec![Bound::Met(0); items.len()];
        let rounds = 4 * (nj + nt + 4);
        let mut settled = false;
        let mut last_sets = vec![Some(0); sets.len()];
        // Each item's Over in any round, for [`Response::over`].
        let mut over = vec![None; items.len()];
        for _ in 0..rounds {
            state.held = self.held_at(&state);
            let (per_set, busy) = self.busy(interface, &state, blocking, sets);
            last_sets = per_set;
            let new: Vec<Bound> = items
                .iter()
                .zip(&bounds)
                .map(|(item, &last)| self.respond(interface, &state, item, (blocking, busy[item.root]), sets, (last, false)))
                .collect();
            for (o, b) in over.iter_mut().zip(&new) {
                if let Bound::Over(v) = *b {
                    *o = Some(o.map_or(v, |u: u64| u.max(v)));
                }
            }
            let mut next = State {
                busy,
                resp: vec![Some(0); nj + nt],
                steps: state.steps.clone(),
                walk: self.walk_bound(interface, &state),
                held: vec![false; nj],
            };
            for (item, bound) in items.iter().zip(&new) {
                let value = match *bound {
                    Bound::Over(_) if fitted => item.limit.map(|l| u64::from(l.cs()) * CS),
                    b => b.value(),
                };
                let r = &mut next.resp[item.root];
                *r = r.zip(value).map(|(a, b)| a.max(b));
                if item.release == Release::Run {
                    let t = item.root - nj;
                    let k = match (value, self.lir.tasks[t].every) {
                        (Some(r), Some(e)) => r.div_ceil(u64::from(e) * CS).clamp(1, STEPS),
                        (Some(_), None) => 1,
                        (None, _) => STEPS,
                    };
                    next.steps[t] = next.steps[t].max(k);
                }
            }
            // Roots with no item (the DSKY job, or one with no bound and no limit) keep a response of 0:
            // nothing waits on their saves' timing but their own requests, which the load bounds.
            let same = next.busy == state.busy && next.resp == state.resp && next.steps == state.steps && next.walk == state.walk;
            state = next;
            bounds = new;
            if same {
                settled = true;
                break;
            }
        }
        Rounds {
            state,
            first,
            bounds,
            settled,
            last_sets,
            over,
        }
    }

    /// E1005 for a task that can select again before a select's walk ends (load.md 5.5): a select
    /// that lands mid-walk refills it, so selects coming faster than walks would keep `CHANJOB`
    /// from ever dispatching. A walk is its steps and the interrupt-level work that comes while
    /// they run. Only a task can select mid-walk: no job runs until the walk ends. Walks that come
    /// this often fill the CPU, so the busy period can have no bound (E1006): then the walk is
    /// judged on `first`, the fixpoint's start, where no root has yet waited, which counts only
    /// the interrupts that must come.
    fn storms(&mut self, interface: &Interface, state: &State, first: &State, sets: &[(Vec<usize>, u16)]) {
        let nj = self.lir.jobs.len();
        let steps = 3 * self.timing.walk.get();
        for t in 0..self.lir.tasks.len() {
            if self.burst(&self.roots.task_reached(t).bodies, |m| m.select) == 0 {
                continue;
            }
            let mut with: Vec<usize> = sets
                .iter()
                .filter(|(s, _)| s.contains(&(nj + t)))
                .flat_map(|(s, _)| s.iter().copied())
                .collect();
            if with.is_empty() {
                with = (0..nj + self.lir.tasks.len()).collect();
            }
            with.sort_unstable();
            with.dedup();
            let judge = |state: &State| {
                let walk = solve(steps, LIMIT, |w| {
                    Some(steps + self.interrupt_work(interface, state, &with, None, w)?)
                });
                let Bound::Met(walk) = walk else { return None };
                Some((walk, self.storm_runs(t, walk, state, &mut Vec::new())?))
            };
            let Some((walk, runs)) = judge(state).or_else(|| judge(first)) else {
                continue;
            };
            if runs < 2 {
                continue;
            }
            let task = &self.hir.tasks[self.roots.tasks[t]];
            let d = Diagnostic::error(
                Code::NeverSleeps,
                format!(
                    "task {} can select again before its select's walk ends: it can run {runs} times in a walk of {} mct",
                    self.interner.get(self.lir.tasks[t].name),
                    walk.div_ceil(3)
                ),
                task.span,
                "it selects",
            )
            .with_note("a select mid-walk starts the walk again, so no job would run")
            .with_help("run it less often, or select from a job");
            self.findings.push(d);
        }
    }

    /// Task `t`'s runs in a walk of `w` that interrupts alone can bring: its grid's, and one for
    /// each arm by a task. A job's arm can't come in a walk, as no job runs, so an arm made before
    /// it adds at most one select, which ends. `None` where tasks arm each other round.
    fn storm_runs(&self, t: usize, w: u64, state: &State, path: &mut Vec<usize>) -> Option<u64> {
        if path.contains(&t) {
            return None;
        }
        path.push(t);
        let nj = self.lir.jobs.len();
        let task = self.roots.tasks[t];
        let every = self.lir.tasks[t].every;
        let mut sum = every.map_or(0, |e| w.div_ceil(u64::from(e) * CS));
        for r in 0..self.lir.tasks.len() {
            if r == t && every.is_some() {
                continue;
            }
            let arms = self.burst(&self.roots.task_reached(r).bodies, |m| m.arms.contains(&task) || m.any_arm);
            if arms > 0 {
                sum += self.storm_runs(r, w + state.resp[nj + r]?, state, path)?;
            }
        }
        path.pop();
        Some(sum)
    }

    /// Each job's [`super::Check::held`] at `state`.
    fn held_at(&self, state: &State) -> Vec<bool> {
        (0..self.lir.jobs.len())
            .map(|j| self.held(j, |x| self.first_select(x, state)))
            .collect()
    }

    /// A select's walk at `state`: its steps and the interrupt-level work of every root in
    /// them. No job runs until it ends, so nothing else holds it.
    fn walk_bound(&self, interface: &Interface, state: &State) -> Option<u64> {
        let all: Vec<usize> = (0..self.lir.jobs.len() + self.lir.tasks.len()).collect();
        let steps = 3 * self.timing.walk.get();
        solve(steps, LIMIT, |w| {
            Some(steps + self.interrupt_work(interface, state, &all, None, w)?)
        })
        .value()
    }

    /// E1007 and E1008 for each response over its limit or with no bound.
    pub(super) fn misses(&mut self, responses: &Responses) {
        let over = responses
            .of
            .iter()
            .any(|r| matches!(r.bound, Bound::Over(_)) || r.over.is_some());
        for r in &responses.of {
            self.miss(r, over);
        }
    }

    /// A response with no bound after an E1006 or E1003, or beside one past its limit (`over`), isn't
    /// reported: that's its cause, or the first thing to fix (8.7).
    fn miss(&mut self, r: &Response, over: bool) {
        let Some(limit) = r.limit else { return };
        let caused = |d: &Diagnostic| matches!(d.code, Code::Overload | Code::PeriodNeeded);
        if r.bound == Bound::Unbounded && self.findings.iter().any(caused) {
            return;
        }
        // One past its limit is reported with its cut, taken with the rest fitted ([`Response::cut`]).
        // Where those rounds didn't settle, one seen past its limit before a later round lost its
        // bound is reported as past it: every round climbs from under the fixpoint, so that
        // round's cut is a true 'at least'. The rest then have no bound because of it.
        let least = if r.bound == Bound::Unbounded && r.cut.is_none() {
            "at least "
        } else {
            ""
        };
        let bound = match (r.bound, r.cut, r.over) {
            (Bound::Over(_) | Bound::Unbounded, Some(v), _) | (Bound::Unbounded, None, Some(v)) => Bound::Over(v),
            (b, _, _) => b,
        };
        if bound == Bound::Unbounded && over {
            return;
        }
        let nj = self.lir.jobs.len();
        let cs = u64::from(limit.cs()) * CS;
        let (what, span) = if r.root < nj {
            let release = if r.release == Release::Start { "start" } else { "wake" };
            (
                format!("job {}'s response to a {release}", self.interner.get(r.name)),
                self.hir.jobs[self.roots.jobs[r.root]].span,
            )
        } else {
            (
                format!("task {}'s response", self.interner.get(r.name)),
                self.hir.tasks[self.roots.tasks[r.root - nj]].span,
            )
        };
        let code = match limit {
            Limit::Deadline(_) => Code::DeadlineMissed,
            Limit::Period(_) | Limit::Every(_) => Code::PeriodOverrun,
        };
        let over = |v: u64| (v - cs).div_ceil(3);
        let (message, label) = match bound {
            Bound::Met(v) if v <= cs => return,
            Bound::Met(v) => (
                format!(
                    "{what} is {} mct, over its {} of {} cs by {} mct",
                    v.div_ceil(3),
                    limit.name(),
                    limit.cs(),
                    over(v)
                ),
                format!("{} mct in the worst case", v.div_ceil(3)),
            ),
            Bound::Over(v) => (
                format!(
                    "{what} is over its {} of {} cs by {least}{} mct",
                    limit.name(),
                    limit.cs(),
                    over(v)
                ),
                "past its limit".to_string(),
            ),
            Bound::Unbounded => (
                format!(
                    "{what} has no bound, so it can't be shown within its {} of {} cs",
                    limit.name(),
                    limit.cs()
                ),
                "no bound".to_string(),
            ),
        };
        let mut d = Diagnostic::error(code, message, span, label);
        if bound == Bound::Unbounded {
            d = d.with_note("something it waits on has no bound: a response past its limit, or work that never settles");
        }
        if matches!(bound, Bound::Over(_)) {
            d = d.with_note(
                "cut that much from what comes once in its window and it fits, with what's over its limit counted at it",
            );
        }
        self.findings
            .push(d.with_help("make the code it waits on shorter, or run it less often"));
    }

    /// The interrupt-level busy periods: for each set, the least `I` with `I = blocking + the
    /// interrupt-level work its roots can bring in `I` (8.1); and for each root, the longest of
    /// the sets it's in, or of all the roots together where it's in none.
    fn busy(
        &self,
        interface: &Interface,
        state: &State,
        blocking: u64,
        sets: &[(Vec<usize>, u16)],
    ) -> (Vec<Option<u64>>, Vec<Option<u64>>) {
        let n = self.lir.jobs.len() + self.lir.tasks.len();
        let solve_for = |roots: &[usize]| {
            solve(0, LIMIT, |w| {
                Some(blocking + self.interrupt_work(interface, state, roots, None, w)?)
            })
            .value()
        };
        let per_set: Vec<Option<u64>> = sets.iter().map(|(roots, _)| solve_for(roots)).collect();
        let mut all = None;
        let per_root = (0..n)
            .map(|r| {
                let mut of = sets
                    .iter()
                    .zip(&per_set)
                    .filter(|((s, _), _)| s.contains(&r))
                    .map(|(_, &b)| b)
                    .peekable();
                if of.peek().is_none() {
                    return *all.get_or_insert_with(|| solve_for(&(0..n).collect::<Vec<_>>()));
                }
                of.try_fold(0, |m, b| b.map(|b| m.max(b)))
            })
            .collect();
        (per_set, per_root)
    }
    /// The work at interrupt level that can come in a window of `w`: `roots`' tasks' runs and
    /// jobs' wakes (but `except`'s), the interrupts, and the counters.
    pub(super) fn interrupt_work(
        &self,
        interface: &Interface,
        state: &State,
        roots: &[usize],
        except: Option<usize>,
        w: u64,
    ) -> Option<u64> {
        let mut sum = self.due_work(interface, state, roots, except, w)? + self.t4rupt_in(interface, w);
        let round = self.t5rupt(interface);
        let passes = round.passes(w);
        sum += passes * 3 * round.cost;
        sum += self.downrupt_in(interface, w);
        sum += 3 * self.timing.at(&interface.handler(Rupt::Stub).cost).get();
        Some(sum + counters_in(interface, w))
    }

    /// T4RUPT's runs in a window of `w`, by kind (interface::Tick): a `pass` each run, a send's
    /// more each other run and the 120 ms run's more each tick.
    pub(super) fn t4rupt_in(&self, interface: &Interface, w: u64) -> u64 {
        let t4 = interface.handler(Rupt::T4);
        let Some(every) = t4.every else { return 0 };
        let cost = self.timing.at(&t4.cost).get();
        match t4.tick {
            Some(tick) => {
                let (pass, send) = (tick.pass.get(), tick.send.get());
                w.div_ceil(every * CS) * 3 * pass
                    + w.div_ceil(2 * every * CS) * 3 * (send - pass)
                    + w.div_ceil(tick.every * CS) * 3 * cost.saturating_sub(send)
            }
            None => w.div_ceil(every * CS) * 3 * cost,
        }
    }

    /// DOWNRUPT's runs in a window of `w`, one each 20 ms.
    pub(super) fn downrupt_in(&self, interface: &Interface, w: u64) -> u64 {
        let down = interface.handler(Rupt::Down);
        let every = down.every.expect("DOWNRUPT always comes");
        w.div_ceil(every * CS) * 3 * self.timing.at(&down.cost).get()
    }

    /// The T3RUPT work that can come due in a window of `w`: `roots`' tasks' runs and jobs'
    /// wakes, but `except`'s, each with T3RUPT's own cost.
    pub(super) fn due_work(
        &self,
        interface: &Interface,
        state: &State,
        roots: &[usize],
        except: Option<usize>,
        w: u64,
    ) -> Option<u64> {
        let nj = self.lir.jobs.len();
        let t3 = 3 * self.timing.at(&interface.handler(Rupt::T3).cost).get();
        let per_due = interface.per_due();
        let wake = 3 * self.timing.at(&per_due.wake).get();
        let mut sum = 0;
        for &r in roots.iter().filter(|&&r| Some(r) != except) {
            if r < nj {
                sum += self.wakes_in(r, w, state)? * (t3 + wake);
            } else {
                let t = r - nj;
                sum += self.runs_in(t, w, state)? * (self.task_run(t, state.steps[t]) + 3 * self.task_entry(interface, t));
            }
        }
        Some(sum)
    }

    /// T5RUPT's round: with T5 tasks, armed or not, their `every`, a run for each in it, the
    /// least wait between two runs ([`crate::lir::Lir::t5_round`]), and a run's cost, its `task`
    /// less the task's code; with none, one run each 10 cs at its `cost`.
    pub(super) fn t5rupt(&self, interface: &Interface) -> T5Round {
        let h = interface.handler(Rupt::T5);
        let round = self.lir.t5_round();
        match round.iter().min() {
            Some(&gap) => T5Round {
                every: round.iter().map(|&cs| u64::from(cs)).sum(),
                runs: u64::try_from(round.len()).expect("runs fit"),
                gap: u64::from(gap),
                cost: self.timing.at(interface.t5_task()).get(),
            },
            None => {
                let every = h.every.expect("T5RUPT always comes");
                T5Round {
                    every,
                    runs: 1,
                    gap: every,
                    cost: self.timing.at(&h.cost).get(),
                }
            }
        }
    }

    /// T5RUPT's dearest run with a T5 task, less the task's code, in thirds: its `task`
    /// ([`Self::t5rupt`]). The select steps a T5 task's row itself, so no run has one to step.
    pub(super) fn t5_run(&self, interface: &Interface) -> u64 {
        3 * self.t5rupt(interface).cost
    }

    /// T5 task `t`'s longest T5RUPT run, in thirds: its own code and T5RUPT's.
    pub(super) fn t5_task_run(&self, interface: &Interface, state: &State, t: usize) -> u64 {
        self.task_run(t, state.steps[t]) + self.t5_run(interface)
    }

    /// What a run of task `t` costs besides its own code, in mct: T3RUPT's and its due entry's. A
    /// T5 task's is T5RUPT's, which comes whether the task runs or not ([`Self::t5rupt`]).
    pub(super) fn task_entry(&self, interface: &Interface, t: usize) -> u64 {
        match self.lir.tasks[t].timer {
            Timer::T3 => {
                self.timing.at(&interface.handler(Rupt::T3).cost).get() + self.timing.at(&interface.per_due().task).get()
            }
            Timer::T5 => 0,
        }
    }

    /// Task `t`'s run at `steps` of `TASKNEXT`, in thirds.
    pub(super) fn task_run(&self, t: usize, steps: u64) -> u64 {
        let row = self.lir.tasks[t].row;
        let run = self.timing.segments.iter().find(|s| s.kind == SegmentKind::Task(row));
        3 * run.map_or(0, |s| s.wcet_at(steps).get())
    }

    /// One response, solved to its fixpoint from the last round's values.
    /// With `cut`, one past its limit is `Over` by its least cut ([`solve_with`]).
    fn respond(
        &self,
        interface: &Interface,
        state: &State,
        item: &Item,
        (blocking, busy): (u64, Option<u64>),
        sets: &[(Vec<usize>, u16)],
        (last, cut): (Bound, bool),
    ) -> Bound {
        if busy.is_none() {
            return Bound::Unbounded;
        }
        let nj = self.lir.jobs.len();
        let limit = item.limit.map_or(LIMIT, |l| u64::from(l.cs()) * CS);
        // The roots that can run with it, and the most background of a program it's in. Every
        // set it's in at once, not one program's: a select in the window brings the next one's.
        let mut with: Vec<usize> = sets
            .iter()
            .filter(|(s, _)| s.contains(&item.root))
            .flat_map(|(s, _)| s.iter().copied())
            .collect();
        with.sort_unstable();
        with.dedup();
        let background = sets
            .iter()
            .filter(|(s, _)| s.contains(&item.root))
            .map(|&(_, b)| u64::from(b))
            .max()
            .unwrap_or(0);
        // Each round climbs from the last one's value, which is under the new fixpoint.
        let start = match last {
            Bound::Met(v) => v,
            Bound::Over(_) | Bound::Unbounded => 0,
        };
        if item.root >= nj {
            let t = item.root - nj;
            if self.lir.tasks[t].timer == Timer::T5 {
                return self.t5_response(interface, state, t, (blocking, &with, background), (start, limit, cut));
            }
            let own = self.task_run(t, state.steps[t]) + 3 * self.task_entry(interface, t);
            return solve_with(start, limit, cut, |w| {
                let others = self.interrupt_work(interface, state, &with, Some(item.root), w)?;
                Some(blocking + own + others + (background * w).div_ceil(100))
            });
        }
        let j = item.root;
        let a = self.timing.activations[j];
        let (Some(c_start), Some(c_wake)) = (a.start, a.wake) else {
            return Bound::Unbounded;
        };
        let c = 3 * match item.release {
            Release::Wake => c_wake.get(),
            _ => c_start.get(),
        };
        let switch = 3 * (self.timing.switch.get() - self.timing.walk.get());
        let walk = 3 * self.timing.walk.get();
        let priority = |k: usize| self.lir.jobs[k].priority;
        // A wake comes after MAIN's run and its select's walk, where that select comes first.
        let before: Vec<usize> = (0..nj)
            .filter(|&x| item.release == Release::Wake && self.listed.contains(&j) && self.first_select(x, state))
            .collect();
        let jobs: Vec<usize> = with
            .iter()
            .copied()
            .filter(|&k| k < nj && k != j && !before.contains(&k))
            .collect();
        // One lower job, or one of the same priority, may be running: it goes on to its next
        // switch point.
        let mut lower = 0;
        for &l in jobs.iter().filter(|&&l| priority(l) <= priority(j)) {
            let Some(run) = self.timing.runs[l] else {
                return Bound::Unbounded;
            };
            lower = lower.max(3 * run.get() + switch);
        }
        // A wake's T3 latency is in the interrupt-level work counted from the release: what the
        // busy period adds besides is its blocking.
        if item.release == Release::Wake {
            lower = lower.max(blocking);
        }
        let higher: Vec<usize> = jobs.iter().copied().filter(|&h| priority(h) >= priority(j)).collect();
        let selectors: Vec<(usize, super::Burst)> = with
            .iter()
            .filter_map(|&x| {
                let burst = if x < nj {
                    self.request_burst(x, |_| false, |_| true)
                } else {
                    (self.burst(&self.roots.task_reached(x - nj).bodies, |m| m.select).min(1), 0, 0)
                };
                (burst != (0, 0, 0)).then_some((x, burst))
            })
            .collect();
        // A wake comes after the job's first start: a select that must come before it isn't in
        // a wake's window.
        let selectors: Vec<(usize, super::Burst)> = selectors
            .into_iter()
            .filter(|&(x, _)| item.release != Release::Wake || !(self.selects_before_start(x, j) || before.contains(&x)))
            .collect();
        // A wake's own job's selects: those of one activation, where its releases are at least
        // `release_gap` apart and each of its responses is within that, so an earlier activation's
        // walk, in that one's response, is over before this one's release.
        let gap = self.release_gap[j].map(|g| u64::from(g) * CS);
        let own = self.own_selects[j].map(u64::from);
        let (own_apart, own_selects) = match (item.release, gap, own, state.resp[j]) {
            (Release::Wake, Some(p), Some(n), Some(r)) if r <= p => (true, n),
            _ => (false, 0),
        };
        solve_with(start, limit, cut, |w| {
            let mut sum = lower + c;
            for &h in &higher {
                sum += self.job_interference(h, w, state, switch)?;
            }
            let mut selects = Vec::new();
            for &(x, burst) in &selectors {
                let window = w + state.resp[x]?;
                let n = if x < nj {
                    self.committed_in(x, burst, window, state, &mut Vec::new())?
                } else {
                    u64::from(burst.0) * self.runs_in(x - nj, window, state)?
                };
                let n = if x == j && own_apart { n.min(own_selects) } else { n };
                selects.push((x, burst, window, n));
            }
            sum += self.apart(&selects, state)? * walk;
            sum += self.interrupt_work(interface, state, &with, None, w)?;
            Some(sum + (background * w).div_ceil(100))
        })
    }

    /// A T5 task's response: T5RUPT is above every interrupt the runtime takes but T6RUPT's
    /// stub, and handlers don't nest, so it waits for one thing at most besides the stub: an
    /// interrupts-off stretch (a select's step among them) or another handler's run, T4RUPT's, a
    /// T3RUPT batch of the sets it's in, or T5RUPT's with another T5 task. Then its own T5RUPT run, and the counters throughout.
    fn t5_response(
        &self,
        interface: &Interface,
        state: &State,
        t: usize,
        (blocking, with, background): (u64, &[usize], u64),
        (start, limit, cut): (u64, u64, bool),
    ) -> Bound {
        let all: Vec<usize> = (0..self.lir.jobs.len() + self.lir.tasks.len()).collect();
        let roots = if with.is_empty() { &all[..] } else { with };
        let Bound::Met(batch) = self.t3_batch(interface, state, roots, background) else {
            return Bound::Unbounded;
        };
        let t4 = 3 * self.timing.at(&interface.handler(Rupt::T4).cost).get();
        let stub = 3 * self.timing.at(&interface.handler(Rupt::Stub).cost).get();
        let own = self.t5_task_run(interface, state, t);
        // Another T5 task's run, which a late one of them can still hold when this one's is due.
        let other = self
            .lir
            .t5_tasks()
            .into_iter()
            .filter(|&u| u != t)
            .map(|u| self.t5_task_run(interface, state, u))
            .max()
            .unwrap_or(0);
        let wait = blocking.max(t4).max(batch).max(other) + stub + own;
        solve_with(start, limit, cut, |w| {
            Some(wait + self.downrupt_in(interface, w) + counters_in(interface, w) + (background * w).div_ceil(100))
        })
    }

    /// Whether job `x` selects once in the program's life, and that select is the only way job
    /// `j` starts: `x` runs once (nothing requests it, as with MAIN, and it never sleeps), its one
    /// select is off every cycle, and nothing else requests `j`, nor `x` but through that select.
    /// Then the select's walk ends before `j`'s first start runs, so before any wake of `j`.
    fn selects_before_start(&self, x: usize, j: usize) -> bool {
        let nj = self.lir.jobs.len();
        if x >= nj || x == j || self.sites[x] > 0 || self.gaps[x].is_some() || self.dsky[x].is_some() {
            return false;
        }
        if self.job_burst(x, |m| m.select) != (0, 1, 0) {
            return false;
        }
        let job_j = self.roots.jobs[j];
        let requests = |r: usize, of: usize| {
            if r < nj {
                self.job_burst(r, self.starts_job(r, of)) != (0, 0, 0)
            } else {
                self.burst(&self.roots.task_reached(r - nj).bodies, self.starts_job(r, of)) > 0
            }
        };
        let starts_j = |m: &super::Makes| m.starts.contains(&job_j) || m.any_start;
        (0..nj + self.lir.tasks.len()).all(|r| !requests(r, x) && (r == x || !requests(r, j)))
            && self.job_burst(x, starts_j) == (0, 0, 0)
    }

    /// The sum of roots' counts (root, its burst, its window, its count), but for MAIN's select
    /// and the DSKY's V37s, which are 30 s apart (the `select` gap): every select starts V37's
    /// gap, and the fresh start does, so no V37 comes in the gap after MAIN's select nor before
    /// it, where MAIN selects within its response of the fresh start. Where both windows are
    /// shorter than the gap, only the larger of the two counts. MAIN here is a job as
    /// [`Self::selects_before_start`] takes one: nothing requests it, it runs once and selects
    /// once, off its cycle. A restart that runs MAIN's select again comes within its response too.
    fn apart(&self, counts: &[(usize, super::Burst, u64, u64)], state: &State) -> Option<u64> {
        let sum = counts.iter().map(|c| c.3).sum();
        let gated = counts.iter().find(|&&(r, (on, off, gated), _, _)| {
            self.dsky.get(r).is_some_and(Option::is_some) && (on, off) == (0, 0) && gated > 0
        });
        let Some(&(d, _, window_d, n_d)) = gated else {
            return Some(sum);
        };
        let gap = u64::from(self.dsky[d]?.items.select) * CS;
        let main = counts.iter().find(|&&(x, _, window, _)| {
            window.max(window_d) < gap && self.runs_once(x) && state.resp[x].is_some_and(|r| r < gap)
        });
        Some(match main {
            Some(&(_, _, _, n_x)) => sum - n_x - n_d + n_x.max(n_d),
            None => sum,
        })
    }

    /// Whether job `x`'s one select comes before any release of a listed job: `x` runs once (as
    /// [`Self::runs_once`]) and makes nothing else, each root but `x` and the DSKY job is in a
    /// program, and the DSKY job starts and arms nothing. Until a select only those run, and
    /// V37 waits its gap from the fresh start (`FRESHGO`), longer than `x`'s response. The select
    /// ends `x`, so its run is over then too.
    fn first_select(&self, x: usize, state: &State) -> bool {
        let nj = self.lir.jobs.len();
        // Its response is its start's, an item: one with no bound on its activations has none.
        if !self.runs_once(x) || self.timing.activations[x].start.is_none() || self.timing.activations[x].wake.is_none() {
            return false;
        }
        let quiet = |m: &super::Makes| m.starts.is_empty() && !m.any_start && m.arms.is_empty() && !m.any_arm;
        let only_select = |m: &super::Makes| quiet(m) && m.stops.is_empty() && !m.any_stop;
        let made =
            |bodies: &[BodyId], ok: &dyn Fn(&super::Makes) -> bool| bodies.iter().all(|b| self.makes.get(b).is_none_or(ok));
        if !made(&self.roots.reached(Context::Job(x)).bodies, &only_select) {
            return false;
        }
        let listed_tasks: Vec<usize> = self
            .lir
            .programs
            .iter()
            .flat_map(|p| &p.tasks)
            .map(|r| usize::from(r.number()) - 1)
            .collect();
        let others = (0..nj).all(|r| {
            r == x
                || self.listed.contains(&r)
                || (self.dsky[r].is_some() && made(&self.roots.reached(Context::Job(r)).bodies, &quiet))
        }) && (0..self.lir.tasks.len()).all(|t| listed_tasks.contains(&t));
        let gap = self.dsky.iter().flatten().next().map(|d| u64::from(d.items.select) * CS);
        others && gap.is_none_or(|g| state.resp[x].is_some_and(|r| r < g))
    }

    /// Whether job `x` runs once and selects once, off its cycle: nothing requests it, as MAIN.
    fn runs_once(&self, x: usize) -> bool {
        let nj = self.lir.jobs.len();
        x < nj
            && self.sites[x] == 0
            && self.gaps[x].is_none()
            && self.dsky[x].is_none()
            && self.job_burst(x, |m| m.select) == (0, 1, 0)
            && self.requesters[x].is_empty()
    }

    /// What higher job `h` can take from a window of `w`: each release's longest activation and
    /// its two switches, or the DSKY job's items and rounds, each with its two switches.
    fn job_interference(&self, h: usize, w: u64, state: &State, switch: u64) -> Option<u64> {
        if let Some(d) = self.dsky[h] {
            let (item, round) = d.costs.ok()?;
            let items = self.dsky_items_in(h, w, state)?;
            let rounds = self.dsky_rounds_in(h, w, state, &mut Vec::new())?;
            return Some(items * (3 * item + 2 * switch) + rounds * (3 * round + 2 * switch));
        }
        let a = self.timing.activations[h];
        let longest = 3 * a.start?.get().max(a.wake?.get());
        Some(self.releases_in(h, w, state)? * (longest + 2 * switch))
    }

    /// The DSKY job's items in a window of `w` besides its rounds: a key each least gap, no more
    /// than pinball's bucket takes, the lights test's end, and each select's PROG, counted as [`Self::committed_in`] does.
    fn dsky_items_in(&self, j: usize, w: u64, state: &State) -> Option<u64> {
        let items = self.dsky[j]?.items;
        // Keys at the crew's least gap, but past the bucket's first `burst`, one each `refill`.
        let keys = w
            .div_ceil(u64::from(items.key) * CS)
            .min(u64::from(items.burst) + w.div_ceil(u64::from(items.refill) * CS));
        let mut n = keys + w.div_ceil(u64::from(items.lights) * CS);
        let nj = self.lir.jobs.len();
        let mut selects = Vec::new();
        for r in 0..nj {
            let burst = self.request_burst(r, |_| false, |_| true);
            if burst != (0, 0, 0) {
                let window = w + state.resp[r]?;
                selects.push((r, burst, window, self.committed_in(r, burst, window, state, &mut Vec::new())?));
            }
        }
        n += self.apart(&selects, state)?;
        for t in 0..self.lir.tasks.len() {
            if self.burst(&self.roots.task_reached(t).bodies, |m| m.select) > 0 {
                n += self.runs_in(t, w + state.resp[nj + t]?, state)?;
            }
        }
        Some(n)
    }

    /// The DSKY job's rounds in a window of `w`: one each display slot, and the calls that bring
    /// one (`dsky_round`), as [`Self::committed_in`] counts them.
    fn dsky_rounds_in(&self, j: usize, w: u64, state: &State, path: &mut Vec<usize>) -> Option<u64> {
        if path.contains(&j) {
            return None;
        }
        path.push(j);
        let mut n = w.div_ceil(u64::from(self.dsky[j]?.items.slot) * CS);
        for r in (0..self.lir.jobs.len()).filter(|&r| r != j) {
            let burst = self.job_burst(r, |m| m.dsky_round);
            if burst != (0, 0, 0) {
                n += self.committed_in(r, burst, w + state.resp[r]?, state, path)?;
            }
        }
        path.pop();
        Some(n)
    }

    /// A root's releases in a window of `w`: a job's starts and wakes, a task's runs.
    fn releases_in(&self, r: usize, w: u64, state: &State) -> Option<u64> {
        let nj = self.lir.jobs.len();
        if r < nj {
            Some(self.starts_in(r, w, state, &mut Vec::new())? + self.wakes_in(r, w, state)?)
        } else {
            self.runs_in(r - nj, w, state)
        }
    }

    /// Job `j`'s wakes in a window of `w` (see the module's doc).
    fn wakes_in(&self, j: usize, w: u64, state: &State) -> Option<u64> {
        self.wakes_on(j, w, state, &mut Vec::new())
    }

    /// [`Self::wakes_in`] on `path`: the roots whose requests are being counted, jobs by index
    /// and tasks after them. A root on it requests itself round, which has no bound.
    fn wakes_on(&self, j: usize, w: u64, state: &State, path: &mut Vec<usize>) -> Option<u64> {
        let busy = state.busy[j]?;
        let starts = self.starts_in(j, w, state, path)?;
        let cycle = match self.gaps[j] {
            Some(g) => starts + (w + busy).div_ceil(u64::from(g) * CS),
            None => 0,
        };
        let counted = u64::from(self.sites[j]) * starts + cycle;
        // One wake entry, re-armed only by a sleep after it fires: wakes due at least `spacing`
        // apart, in the window and the busy period before it.
        Some(match self.spacing[j] {
            Some(g) => counted.min(1 + (w + busy) / (u64::from(g) * CS)),
            None => counted,
        })
    }

    /// Job `j`'s starts in a window of `w`: its requesters' (a select is its root's request), or
    /// one if it has none, MAIN's fresh start or an abort's (a failure, 15). Where those have no
    /// bound (a cycle of requests, or a requester with none), a declared `period:` bounds them, as
    /// it does the load's; `None` without one.
    fn starts_in(&self, j: usize, w: u64, state: &State, path: &mut Vec<usize>) -> Option<u64> {
        let declared = self.hir.jobs[self.roots.jobs[j]].period();
        let depth = path.len();
        let requested = self.requested_in(j, w, state, path);
        path.truncate(depth);
        // Starts at least the select gap less a walk apart ([`super::Check::held`]).
        let held = state.held[j]
            .then(|| (u64::from(self.dsky.iter().flatten().next()?.items.select) * CS).checked_sub(state.walk?))
            .flatten()
            .filter(|&apart| apart > 0)
            .map(|apart| 1 + w / apart);
        let requested = requested.map(|n| held.map_or(n, |h| n.min(h)));
        requested.or_else(|| declared.map(|p| w.div_ceil(u64::from(p) * CS).max(1)))
    }

    /// [`Self::starts_in`] from its requesters alone.
    fn requested_in(&self, j: usize, w: u64, state: &State, path: &mut Vec<usize>) -> Option<u64> {
        if path.contains(&j) {
            return None;
        }
        path.push(j);
        let nj = self.lir.jobs.len();
        let mut requests = Vec::new();
        for &(r, burst) in &self.requesters[j] {
            let window = w + state.resp[r]?;
            let n = if r < nj {
                self.committed_in(r, burst, window, state, path)?
            } else {
                u64::from(burst.0) * self.runs_on(r - nj, window, state, path)?
            };
            requests.push((r, burst, window, n));
        }
        path.pop();
        Some(self.apart(&requests, state)?.max(1))
    }

    /// What job `r` commits in a window of `w` with `burst` from `job_burst`: its releases times
    /// the states on a cycle, its starts times those off them; the DSKY job's rounds times those
    /// that show a noun, its display slots times the rest, and each `select` times the gated. `None` for a job whose releases
    /// have no bound.
    fn committed_in(
        &self,
        r: usize,
        (on, off, gated): super::Burst,
        w: u64,
        state: &State,
        path: &mut Vec<usize>,
    ) -> Option<u64> {
        if let Some(d) = self.dsky[r] {
            let rounds = if on > 0 {
                let depth = path.len();
                let rounds = self.dsky_rounds_in(r, w, state, path);
                path.truncate(depth);
                rounds?
            } else {
                0
            };
            return Some(
                u64::from(on) * rounds
                    + u64::from(off) * w.div_ceil(u64::from(d.items.slot) * CS)
                    + u64::from(gated) * w.div_ceil(u64::from(d.items.select) * CS),
            );
        }
        if self.timing.activations[r].start.is_none() || self.timing.activations[r].wake.is_none() {
            return None;
        }
        let starts = self.starts_in(r, w, state, path)?;
        let wakes = if on > 0 { self.wakes_on(r, w, state, path)? } else { 0 };
        Some(u64::from(on) * (starts + wakes) + u64::from(off) * starts)
    }

    /// Task `t`'s runs in a window of `w`: its grid's, and one for each arm.
    fn runs_in(&self, t: usize, w: u64, state: &State) -> Option<u64> {
        self.runs_on(t, w, state, &mut Vec::new())
    }

    fn runs_on(&self, t: usize, w: u64, state: &State, path: &mut Vec<usize>) -> Option<u64> {
        let nj = self.lir.jobs.len();
        if path.contains(&(nj + t)) {
            return None;
        }
        path.push(nj + t);
        let every = self.lir.tasks[t].every;
        let mut sum = every.map_or(0, |e| w.div_ceil(u64::from(e) * CS));
        for &(r, burst) in &self.armers[t] {
            let window = w + state.resp[r]?;
            sum += if r < nj {
                self.committed_in(r, burst, window, state, path)?
            } else {
                u64::from(burst.0) * self.runs_on(r - nj, window, state, path)?
            };
        }
        path.pop();
        Some(sum)
    }
}

/// The counters' increments in a window of `w`, in thirds.
pub(super) fn counters_in(interface: &Interface, w: u64) -> u64 {
    let c = interface.counters();
    (w.div_ceil(c.every * CS) * c.clocks + w.div_ceil(c.overflow * CS)) * 3 * c.cost.get()
}

/// The least fixpoint of `f` from `start`, by iterating: `Unbounded` if `f` has none, and
/// `Over` the first iterate past `limit`.
pub(super) fn solve(start: u64, limit: u64, f: impl FnMut(u64) -> Option<u64>) -> Bound {
    solve_with(start, limit, false, f)
}

/// [`solve`], and with `cut`, `Over(limit + cut)` where it passes `limit`, with `cut` the least
/// `f(w) - w` of the windows `w` up to `limit` it tries (the iterates, and a grid up to `limit`):
/// work that comes once in the window, cut by that much, gives `f` a fixpoint at that `w`. Under
/// the fixpoint `R` every `f(w)` is over `w`, and `cut <= f(limit) - limit <= R - limit`, so
/// that's still under `R`.
pub(super) fn solve_with(start: u64, limit: u64, cut: bool, mut f: impl FnMut(u64) -> Option<u64>) -> Bound {
    let mut w = start;
    let mut tried = Vec::new();
    for _ in 0..100_000 {
        let Some(next) = f(w) else {
            return Bound::Unbounded;
        };
        if next > limit {
            return Bound::Over(if cut {
                limit + least_cut(limit, next - w, &tried, &mut f)
            } else {
                next
            });
        }
        tried.push((w, next));
        if next <= w {
            return Bound::Met(w);
        }
        w = next;
    }
    Bound::Unbounded
}

/// At most this many windows a solve past its limit tries for its least cut, besides its iterates.
const GRID: u64 = 4096;

/// The least `f(w) - w` of the windows `solve` went through (`tried`, each `(w, f(w))`), the
/// windows up to `limit` [`GRID`] steps apart, and those each whole cs (at most [`GRID`] of them):
/// `first` where none is less.
fn least_cut(limit: u64, first: u64, tried: &[(u64, u64)], f: &mut impl FnMut(u64) -> Option<u64>) -> u64 {
    let mut cut = first;
    for &(w, next) in tried {
        cut = cut.min(next.saturating_sub(w));
    }
    // Releases every `n` cs count one more just past each whole cs, so `f(w) - w` is least just
    // under one: the second grid tries each whole cs.
    for step in [limit.div_ceil(GRID).max(1), CS.max(limit.div_ceil(GRID * CS) * CS)] {
        let mut w = step.min(limit);
        loop {
            if let Some(next) = f(w) {
                cut = cut.min(next.saturating_sub(w).max(1));
            }
            if w == limit {
                break;
            }
            w = (w + step).min(limit);
        }
    }
    cut
}
