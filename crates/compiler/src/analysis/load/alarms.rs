//! The hardware alarms (load.md 9): the Rupt Lock (E1009) and the Night Watchman (E1010). They
//! restart the computer whatever the program wanted, so they are errors everywhere, with no
//! header that makes them notes.
//!
//! The Rupt Lock trips on 140 ms with no interrupt, or in one handler run. So:
//! - every interrupts-off stretch, the job code's and the runtime's (the dispatch, the idle loop,
//!   a select's step), is at most 2464 mct: the next interrupt that's always due (T5RUPT, at most
//!   100 ms after the last) waits for it, or a GOJAM cuts it and interrupts come at the restart's
//!   window, 1 cs after its `TS TIME3`. A stretch that ends in a restart is bounded to `RSTHW`;
//!   one round a loop with interrupts off has no bound;
//! - each handler run is under 139 ms: T4RUPT, T5RUPT, DOWNRUPT and the stub, and a T3RUPT
//!   batch with every task and wake that can come due while it runs (that needs interrupt-level
//!   load under 100%, or it's E1006);
//! - no `@asm` starts a T5 task, whose period and cost the compiler can't see.
//!
//! The Night Watchman trips on 640 ms with no access to `NEWJOB`, which every switch point makes:
//! a yield, a sleep, a job's end. So each job's longest run between switch points, with the
//! interrupt-level work that can come in it and the background, is under 639 ms. A touch (load.md
//! 9.2), a bare `CA NEWJOB` that ends a watch run without being a switch point, would tighten it
//! where a restartable job's committed actions run long; no program needs it yet.
//!
//! Not checked yet: the restart path itself (check 2), the runtime's and the program's largest
//! save redone, which every restart test runs with the alarms on.

use super::rta::{State, counters_in, solve};
use super::{Bound, Check, Interface, Rupt};
use crate::analysis::wcet::Stretch;
use crate::hir::Timer;
use crate::lir::Item;
use syntax::{Code, Diagnostic, Span};

/// Thirds of an MCT in a millisecond, and in a centisecond.
const MS: u64 = 256;
const CS: u64 = 2560;

/// The Rupt Lock's and the Night Watchman's windows, less the margin `m` for the scaler's phase
/// step and the counter cycles they hold (load.md 9.1).
const RUPT_LOCK: u64 = 140 * MS;
const WATCHMAN: u64 = 640 * MS;
const MARGIN: u64 = MS;

/// The longest time between two interrupts that always come, with no T5 task: T5RUPT's 100 ms.
const GAP: u64 = 100 * MS;

/// From a restart's `GOPROG` to `RSTHW`'s `TS TIME3`, after which the window's T3RUPT comes
/// within 1 cs (measured by `runtime::a_gojam_in_a_stretch_leaves_the_rupt_lock_to_the_restart_window`).
const TO_WINDOW: u64 = 3 * 10;

/// A stretch's longest time, in thirds, under check 1: `G + S + to_window + 1 cs + m < 140 ms`.
/// That's 2464 mct.
pub const STRETCH: u64 = RUPT_LOCK - GAP - TO_WINDOW - CS - MARGIN - 1;

/// A handler run's longest time, and a job's watch run's, in thirds.
pub const HANDLER: u64 = RUPT_LOCK - MARGIN - 1;
pub const WATCH: u64 = WATCHMAN - MARGIN - 1;

/// What the alarm checks found: each value in thirds of an MCT, `None` where it has no bound.
#[derive(Debug, Clone, PartialEq, Eq, Default)]
pub struct Alarms {
    /// The longest interrupts-off stretch, the runtime's included, at the background.
    pub stretch: Option<u64>,
    /// The longest handler run: a T3RUPT batch, or T4RUPT's, T5RUPT's or the stub's.
    pub handler: Option<u64>,
    /// Each job's longest run between accesses to `NEWJOB`, with interference, in `Lir::jobs`
    /// order.
    pub watch: Vec<Option<u64>>,
    /// Each interrupt's latency, in [`super::ORDER`]: empty where the response loop didn't settle.
    pub latency: Vec<super::Latency>,
}

/// A time in thirds of an MCT as milliseconds to one place, rounded up.
pub(super) fn ms(thirds: u64) -> String {
    let tenths = (thirds * 10).div_ceil(MS);
    format!("{}.{} ms", tenths / 10, tenths % 10)
}

/// `thirds` of work stretched by the cycles a `background` load takes from it.
pub(super) fn at_background(thirds: u64, background: u64) -> u64 {
    (thirds * 100).div_ceil(100 - background)
}

impl Check<'_> {
    /// The alarm checks, from the response loop's last `state` (`None` if it didn't settle), with
    /// the roots and background of each program set.
    pub(super) fn alarms(
        &mut self,
        interface: &Interface,
        state: Option<&State>,
        sets: &[(Vec<usize>, u16)],
        busy: &[Option<u64>],
    ) -> Alarms {
        let background = sets.iter().map(|&(_, b)| u64::from(b)).max().unwrap_or(0);
        let stretch = self.stretches(interface, background);
        let handler = state.and_then(|state| self.handler_runs(interface, state, sets, busy, background));
        let watch = (0..self.lir.jobs.len())
            .map(|j| state.and_then(|state| self.watch_run(interface, state, sets, j)))
            .collect();
        let latency = state.map_or_else(Vec::new, |state| {
            self.latencies(interface, state, sets, stretch, busy, background)
        });
        Alarms {
            stretch,
            handler,
            watch,
            latency,
        }
    }

    /// Check 1 and 4: every stretch the job code has, and the runtime's.
    fn stretches(&mut self, interface: &Interface, background: u64) -> Option<u64> {
        let rows = self.lir.jobs.len() + self.lir.tasks.len();
        let step = (self.timing.walk.get() - self.timing.t5_step.get()).div_ceil(u64::try_from(rows).expect("rows fit"));
        let runtime = [
            ("the dispatch into a job", self.timing.dispatch.1.get()),
            (
                "the scheduler's way into its idle loop",
                self.timing.at(interface.idle()).get(),
            ),
            ("a step of a select's walk", step),
        ];
        let mut longest = Some(0);
        let timing = self.timing;
        for s in &timing.stretches {
            let Some(wcet) = s.wcet else {
                longest = None;
                let what = self.stretch_name(s);
                let d = Diagnostic::error(
                    Code::RuptLock,
                    format!("interrupts are off in {what} with no bound: a loop goes round with them off"),
                    self.stretch_span(s),
                    "inhibited from here",
                )
                .with_note("yaAGC restarts the computer when 140 ms pass with no interrupt")
                .with_help("release interrupts in the loop, or bound it with them on");
                self.findings.push(d);
                continue;
            };
            let time = at_background(3 * wcet.get(), background);
            longest = longest.map(|l: u64| l.max(time));
            if time > STRETCH {
                let what = format!("in {}", self.stretch_name(s));
                let span = self.stretch_span(s);
                self.over_stretch(&what, wcet.get(), time, background, span);
            }
        }
        for (what, mct) in runtime {
            let time = at_background(3 * mct, background);
            longest = longest.map(|l| l.max(time));
            if time > STRETCH {
                let span = self.program_span();
                self.over_stretch(what, mct, time, background, span);
            }
        }
        longest
    }

    fn over_stretch(&mut self, what: &str, mct: u64, time: u64, background: u64, span: Span) {
        let at = if background > 0 {
            format!(" at a background of {background}%")
        } else {
            String::new()
        };
        let d = Diagnostic::error(
            Code::RuptLock,
            format!(
                "interrupts are off for up to {mct} mct ({}){at} {what}, over the Rupt Lock's bound of {} mct by {}",
                ms(time),
                (STRETCH + 1) / 3,
                ms(time - STRETCH)
            ),
            span,
            "inhibited from here",
        )
        .with_note("yaAGC restarts the computer when 140 ms pass with no interrupt: a stretch that starts as T5RUPT comes due, up to 100 ms after the last interrupt, must end inside it, and so must the restart a GOJAM in it makes, which takes interrupts 1 cs after its start")
        .with_help("release interrupts sooner: do less between a state's save and its end, or split the work across states");
        self.findings.push(d);
    }

    /// Check 3: each handler run, a T3RUPT batch the longest, under the Rupt Lock.
    fn handler_runs(
        &mut self,
        interface: &Interface,
        state: &State,
        sets: &[(Vec<usize>, u16)],
        busy: &[Option<u64>],
        background: u64,
    ) -> Option<u64> {
        let mut longest = [Rupt::T4, Rupt::T5, Rupt::Down, Rupt::Stub]
            .into_iter()
            .map(|r| 3 * self.timing.at(&interface.handler(r).cost).get())
            .max()
            .unwrap_or(0);
        // The T5 task runs in T5RUPT, on its own: no other interrupt comes in it, but the counters
        // do.
        let t5 = (0..self.lir.tasks.len()).find(|&t| self.lir.tasks[t].timer == Timer::T5);
        if let Some(t) = t5 {
            let own = self.task_run(t, state.steps[t]) + self.t5_run(interface);
            match solve(own, HANDLER, |b| {
                Some(at_background(own + counters_in(interface, b), background))
            }) {
                Bound::Met(b) => longest = longest.max(b),
                Bound::Unbounded => return None,
                Bound::Over(b) => {
                    let d = Diagnostic::error(
                        Code::RuptLock,
                        format!(
                            "a T5RUPT run of its task can take at least {}, over the Rupt Lock's {} by {}",
                            ms(b),
                            ms(HANDLER + 1),
                            ms(b - HANDLER)
                        ),
                        self.hir.tasks[self.roots.tasks[t]].span,
                        "the T5 task",
                    )
                    .with_note("yaAGC restarts the computer when one interrupt runs 140 ms without reaching its RESUME")
                    .with_help("make the task shorter, or move work from it to a job");
                    self.findings.push(d);
                    return None;
                }
            }
        }
        for ((roots, _), busy) in sets.iter().zip(busy) {
            // At interrupt-level load of 100% or more it's E1006, not this (load.md 9.1).
            if busy.is_none() {
                return None;
            }
            match self.t3_batch(interface, state, roots, background) {
                Bound::Met(b) => longest = longest.max(b),
                // At interrupt-level load of 100% or more it's E1006, not this (load.md 9.1).
                Bound::Unbounded => return None,
                Bound::Over(b) => {
                    let span = self.longest_task_span().unwrap_or_else(|| self.program_span());
                    let d = Diagnostic::error(
                        Code::RuptLock,
                        format!(
                            "a T3RUPT run, with every task and wake that can come due while it runs, can take at least {}, over the Rupt Lock's {} by {}",
                            ms(b),
                            ms(HANDLER + 1),
                            ms(b - HANDLER)
                        ),
                        span,
                        "the longest task",
                    )
                    .with_note("yaAGC restarts the computer when one interrupt runs 140 ms without reaching its RESUME")
                    .with_help("make the tasks shorter, or spread their due times apart");
                    self.findings.push(d);
                    return None;
                }
            }
        }
        Some(longest)
    }

    /// A T3RUPT batch's longest run with the roots `roots` of a program set: it runs every task due
    /// while it runs, and wakes each job at most once: a job has one sleep at a time, and none
    /// again until it runs. No other interrupt comes in it, but the counters do. The T5 task runs
    /// in T5RUPT, not in it.
    pub(super) fn t3_batch(&self, interface: &Interface, state: &State, roots: &[usize], background: u64) -> Bound {
        let t3 = 3 * self.timing.at(&interface.handler(Rupt::T3).cost).get();
        solve(t3, HANDLER, |b| {
            Some(at_background(
                self.t3_work(interface, state, roots, b)? + counters_in(interface, b),
                background,
            ))
        })
    }

    /// The T3RUPT work of a window of `b` with no job running in it, as in a batch, or while a
    /// request waits behind interrupts (latency.rs): T3RUPT's run, each job's wake at most once,
    /// and each T3 task's runs (`batch_runs`), each with T3RUPT's cost.
    pub(super) fn t3_work(&self, interface: &Interface, state: &State, roots: &[usize], b: u64) -> Option<u64> {
        let t3 = 3 * self.timing.at(&interface.handler(Rupt::T3).cost).get();
        let wake = 3 * self.timing.at(&interface.per_due().wake).get();
        let nj = self.lir.jobs.len();
        let woken = roots
            .iter()
            .filter(|&&j| j < nj && (self.sites[j] > 0 || self.gaps[j].is_some() || self.untimed[j]))
            .count();
        let mut work = t3 + u64::try_from(woken).expect("rows fit") * (t3 + wake);
        let tasks: Vec<usize> = roots
            .iter()
            .filter(|&&r| r >= nj)
            .map(|&r| r - nj)
            .filter(|&t| self.lir.tasks[t].timer == Timer::T3)
            .collect();
        for &t in &tasks {
            let runs = self.batch_runs(t, &tasks, b, &mut Vec::new())?;
            work += runs * (self.task_run(t, state.steps[t]) + 3 * self.task_entry(interface, t));
        }
        Some(work)
    }

    /// Task `t`'s runs in a T3RUPT batch of `b`, with the tasks `tasks` of its program set: one,
    /// and one every `every` after it (a task has one timer entry, so an arm made before the batch
    /// only moves the first), and one for each run in the batch of a task that arms it. `None`
    /// where tasks arm each other round.
    fn batch_runs(&self, t: usize, tasks: &[usize], b: u64, path: &mut Vec<usize>) -> Option<u64> {
        if path.contains(&t) {
            return None;
        }
        path.push(t);
        let id = self.roots.tasks[t];
        let makes = |m: &super::Makes| m.arms.contains(&id) || m.any_arm;
        let every = self.lir.tasks[t].every;
        let mut runs = every.map_or(0, |e| b / (u64::from(e) * CS)) + 1;
        for &u in tasks {
            // A task arming itself in its run's save moves nothing while it's armed.
            if u == t && every.is_some() {
                continue;
            }
            if self.burst(&self.roots.task_reached(u).bodies, makes) > 0 {
                runs += self.batch_runs(u, tasks, b, path)?;
            }
        }
        path.pop();
        Some(runs)
    }

    /// E1010: job `j`'s longest run between switch points, with the interrupt-level work and the
    /// background of the sets it's in, under the Night Watchman.
    fn watch_run(&mut self, interface: &Interface, state: &State, sets: &[(Vec<usize>, u16)], j: usize) -> Option<u64> {
        let run = 3 * self.timing.runs[j]?.get();
        let n = self.lir.jobs.len() + self.lir.tasks.len();
        let all = (0..n).collect::<Vec<_>>();
        let mut of: Vec<(&[usize], u64)> = sets
            .iter()
            .filter(|(s, _)| s.contains(&j))
            .map(|(s, b)| (s.as_slice(), u64::from(*b)))
            .collect();
        if of.is_empty() {
            of.push((&all, 0));
        }
        let mut longest = 0;
        for (roots, background) in of {
            let bound = solve(run, WATCH, |w| {
                Some(run + self.interrupt_work(interface, state, roots, None, w)? + (background * w).div_ceil(100))
            });
            match bound {
                Bound::Met(w) => longest = longest.max(w),
                Bound::Unbounded => return None,
                Bound::Over(w) => {
                    let name = self.job_name(j).to_string();
                    let d = Diagnostic::error(
                        Code::NightWatchman,
                        format!(
                            "job {name} can run for at least {} without a switch point, over the Night Watchman's {} by {}",
                            ms(w),
                            ms(WATCH + 1),
                            ms(w - WATCH)
                        ),
                        self.hir.jobs[self.roots.jobs[j]].span,
                        format!("its longest run is {} mct, with the interrupts that come in it", run / 3),
                    )
                    .with_note("yaAGC restarts the computer when 640 ms pass with no access to NEWJOB, which a job makes where it yields, sleeps or ends")
                    .with_help("split the work across states, or wait in it: a restartable job's loops after an action have no yield (W0008)");
                    self.findings.push(d);
                    return None;
                }
            }
        }
        Some(longest)
    }

    fn stretch_name(&self, s: &Stretch) -> String {
        self.interner.get(self.lir.instances[s.start.instance].name).to_string()
    }

    fn stretch_span(&self, s: &Stretch) -> Span {
        let instance = &self.lir.instances[s.start.instance];
        match instance.items.get(s.start.item) {
            Some(Item::Insn { span, .. }) => *span,
            _ => instance.span,
        }
    }

    /// Where a finding about the whole program goes: MAIN's `main`.
    pub(super) fn program_span(&self) -> Span {
        self.hir.jobs[self.hir.main].span
    }

    pub(super) fn longest_task_span(&self) -> Option<Span> {
        let t = (0..self.lir.tasks.len()).max_by_key(|&t| self.task_run(t, 1))?;
        Some(self.hir.tasks[self.roots.tasks[t]].span)
    }
}
