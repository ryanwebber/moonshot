//! Interrupt latency: how late each handler can be taken, from its request to its way in.
//!
//! Handlers don't nest, and a request waits while interrupts are off; when they come on, the
//! pending ones are taken by priority: T6RUPT, T5RUPT, T3RUPT, T4RUPT, the keys, UPRUPT,
//! DOWNRUPT, RADARUPT. So a request waits for one thing running when it comes, an interrupts-off
//! stretch or a lower handler's run, then for each higher handler requested meanwhile: the least
//! `w` with `w = that one + the higher runs requested in [0, w] + the counters`. A higher handler
//! already running when it comes is among those: the worst case is a lower one starting just
//! before every higher one is requested. The stub's run (T6RUPT, the keys, UPRUPT, RADARUPT) can
//! be both, so it's taken both ways. No job runs while the request waits, since it is taken
//! whenever interrupts come on: so each job wakes at most once in it, as in a T3RUPT batch.
//!
//! A T5 task runs in T5RUPT, so its whole run holds every other interrupt off: that's why
//! descent's DAP is a round of short T5 tasks, not one (semantics 8.2).
//!
//! A handler's `late:` (runtime/interface.moon) is the most the runtime lets it be late: past it,
//! E1011. DOWNRUPT has none: it comes every 20 ms whatever the program does, and a request still
//! pending when the next comes is lost with its downlist word pair, which costs telemetry, not
//! the flight. The report says when that can happen. The bound is pessimistic; what a flight
//! actually loses is measured in yaAGC (programs.rs's p66_downlist_loses_at_most_one_pair_in_five).

use super::alarms::{at_background, ms};
use super::rta::{State, counters_in, solve};
use super::{Bound, Check, Interface, Rupt};
use syntax::{Code, Diagnostic};

/// Thirds of an MCT in a centisecond.
const CS: u64 = 2560;

/// No latency is worth following past 1 s.
const LIMIT: u64 = 100 * CS;

/// The handlers whose latency the check bounds, highest priority first.
pub const ORDER: [Rupt; 4] = [Rupt::T5, Rupt::T3, Rupt::T4, Rupt::Down];

/// One handler's latency bound, in thirds of an MCT, and what it's checked against.
#[derive(Debug, Clone, Copy, PartialEq, Eq)]
pub struct Latency {
    pub rupt: Rupt,
    pub bound: Bound,
    /// Its `late:`, in centiseconds: past it, E1011.
    pub late: Option<u64>,
    /// DOWNRUPT's `every`, in centiseconds: a request pending this long loses a word pair.
    pub drops: Option<u64>,
}

impl Check<'_> {
    /// Each handler in [`ORDER`]'s latency, the longest of the program sets', with `stretch` the
    /// longest interrupts-off stretch at the background; E1011 where one is over its `late:`.
    pub(super) fn latencies(
        &mut self,
        interface: &Interface,
        state: &State,
        sets: &[(Vec<usize>, u16)],
        stretch: Option<u64>,
        busy: &[Option<u64>],
        background: u64,
    ) -> Vec<Latency> {
        let run = |r: Rupt| at_background(3 * self.timing.at(&interface.handler(r).cost).get(), background);
        let (t4, down, stub) = (run(Rupt::T4), run(Rupt::Down), run(Rupt::Stub));
        // T5RUPT's runs: each T5 task's, or with none its own, each `every`.
        let runs5 = self.t5_bodies(interface, state, background);
        let round5 = self.t5rupt(interface);
        // The T5 runs in a window: `passes` of them, the dearest first, the whole round as many
        // times as it fits.
        let mut dearest: Vec<u64> = runs5.iter().map(|&(_, b)| b.unwrap_or(0)).collect();
        dearest.sort_unstable_by(|a, b| b.cmp(a));
        let round_sum: u64 = dearest.iter().sum();
        let t5_in = |n: u64| {
            let k = round5.passes(n);
            let len = dearest.len() as u64;
            k / len * round_sum + dearest.iter().take(usize::try_from(k % len).expect("fits")).sum::<u64>()
        };
        let longest5 = runs5.iter().copied().max_by_key(|&(t, b)| (b, t.map(std::cmp::Reverse)));
        let (t5_task, t5) = longest5.map_or((None, None), |(t, b)| (t, b));
        let t5 = if runs5.iter().any(|(_, b)| b.is_none()) { None } else { t5 };
        let rank = |r: Rupt| ORDER.iter().position(|&x| x == r).expect("in ORDER");
        let mut out = Vec::new();
        for rupt in ORDER {
            let above = |r: Rupt| rank(r) < rank(rupt);
            let mut worst = Bound::Met(0);
            for (i, ((roots, _), busy)) in sets.iter().zip(busy).enumerate() {
                let batch = self.t3_batch(interface, state, roots, background);
                // A set whose interrupts fill the CPU (E1006), or whose T3RUPT run is past the
                // Rupt Lock (E1009), has no latency to bound: those findings say why.
                let filled = self.filled.get(i).copied().unwrap_or(false);
                if filled || (!matches!(batch, Bound::Met(_)) && rank(rupt) > rank(Rupt::T3)) {
                    worst = Bound::Unbounded;
                    continue;
                }
                let t3 = batch.value();
                // What may be running when the request comes.
                let mut blocker = stretch.map(|s| s.max(stub));
                for (r, body) in [(Rupt::T5, t5), (Rupt::T3, t3), (Rupt::T4, Some(t4)), (Rupt::Down, Some(down))] {
                    if rank(r) > rank(rupt) {
                        blocker = blocker.zip(body).map(|(b, c)| b.max(c));
                    }
                }
                let bound = match (blocker, t5) {
                    (Some(b), Some(_)) => solve(b, LIMIT, |w| {
                        // Requests in [0, w]: one at 0 too.
                        let n = w + 1;
                        let mut sum = b + stub + counters_in(interface, n);
                        if above(Rupt::T5) {
                            sum += t5_in(n);
                        }
                        if above(Rupt::T3) {
                            sum += self.t3_work(interface, state, roots, w)?;
                        }
                        if above(Rupt::T4) {
                            sum += self.t4rupt_in(interface, n);
                        }
                        Some(at_background(sum, background))
                    }),
                    _ => Bound::Unbounded,
                };
                // Past its limit with no busy period, the set's interrupts may fill the CPU: that's
                // E1006's to say, not this.
                let bound = match bound {
                    Bound::Over(_) if busy.is_none() => Bound::Unbounded,
                    b => b,
                };
                worst = match (worst, bound) {
                    (Bound::Unbounded, _) | (_, Bound::Unbounded) => Bound::Unbounded,
                    (Bound::Met(a), Bound::Met(b)) => Bound::Met(a.max(b)),
                    (Bound::Met(a) | Bound::Over(a), Bound::Met(b) | Bound::Over(b)) => Bound::Over(a.max(b)),
                };
            }
            let handler = interface.handler(rupt);
            let latency = Latency {
                rupt,
                bound: worst,
                late: handler.late,
                drops: if rupt == Rupt::Down { handler.every } else { None },
            };
            self.late(&latency, t5_task.zip(t5));
            out.push(latency);
        }
        out
    }

    /// T5RUPT's runs, in thirds, each with the counters that come in it: with T5 tasks, each
    /// one's, with the task; with none, its own. `None` where one is past the Rupt Lock (E1009).
    fn t5_bodies(&self, interface: &Interface, state: &State, background: u64) -> Vec<(Option<usize>, Option<u64>)> {
        let body = |own: u64| {
            solve(own, super::HANDLER, |b| {
                Some(at_background(own + counters_in(interface, b), background))
            })
            .value()
        };
        let t5 = self.lir.t5_tasks();
        if t5.is_empty() {
            return vec![(None, body(3 * self.timing.at(&interface.handler(Rupt::T5).cost).get()))];
        }
        t5.into_iter()
            .map(|t| (Some(t), body(self.t5_task_run(interface, state, t))))
            .collect()
    }

    /// E1011 for a handler that can be taken later than its `late:`. One with no bound is
    /// another check's error already.
    fn late(&mut self, latency: &Latency, t5: Option<(usize, u64)>) {
        let Some(late) = latency.late else { return };
        let allowed = late * CS;
        let (Bound::Met(v) | Bound::Over(v)) = latency.bound else {
            return;
        };
        if v <= allowed {
            return;
        }
        let least = if matches!(latency.bound, Bound::Over(_)) {
            "at least"
        } else {
            "up to"
        };
        let (span, label) = match t5 {
            Some((t, run)) => (
                self.hir.tasks[self.roots.tasks[t]].span,
                format!("runs in T5RUPT, with interrupts off, for up to {}", ms(run)),
            ),
            None => (
                self.longest_task_span().unwrap_or_else(|| self.program_span()),
                "the longest task".to_string(),
            ),
        };
        let d = Diagnostic::error(
            Code::InterruptLate,
            format!(
                "{} can be taken {least} {} after its request, over its `late:` of {late} cs by {}",
                latency.rupt.name(),
                ms(v),
                ms(v - allowed)
            ),
            span,
            label,
        )
        .with_note("interrupts don't nest: a request waits for the interrupts-off stretch or lower handler running when it comes, then for every higher handler that comes meanwhile")
        .with_help("make the T5 task and the tasks shorter, or move their work to a job");
        self.findings.push(d);
    }
}
