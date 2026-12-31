//! The report's timing section (proposal timing, 7): each job segment's, task run's and sub's
//! WCET with its worst path, the longest inhibited stretch, and what the bounds trust.

use std::fmt::Write;

use agc::runtime::Symbol;

use super::{plural, string};
use crate::{
    analysis::wcet::{self, SegmentKind, Start, WorstStep},
    interface::{Cost, Mct},
    lir::{Item, Lir},
    symbol::Interner,
};

/// The hardware's rupt lock: about 140 ms with interrupts inhibited or in an interrupt, and the
/// computer restarts. 140 ms is 11946.7 MCT.
pub const RUPT_LOCK: Mct = Mct::new(11_946);

/// One MCT, in µs: 12 cycles of the 1.024 MHz clock.
const MCT_US: f64 = 11.718_75;

#[derive(Debug, Clone, PartialEq, Eq)]
pub struct TimingSection {
    /// Each job, in row order, with its segments.
    pub jobs: Vec<JobTiming>,
    /// Each task's run, in row order.
    pub tasks: Vec<SegmentLine>,
    /// Each sub, in instance order.
    pub subs: Vec<SegmentLine>,
    /// The longest stretch with interrupts inhibited that ends: a task's run or a job's stretch.
    pub longest_inhibited: Option<SegmentLine>,
    /// Each state's or sub's longest stretch with interrupts inhibited that ends, in instance
    /// order: with the tasks' runs, each shows its margin to [`RUPT_LOCK`].
    pub inhibited: Vec<SegmentLine>,
    /// Where a job inhibits interrupts and some way on never lets one in, by state or sub.
    pub never_released: Vec<String>,
    /// Task runs and stretches over [`RUPT_LOCK`].
    pub over_rupt_lock: Vec<SegmentLine>,
    /// What the bounds trust: the interface's dispatch, at this program's jobs.
    pub dispatch: (Cost, Mct),
    /// And each runtime call the code makes, in the order of `Symbol::ALL`.
    pub runtime: Vec<wcet::CallCost>,
    /// And range analysis: each `TS` it said can't overflow has no skip.
    pub fits: usize,
}

#[derive(Debug, Clone, PartialEq, Eq)]
pub struct JobTiming {
    pub job: String,
    pub segments: Vec<SegmentLine>,
}

#[derive(Debug, Clone, PartialEq, Eq)]
pub struct SegmentLine {
    /// `state start, dispatched`, `task READ`, `sub f`; for a stretch, `in start`.
    pub what: String,
    pub wcet: Mct,
    pub worst: Vec<WorstStep>,
}

impl TimingSection {
    #[must_use]
    pub fn of(timing: &wcet::Timing, lir: &Lir, interner: &Interner) -> TimingSection {
        let instance = |at: wcet::At| interner.get(lir.instances[at.instance].name).to_string();
        let line = |what: String, s: &wcet::Segment| SegmentLine {
            what,
            wcet: s.wcet,
            worst: s.worst.clone(),
        };
        let jobs = lir
            .jobs
            .iter()
            .map(|job| JobTiming {
                job: interner.get(job.name).to_string(),
                segments: timing
                    .segments
                    .iter()
                    .filter_map(|s| match s.kind {
                        SegmentKind::State { job: row, how } if row == job.row => {
                            Some(line(format!("state {}, {}", instance(s.start), how_text(how)), s))
                        }
                        _ => None,
                    })
                    .collect(),
            })
            .collect();
        let tasks: Vec<SegmentLine> = lir
            .tasks
            .iter()
            .filter_map(|task| {
                let s = timing.segments.iter().find(|s| s.kind == SegmentKind::Task(task.row))?;
                Some(line(format!("task {}", interner.get(task.name)), s))
            })
            .collect();
        let subs = timing
            .segments
            .iter()
            .filter(|s| s.kind == SegmentKind::Sub)
            .map(|s| line(format!("sub {}", instance(s.start)), s))
            .collect();
        let stretches: Vec<SegmentLine> = timing
            .stretches
            .iter()
            .filter_map(|s| {
                Some(SegmentLine {
                    what: format!("in {}", instance(s.start)),
                    wcet: s.wcet?,
                    worst: s.worst.clone(),
                })
            })
            .collect();
        let all_inhibited = || tasks.iter().chain(&stretches);
        let longest_inhibited = all_inhibited().max_by_key(|s| s.wcet).cloned();
        let over_rupt_lock = all_inhibited().filter(|s| s.wcet > RUPT_LOCK).cloned().collect();
        // The stretches come in instance order: keep each instance's longest, where it first comes.
        let mut inhibited: Vec<SegmentLine> = Vec::new();
        for s in stretches {
            match inhibited.iter_mut().find(|i| i.what == s.what) {
                Some(i) if i.wcet < s.wcet => *i = s,
                Some(_) => {}
                None => inhibited.push(s),
            }
        }
        let mut never_released: Vec<String> = timing
            .stretches
            .iter()
            .filter(|s| s.wcet.is_none())
            .map(|s| instance(s.start))
            .collect();
        never_released.dedup();
        let fits = lir
            .instances
            .iter()
            .flat_map(|body| &body.items)
            .filter(|item| matches!(item, Item::Fits))
            .count();
        TimingSection {
            jobs,
            tasks,
            subs,
            longest_inhibited,
            inhibited,
            never_released,
            over_rupt_lock,
            dispatch: timing.dispatch.clone(),
            runtime: timing.calls.clone(),
            fits,
        }
    }

    pub(super) fn text(&self, out: &mut String) {
        let _ = writeln!(out, "Timing (MCT; 1 MCT = 11.72 µs):");
        let width = self
            .jobs
            .iter()
            .flat_map(|j| &j.segments)
            .map(|s| s.what.chars().count() + 2)
            .chain(self.tasks.iter().chain(&self.subs).map(|s| s.what.chars().count()))
            .chain([17])
            .max()
            .unwrap_or(0);
        let row = |out: &mut String, indent: &str, pad: usize, s: &SegmentLine, then: &str| {
            let _ = writeln!(
                out,
                "{indent}{:pad$}  {:>6} mct ({}){then}  {}",
                s.what,
                s.wcet.get(),
                ms(s.wcet),
                worst(&s.worst)
            );
        };
        for j in &self.jobs {
            let _ = writeln!(out, "  job {}", j.job);
            for s in &j.segments {
                row(out, "    ", width - 2, s, "");
            }
        }
        for s in &self.tasks {
            row(out, "  ", width, s, &format!(", {}", margin(s.wcet)));
        }
        for s in &self.subs {
            row(out, "  ", width, s, "");
        }
        if let Some(s) = &self.longest_inhibited {
            let line = SegmentLine {
                what: "longest inhibited".to_string(),
                ..s.clone()
            };
            row(out, "  ", width, &line, &format!(", {}", s.what));
        }
        if !self.inhibited.is_empty() {
            let _ = writeln!(out, "  inhibited, the longest in each:");
            let pad = self.inhibited.iter().map(|s| s.what.chars().count()).max().unwrap_or(0);
            for s in &self.inhibited {
                let (what, wcet) = (&s.what, s.wcet.get());
                let _ = writeln!(out, "    {what:<pad$}  {wcet:>5} mct ({}), {}", ms(s.wcet), margin(s.wcet));
            }
        }
        for s in &self.over_rupt_lock {
            let _ = writeln!(
                out,
                "  warning: the stretch {} is {} mct ({}), over the rupt lock ({} mct, 140 ms): it would restart the computer",
                s.what,
                s.wcet.get(),
                ms(s.wcet),
                RUPT_LOCK.get()
            );
        }
        for name in &self.never_released {
            let _ = writeln!(out, "  inhibited in {name}: no release on some way on");
        }
        let mut runtime = vec![format!("dispatch {} = {}", self.dispatch.0, self.dispatch.1.get())];
        runtime.extend(self.runtime.iter().map(|c| {
            let at = |cost: &Cost, mct: Mct| {
                if cost.terms.is_empty() && cost.square.is_none() {
                    cost.to_string()
                } else {
                    format!("{cost} = {}", mct.get())
                }
            };
            match &c.leave {
                Some((leave, mct)) => format!("{} {}, leaves {}", c.symbol, at(&c.cost, c.at), at(leave, *mct)),
                None => format!("{} {}", c.symbol, at(&c.cost, c.at)),
            }
        }));
        let _ = writeln!(out, "  trusted:");
        let _ = writeln!(out, "    runtime: {}", runtime.join(" · "));
        let _ = writeln!(
            out,
            "    ranges: {} TS {} pruned (Fits)",
            self.fits,
            plural(self.fits, "skip", "skips")
        );
    }

    pub(super) fn json(&self, out: &mut String) {
        let line = |s: &SegmentLine| {
            format!(
                "{{\"what\": {}, \"wcet\": {}, \"worst\": {}}}",
                string(&s.what),
                s.wcet.get(),
                string(&worst(&s.worst))
            )
        };
        let lines = |list: &[SegmentLine]| list.iter().map(line).collect::<Vec<_>>().join(", ");
        // With its margin to the rupt lock, in MCT: negative when it's over.
        let margined = |list: &[SegmentLine]| {
            list.iter()
                .map(|s| {
                    let l = line(s);
                    let margin = i128::from(RUPT_LOCK.get()) - i128::from(s.wcet.get());
                    format!("{}, \"rupt_lock_margin\": {margin}}}", &l[..l.len() - 1])
                })
                .collect::<Vec<_>>()
                .join(", ")
        };
        let jobs: Vec<String> = self
            .jobs
            .iter()
            .map(|j| format!("{{\"job\": {}, \"segments\": [{}]}}", string(&j.job), lines(&j.segments)))
            .collect();
        let never: Vec<String> = self.never_released.iter().map(|n| string(n)).collect();
        let runtime: Vec<String> = self
            .runtime
            .iter()
            .map(|c| {
                let leave = c.leave.as_ref().map_or_else(
                    || "null".to_string(),
                    |(cost, mct)| format!("{{\"cost\": {}, \"mct\": {}}}", string(&cost.to_string()), mct.get()),
                );
                format!(
                    "{{\"call\": \"{}\", \"cost\": {}, \"mct\": {}, \"leave\": {leave}}}",
                    c.symbol,
                    string(&c.cost.to_string()),
                    c.at.get()
                )
            })
            .collect();
        let _ = write!(
            out,
            "\"timing\": {{\"jobs\": [{}], \"tasks\": [{}], \"subs\": [{}], \"longest_inhibited\": {}, \
             \"inhibited\": [{}], \"over_rupt_lock\": [{}], \"never_released\": [{}], \"dispatch\": {{\"cost\": {}, \"mct\": {}}}, \
             \"runtime\": [{}], \"fits\": {}}}",
            jobs.join(", "),
            margined(&self.tasks),
            lines(&self.subs),
            self.longest_inhibited.as_ref().map_or_else(|| "null".to_string(), line),
            margined(&self.inhibited),
            lines(&self.over_rupt_lock),
            never.join(", "),
            string(&self.dispatch.0.to_string()),
            self.dispatch.1.get(),
            runtime.join(", "),
            self.fits
        );
    }
}

/// How far `wcet`, a task's run or an inhibited stretch, is under the rupt lock, or over it.
fn margin(wcet: Mct) -> String {
    match RUPT_LOCK.get().checked_sub(wcet.get()) {
        Some(under) => format!("{} under the rupt lock", ms(Mct::new(under))),
        None => format!("over the rupt lock by {}", ms(Mct::new(wcet.get() - RUPT_LOCK.get()))),
    }
}

/// `mct` in ms, to 3 significant figures.
fn ms(mct: Mct) -> String {
    #[expect(clippy::cast_precision_loss, reason = "a WCET is far below 2^52 MCT")]
    let ms = mct.get() as f64 * MCT_US / 1000.0;
    match ms {
        _ if ms >= 100.0 => format!("{ms:.0} ms"),
        _ if ms >= 10.0 => format!("{ms:.1} ms"),
        _ if ms >= 1.0 => format!("{ms:.2} ms"),
        _ => format!("{ms:.3} ms"),
    }
}

/// A worst path as the report writes it: `dispatch 98 + 12 + 9 × 41 + SAVE 47 + 3`, then how
/// many times each call in a loop runs.
#[must_use]
pub fn worst(steps: &[WorstStep]) -> String {
    let mut counts: Vec<(Symbol, u64)> = Vec::new();
    let mut looped = false;
    count(steps, 1, &mut counts, &mut looped);
    let path = render(steps);
    if !looped || counts.is_empty() {
        return path;
    }
    let counts: Vec<String> = counts.iter().map(|(s, n)| format!("{n} {s}")).collect();
    format!("{path} ({})", counts.join(", "))
}

fn render(steps: &[WorstStep]) -> String {
    let parts: Vec<String> = steps
        .iter()
        .map(|step| match step {
            WorstStep::Code(m) => m.get().to_string(),
            WorstStep::Call(s, m) => format!("{s} {}", m.get()),
            WorstStep::Dispatch(m) => format!("dispatch {}", m.get()),
            WorstStep::Loop { back_edges, each, .. } => format!("{back_edges} × {}", each.get()),
        })
        .collect();
    parts.join(" + ")
}

fn count(steps: &[WorstStep], times: u64, counts: &mut Vec<(Symbol, u64)>, looped: &mut bool) {
    for step in steps {
        match step {
            WorstStep::Call(s, _) => match counts.iter_mut().find(|(c, _)| c == s) {
                Some((_, n)) => *n += times,
                None => counts.push((*s, times)),
            },
            WorstStep::Loop { back_edges, round, .. } => {
                *looped = true;
                count(round, times * u64::from(*back_edges), counts, looped);
            }
            WorstStep::Code(_) | WorstStep::Dispatch(_) => {}
        }
    }
}

/// How a segment starts, as the report says it.
pub(crate) fn how_text(how: Start) -> String {
    match how {
        Start::Arrived => "arrived".to_string(),
        Start::Dispatched => "dispatched".to_string(),
        Start::Woken(sleep) => format!("after {sleep}"),
    }
}
