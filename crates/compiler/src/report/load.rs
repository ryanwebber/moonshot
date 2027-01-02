//! The report's load section (load.md 10): each program's load, root by root, and what the load
//! check would report. Shares are in tenths of a percent, rounded up.

use std::fmt::Write;

use super::string;
use crate::{
    analysis::load::{Bound, HANDLER, Load, Release, RootKind, STRETCH, WATCH},
    symbol::Interner,
};

#[derive(Debug, Clone, PartialEq, Eq)]
pub struct LoadSection {
    pub programs: Vec<ProgramLine>,
    /// The longest interrupts-off stretch, in MCT.
    pub blocking: u64,
    pub responses: Vec<ResponseLine>,
    /// The hardware alarms' margins (load.md 9), in MCT, rounded up: `None` where a value has no
    /// bound. The longest interrupts-off stretch, the longest interrupt handler's run, and the job
    /// with the longest run between switch points, with it.
    pub stretch: Option<u64>,
    pub handler: Option<u64>,
    pub watch: Option<(String, Option<u64>)>,
    /// Each interrupt's latency (`analysis::load::latency`).
    pub latency: Vec<LatencyLine>,
    /// What the check would report, as `E1006: …`.
    pub findings: Vec<String>,
}

/// One interrupt's latency, from its request to its way in.
#[derive(Debug, Clone, PartialEq, Eq)]
pub struct LatencyLine {
    pub name: &'static str,
    /// In MCT, rounded up; `over` when it's only a least value.
    pub mct: Option<u64>,
    pub over: bool,
    /// Its `late:`, in MCT, rounded down.
    pub late: Option<u64>,
    /// DOWNRUPT's `every`, in MCT, rounded down: later than this, a request is lost.
    pub drops: Option<u64>,
}

/// One release's worst response (load.md 8).
#[derive(Debug, Clone, PartialEq, Eq)]
pub struct ResponseLine {
    pub name: String,
    /// `start` or `wake` for a job, `run` for a task.
    pub release: &'static str,
    /// In MCT, rounded up; `over` when it's only a least value, past its limit.
    pub mct: Option<u64>,
    pub over: bool,
    /// What it's checked against, as `deadline 2 cs`.
    pub limit: Option<String>,
    /// A task's steps of `TASKNEXT` (8.4).
    pub steps: Option<u8>,
}

#[derive(Debug, Clone, PartialEq, Eq)]
pub struct ProgramLine {
    pub name: String,
    pub limit: u16,
    pub background: u16,
    /// In tenths of a percent: `None` where a root's share has no bound.
    pub total: Option<u64>,
    pub interrupt: u64,
    pub interrupts: u64,
    /// The interrupt-level busy period, in MCT: `None` where it has no bound.
    pub busy: Option<u64>,
    pub roots: Vec<RootLine>,
}

#[derive(Debug, Clone, PartialEq, Eq)]
pub struct RootLine {
    pub name: String,
    pub kind: &'static str,
    pub how: String,
    pub share: Option<u64>,
}

/// `share` in tenths of a percent, rounded up.
#[expect(
    clippy::cast_possible_truncation,
    clippy::cast_sign_loss,
    reason = "a share is small and positive"
)]
fn tenths(share: f64) -> u64 {
    (share * 1000.0).ceil() as u64
}

fn percent(tenths: u64) -> String {
    format!("{}.{}%", tenths / 10, tenths % 10)
}

impl LoadSection {
    #[must_use]
    pub fn of(load: &Load, interner: &Interner) -> LoadSection {
        let programs = load
            .programs
            .iter()
            .zip(&load.responses.busy)
            .map(|(p, busy)| ProgramLine {
                name: interner.get(p.name).to_string(),
                limit: p.limit,
                background: p.background,
                total: p.total.map(tenths),
                interrupt: tenths(p.interrupt),
                interrupts: tenths(load.interrupts),
                busy: busy.map(|b| b.div_ceil(3)),
                roots: p
                    .roots
                    .iter()
                    .map(|&r| {
                        let root = &load.roots[r];
                        RootLine {
                            name: interner.get(root.name).to_string(),
                            kind: match root.kind {
                                RootKind::Job => "job",
                                RootKind::Slack => "slack",
                                RootKind::Dsky => "job",
                                RootKind::Task => "task",
                            },
                            how: root.how.clone(),
                            share: root.share.map(tenths),
                        }
                    })
                    .collect(),
            })
            .collect();
        let findings = load
            .findings
            .iter()
            .map(|d| format!("{}: {}", d.code.as_str(), d.message))
            .collect();
        let nj = load.roots.len() - load.responses.steps.len();
        let responses = load
            .responses
            .of
            .iter()
            .map(|r| ResponseLine {
                name: interner.get(r.name).to_string(),
                release: match r.release {
                    Release::Start => "start",
                    Release::Wake => "wake",
                    Release::Run => "run",
                },
                mct: match r.bound {
                    Bound::Met(v) | Bound::Over(v) => Some(v.div_ceil(3)),
                    Bound::Unbounded => None,
                },
                over: matches!(r.bound, Bound::Over(_)),
                limit: r.limit.map(|l| format!("{} {} cs", l.name(), l.cs())),
                steps: (r.root >= nj).then(|| load.responses.steps[r.root - nj]).flatten(),
            })
            .collect();
        let alarms = &load.responses.alarms;
        let watch = alarms
            .watch
            .iter()
            .enumerate()
            .max_by_key(|&(_, w)| w.unwrap_or(u64::MAX))
            .map(|(j, w)| (interner.get(load.roots[j].name).to_string(), w.map(|w| w.div_ceil(3))));
        LoadSection {
            programs,
            blocking: load.responses.blocking.div_ceil(3),
            responses,
            stretch: alarms.stretch.map(|s| s.div_ceil(3)),
            handler: alarms.handler.map(|h| h.div_ceil(3)),
            watch,
            latency: alarms
                .latency
                .iter()
                .map(|l| LatencyLine {
                    name: l.rupt.name(),
                    mct: match l.bound {
                        Bound::Met(v) | Bound::Over(v) => Some(v.div_ceil(3)),
                        Bound::Unbounded => None,
                    },
                    over: matches!(l.bound, Bound::Over(_)),
                    late: l.late.map(|cs| cs * 2560 / 3),
                    drops: l.drops.map(|cs| cs * 2560 / 3),
                })
                .collect(),
            findings,
        }
    }

    pub(super) fn text(&self, out: &mut String) {
        let _ = writeln!(out, "Load (worst case, of the CPU):");
        let name = self
            .programs
            .iter()
            .flat_map(|p| &p.roots)
            .map(|r| r.name.chars().count())
            .chain([10])
            .max()
            .unwrap_or(0);
        let how = self
            .programs
            .iter()
            .flat_map(|p| &p.roots)
            .map(|r| r.how.chars().count())
            .chain(["T4RUPT, T5RUPT, DOWNRUPT, counters".len()])
            .max()
            .unwrap_or(0);
        for p in &self.programs {
            let total = p.total.map_or_else(|| "no bound".to_string(), percent);
            let _ = writeln!(out, "  {}: {total} of its load_limit {}%", p.name, p.limit);
            for r in &p.roots {
                let share = r.share.map_or_else(|| "no bound".to_string(), percent);
                let _ = writeln!(out, "    {:name$}  {:5}  {:how$}  {share:>8}", r.name, r.kind, r.how);
            }
            let _ = writeln!(
                out,
                "    {:name$}  {:5}  {:how$}  {:>8}",
                "interrupts",
                "",
                "T4RUPT, T5RUPT, DOWNRUPT, counters",
                percent(p.interrupts)
            );
            if p.background > 0 {
                let declared = percent(u64::from(p.background) * 10);
                let _ = writeln!(
                    out,
                    "    {:name$}  {:5}  {:how$}  {declared:>8}",
                    "background", "", "declared"
                );
            }
            let busy = p.busy.map_or_else(|| "no bound".to_string(), |b| format!("{b} mct"));
            let _ = writeln!(out, "    at interrupt level: {}, busy period {busy}", percent(p.interrupt));
        }
        let _ = writeln!(out, "  responses: blocking {} mct", self.blocking);
        let name = self.responses.iter().map(|r| r.name.chars().count()).max().unwrap_or(0);
        for r in &self.responses {
            let mct = match (r.mct, r.over) {
                (None, _) => "no bound".to_string(),
                (Some(m), false) => format!("{m} mct"),
                (Some(m), true) => format!("over {m} mct"),
            };
            let mut line = format!("    {:name$}  {:5}  {mct:>13}", r.name, r.release);
            if let Some(limit) = &r.limit {
                let _ = write!(line, "  within {limit}");
            }
            if let Some(k) = r.steps {
                let _ = write!(line, "  TASKNEXT k={k}");
            }
            let _ = writeln!(out, "{line}");
        }
        let bound = |v: Option<u64>| v.map_or_else(|| "no bound".to_string(), |v| format!("{v} mct"));
        let _ = writeln!(
            out,
            "  rupt lock: longest stretch {} of {}, longest interrupt {} of {}",
            bound(self.stretch),
            STRETCH / 3,
            bound(self.handler),
            HANDLER / 3
        );
        if let Some((job, run)) = &self.watch {
            let _ = writeln!(out, "  night watchman: longest run {} of {} ({job})", bound(*run), WATCH / 3);
        }
        if !self.latency.is_empty() {
            let lines: Vec<String> = self.latency.iter().map(LatencyLine::text).collect();
            let _ = writeln!(out, "  latency: {}", lines.join(", "));
        }
        for f in &self.findings {
            let _ = writeln!(out, "  finding: {f}");
        }
    }

    pub(super) fn json(&self, out: &mut String) {
        // Shares in percent, to a tenth.
        let pct = |n: u64| format!("{}.{}", n / 10, n % 10);
        let null = |n: Option<u64>| n.map_or_else(|| "null".to_string(), pct);
        let programs: Vec<String> = self
            .programs
            .iter()
            .map(|p| {
                let roots: Vec<String> = p
                    .roots
                    .iter()
                    .map(|r| {
                        format!(
                            "{{\"name\": {}, \"kind\": {}, \"how\": {}, \"share\": {}}}",
                            string(&r.name),
                            string(r.kind),
                            string(&r.how),
                            null(r.share)
                        )
                    })
                    .collect();
                format!(
                    "{{\"name\": {}, \"limit\": {}, \"background\": {}, \"total\": {}, \"interrupt\": {}, \
                     \"interrupts\": {}, \"busy\": {}, \"roots\": [{}]}}",
                    string(&p.name),
                    p.limit,
                    p.background,
                    null(p.total),
                    pct(p.interrupt),
                    pct(p.interrupts),
                    p.busy.map_or_else(|| "null".to_string(), |n| n.to_string()),
                    roots.join(", ")
                )
            })
            .collect();
        let opt = |n: Option<u64>| n.map_or_else(|| "null".to_string(), |n| n.to_string());
        let responses: Vec<String> = self
            .responses
            .iter()
            .map(|r| {
                format!(
                    "{{\"name\": {}, \"release\": {}, \"mct\": {}, \"over\": {}, \"limit\": {}, \"steps\": {}}}",
                    string(&r.name),
                    string(r.release),
                    opt(r.mct),
                    r.over,
                    r.limit.as_deref().map_or_else(|| "null".to_string(), string),
                    opt(r.steps.map(u64::from))
                )
            })
            .collect();
        let findings: Vec<String> = self.findings.iter().map(|f| string(f)).collect();
        let watch = self.watch.as_ref().map_or_else(
            || "null".to_string(),
            |(job, run)| format!("{{\"job\": {}, \"mct\": {}}}", string(job), opt(*run)),
        );
        let latency: Vec<String> = self
            .latency
            .iter()
            .map(|l| {
                format!(
                    "{{\"name\": {}, \"mct\": {}, \"over\": {}, \"late\": {}, \"drops\": {}}}",
                    string(l.name),
                    opt(l.mct),
                    l.over,
                    opt(l.late),
                    opt(l.drops)
                )
            })
            .collect();
        let _ = write!(
            out,
            "\"load\": {{\"programs\": [{}], \"blocking\": {}, \"responses\": [{}], \"stretch\": {}, \"handler\": {}, \"watch\": {}, \
             \"latency\": [{}], \"findings\": [{}]}}",
            programs.join(", "),
            self.blocking,
            responses.join(", "),
            opt(self.stretch),
            opt(self.handler),
            watch,
            latency.join(", "),
            findings.join(", ")
        );
    }
}

impl LatencyLine {
    /// As `T3RUPT 2700 mct of 10240`, or DOWNRUPT's `4100 mct, over its 1706: word pairs lost`.
    fn text(&self) -> String {
        let mct = match (self.mct, self.over) {
            (None, _) => "no bound".to_string(),
            (Some(m), false) => format!("{m} mct"),
            (Some(m), true) => format!("over {m} mct"),
        };
        let mut s = format!("{} {mct}", self.name);
        if let Some(late) = self.late {
            let _ = write!(s, " of {late}");
        }
        if let Some(drops) = self.drops {
            if self.mct.is_none_or(|m| self.over || m > drops) {
                let _ = write!(s, " (over its {drops}: word pairs lost)");
            }
        }
        s
    }
}
