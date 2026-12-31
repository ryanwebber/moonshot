//! The report's load section (load.md 10): each program's load, root by root, and what the load
//! check would report. Shares are in tenths of a percent, rounded up.

use std::fmt::Write;

use super::string;
use crate::{
    analysis::load::{Load, RootKind},
    symbol::Interner,
};

#[derive(Debug, Clone, PartialEq, Eq)]
pub struct LoadSection {
    pub programs: Vec<ProgramLine>,
    /// What the check would report, as `E1006: …`.
    pub findings: Vec<String>,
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
            .map(|p| ProgramLine {
                name: interner.get(p.name).to_string(),
                limit: p.limit,
                background: p.background,
                total: p.total.map(tenths),
                interrupt: tenths(p.interrupt),
                interrupts: tenths(load.interrupts),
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
                                RootKind::Trusted => "job",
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
        LoadSection { programs, findings }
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
            .chain(["T4RUPT, T5RUPT, counters".len()])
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
                "T4RUPT, T5RUPT, counters",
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
            let _ = writeln!(out, "    at interrupt level: {}", percent(p.interrupt));
        }
        for f in &self.findings {
            let _ = writeln!(out, "  would fail: {f}");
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
                     \"interrupts\": {}, \"roots\": [{}]}}",
                    string(&p.name),
                    p.limit,
                    p.background,
                    null(p.total),
                    pct(p.interrupt),
                    pct(p.interrupts),
                    roots.join(", ")
                )
            })
            .collect();
        let findings: Vec<String> = self.findings.iter().map(|f| string(f)).collect();
        let _ = write!(
            out,
            "\"load\": {{\"programs\": [{}], \"findings\": [{}]}}",
            programs.join(", "),
            findings.join(", ")
        );
    }
}
