//! The build report (architecture 5.9): what the analyses found, as data first. `text` and
//! `json` are two renderings of the same `Report`, and tests read the struct.
//!
//! Today it has the checks: each one range analysis couldn't remove, where it is, and why it
//! stays (semantics 3.2). Memory, timing, capacity and what the build trusts are later phases'.

use std::{collections::HashMap, fmt::Write};

use syntax::{SourceMap, Span};

use crate::{
    alarm::Check,
    analysis::ranges::{CheckRecord, Doubt, Facts, Outcome, Values},
    hir::Guard,
    mir::{BodyId, Mir},
    symbol::Interner,
    types::Num,
};

/// What one build of a program found.
#[derive(Debug, Clone, PartialEq, Eq)]
pub struct Report {
    /// The checks that are still in the code, in source order.
    pub checks: Vec<CheckLine>,
    /// How many checks range analysis proved can't fail, and compiled without them.
    pub removed: usize,
}

/// A check in the code, and why it couldn't be removed.
#[derive(Debug, Clone, PartialEq, Eq)]
pub struct CheckLine {
    pub at: Location,
    /// The operation or statement, as written: its first line, if it has several.
    pub source: String,
    /// The state or sub it's in: `name` or `$module::name`.
    pub body: String,
    pub check: Check,
    /// What a failure does: raise the check's alarm, or saturate and go on.
    pub guard: Guard,
    pub fails: Fails,
    pub why: Doubt,
}

/// Where in the source a check is: the start of the operation or statement that makes it.
#[derive(Debug, Clone, PartialEq, Eq, PartialOrd, Ord)]
pub struct Location {
    pub file: String,
    /// 1-based.
    pub line: usize,
    /// 1-based, in characters.
    pub column: usize,
}

/// Whether a check may fail, or fails every time it runs (a warning, W0002).
#[derive(Debug, Clone, Copy, PartialEq, Eq)]
pub enum Fails {
    Maybe,
    Always,
}

impl Report {
    /// The report for a program whose MIR is `mir` and whose range analysis found `facts`.
    ///
    /// A check whose test is made of several (both ends of a range) is one line: it's removed
    /// when every part is, and always fails when some part does.
    #[must_use]
    pub fn new(facts: &Facts, mir: &Mir, interner: &Interner, sources: &SourceMap) -> Report {
        let mut sites: Vec<Site> = Vec::new();
        let mut index: HashMap<(BodyId, Span, Check), usize> = HashMap::new();
        for record in facts.checks() {
            let key = (record.body, record.span, record.check);
            match index.get(&key) {
                Some(&i) => sites[i].add(record.outcome),
                None => {
                    index.insert(key, sites.len());
                    sites.push(Site::new(record));
                }
            }
        }
        let removed = sites.iter().filter(|s| s.kept.is_none()).count();
        let mut checks: Vec<(Span, CheckLine)> = sites
            .into_iter()
            .filter_map(|site| {
                let (fails, why) = site.kept?;
                let (line, column) = sources.file(site.span.file).line_col(site.span.lo);
                let line = CheckLine {
                    at: Location {
                        file: sources.file(site.span.file).name.clone(),
                        line,
                        column,
                    },
                    body: interner.get(mir.bodies[site.body].name).to_string(),
                    source: sources
                        .text(site.span)
                        .lines()
                        .next()
                        .unwrap_or_default()
                        .trim_end()
                        .to_string(),
                    check: site.check,
                    guard: site.guard,
                    fails,
                    why,
                };
                Some((site.span, line))
            })
            .collect();
        checks.sort_by_key(|(span, line)| (span.file, span.lo, span.hi, line.check.code()));
        Report {
            checks: checks.into_iter().map(|(_, line)| line).collect(),
            removed,
        }
    }

    /// The summary `moonshot build` prints: how many checks remain and how many were removed,
    /// the remaining ones by kind, and each one that fails every time.
    #[must_use]
    pub fn summary(&self) -> String {
        let mut out = format!(
            "Checks: {} remain, {} removed by range analysis\n",
            self.checks.len(),
            self.removed
        );
        // By kind, in the order of `Check::BUILTIN`, then the program's own checks.
        let kinds: Vec<String> = Check::BUILTIN
            .iter()
            .map(|&kind| (kind.name(), self.checks.iter().filter(|c| c.check == kind).count()))
            .chain([(
                "check",
                self.checks.iter().filter(|c| matches!(c.check, Check::User(_))).count(),
            )])
            .filter(|&(_, n)| n > 0)
            .map(|(name, n)| format!("{n} {name}"))
            .collect();
        if !kinds.is_empty() {
            let _ = writeln!(out, "  {}", kinds.join(", "));
        }
        for c in self.checks.iter().filter(|c| c.fails == Fails::Always) {
            let _ = writeln!(
                out,
                "  fails every time: {}:{}:{} {} in `{}`",
                c.at.file,
                c.at.line,
                c.at.column,
                c.check.name(),
                c.source
            );
        }
        out
    }

    /// The report as `moonshot report` prints it.
    #[must_use]
    pub fn text(&self) -> String {
        let mut out = format!("Checks remaining: {} ({} removed)\n", self.checks.len(), self.removed);
        for c in &self.checks {
            let always = match c.fails {
                Fails::Maybe => "",
                Fails::Always => ", fails every time",
            };
            let _ = writeln!(
                out,
                "  {}:{}:{} in {}: {} in `{}` ({}){always}",
                c.at.file,
                c.at.line,
                c.at.column,
                c.body,
                c.check.name(),
                c.source,
                on_failure(c.check, c.guard),
            );
            let _ = writeln!(out, "    {}", why(c.check, c.fails, c.why));
        }
        out
    }

    /// The report as `moonshot report --json` prints it: one object, keys in a fixed order.
    #[must_use]
    pub fn json(&self) -> String {
        let mut out = String::from("{\n  \"checks\": [");
        for (i, c) in self.checks.iter().enumerate() {
            let alarm = match c.guard {
                Guard::Checked => format!("\"{:05o}\"", c.check.code()),
                Guard::Saturate => "null".to_string(),
            };
            let fails = match c.fails {
                Fails::Maybe => "maybe",
                Fails::Always => "always",
            };
            let _ = write!(
                out,
                "{}\n    {{\"file\": {}, \"line\": {}, \"column\": {}, \"body\": {}, \"source\": {}, \"check\": \"{}\", \
                 \"alarm\": {alarm}, \"fails\": \"{fails}\", \"why\": {}}}",
                if i == 0 { "" } else { "," },
                string(&c.at.file),
                c.at.line,
                c.at.column,
                string(&c.body),
                string(&c.source),
                c.check.name(),
                why_json(c.why),
            );
        }
        if !self.checks.is_empty() {
            out.push_str("\n  ");
        }
        let _ = write!(out, "],\n  \"removed\": {}\n}}\n", self.removed);
        out
    }
}

/// The records of one check, as they're merged.
struct Site {
    body: BodyId,
    span: Span,
    check: Check,
    guard: Guard,
    /// How it may fail, if any part of it may.
    kept: Option<(Fails, Doubt)>,
}

impl Site {
    fn new(record: &CheckRecord) -> Site {
        let mut site = Site {
            body: record.body,
            span: record.span,
            check: record.check,
            guard: record.guard,
            kept: None,
        };
        site.add(record.outcome);
        site
    }

    fn add(&mut self, outcome: Outcome) {
        let part = match outcome {
            Outcome::Removed(_) => return,
            Outcome::Kept(doubt) => (Fails::Maybe, doubt),
            Outcome::AlwaysFails(doubt) => (Fails::Always, doubt),
        };
        if self
            .kept
            .is_none_or(|(fails, _)| fails == Fails::Maybe && part.0 == Fails::Always)
        {
            self.kept = Some(part);
        }
    }
}

fn on_failure(check: Check, guard: Guard) -> String {
    match guard {
        Guard::Checked => format!("alarm {:05o}", check.code()),
        Guard::Saturate => "saturates".to_string(),
    }
}

/// Why `check` stays, in a line.
fn why(check: Check, fails: Fails, doubt: Doubt) -> String {
    match doubt {
        Doubt::OutOfRange { values, holds } => {
            format!(
                "it can be {}, and `{}` holds {}",
                values.text(),
                type_name(values),
                holds.text()
            )
        }
        Doubt::ZeroDivisor(values) => format!("the divisor can be {}, which includes 0", values.text()),
        Doubt::Reached if fails == Fails::Always => "every path to it fails it".to_string(),
        Doubt::Reached => match check {
            Check::LoopBound => "the loop's condition may still hold at its bound: range analysis doesn't count iterations",
            Check::User(_) => "range analysis can't prove the condition holds",
            Check::Narrowing => "range analysis can't prove the value is in the range",
            Check::Overflow | Check::Quotient | Check::DivideByZero => "a path range analysis can't rule out reaches it",
        }
        .to_string(),
    }
}

fn why_json(doubt: Doubt) -> String {
    match doubt {
        Doubt::OutOfRange { values, holds } => format!(
            "{{\"kind\": \"out-of-range\", \"type\": {}, \"values\": {}, \"holds\": {}}}",
            string(&type_name(values)),
            values_json(values),
            values_json(holds),
        ),
        Doubt::ZeroDivisor(values) => format!(
            "{{\"kind\": \"zero-divisor\", \"type\": {}, \"values\": {}}}",
            string(&type_name(values)),
            values_json(values),
        ),
        Doubt::Reached => "{\"kind\": \"reached\"}".to_string(),
    }
}

/// `{"lo": …, "hi": …}`, as exact decimals: JSON numbers are decimals, so no digit is lost.
fn values_json(values: Values) -> String {
    let (lo, hi) = values.ends();
    format!("{{\"lo\": {lo}, \"hi\": {hi}}}")
}

fn type_name(values: Values) -> String {
    Num::plain(values.ty).to_string()
}

/// `text` as a JSON string.
fn string(text: &str) -> String {
    let mut out = String::from("\"");
    for c in text.chars() {
        match c {
            '"' => out.push_str("\\\""),
            '\\' => out.push_str("\\\\"),
            c if u32::from(c) < 0x20 => {
                let _ = write!(out, "\\u{:04x}", u32::from(c));
            }
            c => out.push(c),
        }
    }
    out.push('"');
    out
}
