//! The build report (architecture 5.9): what the analyses found, as data first. `text` and
//! `json` are two renderings of the same `Report`; tests read the struct or, for what a tool
//! would read, the JSON through [`json::parse`].
//!
//! Today it has the checks: each one range analysis couldn't remove, where it is, and why it
//! stays (semantics 3.2), and the returns: what each `goto … then` saves with its target
//! (proposal state-exits, 5), and the program's erasable: its workspaces, the jobs' words and the
//! test words, the program's fixed memory: its code by bank and its tables, and the loops that
//! don't yield (W0008, proposal jobs-and-scheduler 2.4), and each segment's WCET with what it
//! trusts (proposal timing, 7), and the trusted part: what the compiler can't check (semantics
//! 12.5). Response times, capacity and the full timing report are later
//! phases'.

pub mod json;
mod load;
mod pad;
mod timing;
mod trusted;

use std::{
    collections::{HashMap, HashSet},
    fmt::Write,
};

use agc::Op;
use syntax::{SourceMap, Span};

use crate::{
    alarm::Check,
    analysis::{
        pushdown,
        ranges::{CheckRecord, Doubt, Facts, Outcome, Values},
        roots::Roots,
        yields::Yields,
    },
    banks::{BankCode, Placement, Unit},
    exits::Returns,
    hir::{Guard, Hir},
    layout::{Erasable, Frames, ProgramErasable, RootErasable, RootName},
    lir::{Context, Item, Lir, Operand},
    mir::{BodyId, BodyKind, Mir},
    symbol::Interner,
    types::Num,
};

pub use load::{LoadSection, ProgramLine, ResponseLine, RootLine};
pub use pad::PadLine;
pub(crate) use timing::how_text;
pub use timing::{JobTiming, RUN_BOUND, STRETCH_BOUND, SegmentLine, TimingSection, worst};
pub use trusted::{AsmBlock, LuminarySource, RuntimeCall, Trusted};

/// What one build of a program found.
#[derive(Debug, Clone, PartialEq, Eq)]
pub struct Report {
    /// The checks that are still in the code, in source order.
    pub checks: Vec<CheckLine>,
    /// How many checks range analysis proved can't fail, and compiled without them.
    pub removed: usize,
    /// Each state with exits, in the order they're defined.
    pub returns: Vec<ReturnArea>,
    /// The program's unswitched erasable, which the runtime's own words aren't part of.
    pub erasable: Erasable,
    /// Each job's part of it, in job table order, then the tasks'.
    pub by_root: Vec<RootErasableLine>,
    /// Each program that lists a job, in row order: its jobs' workspaces, and what it shares.
    pub by_program: Vec<ProgramErasableLine>,
    /// Each number of each pad var, for the ground's load.
    pub pad: Vec<PadLine>,
    /// The program's fixed memory, the runtime's not part of it.
    pub fixed: Fixed,
    /// The loops that don't yield, by job, in source order in each.
    pub quiet_loops: Vec<QuietLoopLine>,
    /// The interpretive regions, and the deepest push-down among them.
    pub interpreter: Interpreter,
    /// Each segment's WCET.
    pub timing: TimingSection,
    /// Each program's load, in a build that flies (no `--poison`, no `--verify-analyses`).
    pub load: Option<LoadSection>,
    /// What the compiler can't check and takes on trust (semantics 12.5).
    pub trusted: Trusted,
}

/// The program's interpretive regions: how many, and the one that pushes deepest
/// (analysis::pushdown), the first of those in code order.
#[derive(Debug, Clone, PartialEq, Eq)]
pub struct Interpreter {
    pub regions: usize,
    /// The most words any region has on the push-down list at once.
    pub deepest: u32,
    /// Where that region is, and the state or sub it's in; none without regions.
    pub at: Option<(Location, String)>,
}

impl Interpreter {
    fn of(lir: &Lir, interner: &Interner, sources: &SourceMap) -> Self {
        let regions = pushdown::regions(lir);
        let deepest = regions.iter().map(|r| r.deepest).max().unwrap_or(0);
        let at = regions.iter().find(|r| r.deepest == deepest).map(|r| {
            (
                location(sources, r.span),
                interner.get(lir.instances[r.instance].name).to_string(),
            )
        });
        Interpreter {
            regions: regions.len(),
            deepest,
            at,
        }
    }
}

/// The program's fixed memory: its code in the switched banks placement filled (docs/runtime.md
/// section 2), and in fixed-fixed, the template's code in bank 02 and the tables in bank 03.
#[derive(Debug, Clone, PartialEq, Eq)]
pub struct Fixed {
    /// Each switched bank with the program's code, in bank order.
    pub banks: Vec<BankLine>,
    /// The far calls' sites, each a `DCA`/`DXCH FBANK` pair: to a sub in another bank, or from a
    /// far sub.
    pub far_calls: u32,
    /// The far gotos' sites: to a state in another bank.
    pub far_gotos: u32,
    /// The words of bank 02 the template's code takes.
    pub bank02: u32,
    /// The words of bank 03 the job, task and program tables take.
    pub tables: u32,
    /// The words of the switched banks the program has.
    pub available: u32,
}

/// One switched bank: its words, each part's code in it, and its pools.
#[derive(Debug, Clone, PartialEq, Eq)]
pub struct BankLine {
    pub bank: u8,
    /// The words the program has in it, its pools too.
    pub words: u32,
    /// The words the runtime leaves the program in it.
    pub room: u32,
    /// Each job's code in it, the tasks', the fresh start's, in the order placement put them.
    pub parts: Vec<BankPart>,
    /// The constant pool's words (`CONSTSnn`).
    pub constants: u32,
    /// The save routines' CADRs (`CADRSnn`).
    pub cadrs: u32,
    /// The 2-word pairs giving each far target's bank and address (`FARSnn`).
    pub far_pairs: u32,
}

/// What one job (or the tasks, or the fresh start) has of a bank's code.
#[derive(Debug, Clone, PartialEq, Eq)]
pub struct BankPart {
    /// `MAIN`, a job's name, `the tasks` or `the fresh start`.
    pub name: String,
    /// Its words, its resume table's too.
    pub words: u32,
    /// Its states (a task's runs), and its subs, in the bank.
    pub states: u32,
    pub subs: u32,
}

impl Fixed {
    /// From where placement put each unit, and the program's words in bank 02 and 03 as
    /// [`Placement::used`] counts them.
    #[must_use]
    pub fn of(placement: &Placement, lir: &Lir, interner: &Interner) -> Self {
        let used = placement.used(lir);
        let words = |bank: u8| used.iter().find(|&&(b, _)| b == bank).map_or(0, |&(_, w)| w);
        let mut banks: Vec<BankLine> = placement.banks.iter().map(|code| BankLine::of(code, lir, interner)).collect();
        banks.sort_by_key(|line| line.bank);
        let (mut far_calls, mut far_gotos) = (0, 0);
        for item in lir.instances.iter().flat_map(|body| &body.items) {
            if let Item::Insn {
                op: Op::Dca,
                operand: Operand::Far(t),
                ..
            } = item
            {
                match lir.instances[*t].kind {
                    BodyKind::Sub => far_calls += 1,
                    BodyKind::State | BodyKind::Run => far_gotos += 1,
                }
            }
        }
        Fixed {
            banks,
            far_calls,
            far_gotos,
            bank02: words(0o02),
            tables: words(0o03),
            available: crate::banks::available(),
        }
    }

    /// The words of bank 02 left after the runtime's and the program's. yaYUL doesn't stop at a
    /// fixed-fixed bank's end: it writes on over its start (the harness refuses that).
    #[must_use]
    pub fn bank02_left(&self) -> u32 {
        crate::banks::bank02_room().saturating_sub(self.bank02)
    }

    /// The words of bank 03 left after the runtime's and the tables'.
    #[must_use]
    pub fn tables_left(&self) -> u32 {
        crate::banks::table_room().saturating_sub(self.tables)
    }

    /// The words of the switched banks the code takes.
    #[must_use]
    pub fn code(&self) -> u32 {
        self.banks.iter().map(|line| line.words).sum()
    }
}

impl BankLine {
    fn of(code: &BankCode, lir: &Lir, interner: &Interner) -> Self {
        let mut parts: Vec<BankPart> = Vec::new();
        for &unit in &code.units {
            let name = match unit {
                Unit::Init => "the fresh start".to_string(),
                Unit::Resume(job) => interner.get(lir.jobs[job].name).to_string(),
                Unit::Instance(id) => match lir.instances[id].context {
                    Context::Job(row) => interner.get(lir.jobs[usize::from(row.number()) - 1].name).to_string(),
                    Context::Interrupt => "the tasks".to_string(),
                    Context::Shared => "the jobs' shared subs".to_string(),
                },
            };
            let at = parts.iter().position(|p| p.name == name).unwrap_or_else(|| {
                parts.push(BankPart {
                    name,
                    words: 0,
                    states: 0,
                    subs: 0,
                });
                parts.len() - 1
            });
            let part = &mut parts[at];
            part.words += Placement::unit_words(lir, unit);
            if let Unit::Instance(id) = unit {
                match lir.instances[id].kind {
                    BodyKind::Sub => part.subs += 1,
                    BodyKind::State | BodyKind::Run => part.states += 1,
                }
            }
        }
        let cadrs = u32::try_from(code.cadrs.len()).expect("a bank's CADRs fit in it");
        let far_pairs = 2 * u32::try_from(code.fars.len()).expect("a bank's far pairs fit in it");
        BankLine {
            bank: code.bank,
            words: Placement::bank_words(lir, code),
            room: agc::runtime::program_words(code.bank),
            parts,
            constants: Placement::pool_words(lir, code) - cadrs - far_pairs,
            cadrs,
            far_pairs,
        }
    }

    /// `bank 05: 963 of 1022: MAIN 900 (14 states, 2 subs), constants 21, CADRs 14, far pairs 8`,
    /// leaving out an empty pool.
    fn text(&self) -> String {
        let mut parts: Vec<String> = self
            .parts
            .iter()
            .map(|p| {
                let mut what = Vec::new();
                if p.states > 0 {
                    what.push(format!("{} {}", p.states, plural(p.states as usize, "state", "states")));
                }
                if p.subs > 0 {
                    what.push(format!("{} {}", p.subs, plural(p.subs as usize, "sub", "subs")));
                }
                if what.is_empty() {
                    format!("{} {}", p.name, p.words)
                } else {
                    format!("{} {} ({})", p.name, p.words, what.join(", "))
                }
            })
            .collect();
        for (words, what) in [
            (self.constants, "constants"),
            (self.cadrs, "CADRs"),
            (self.far_pairs, "far pairs"),
        ] {
            if words > 0 {
                parts.push(format!("{what} {words}"));
            }
        }
        format!(
            "bank {:02o}: {} of {}: {}",
            self.bank,
            self.words,
            self.room,
            parts.join(", ")
        )
    }

    fn json(&self) -> String {
        let parts: Vec<String> = self
            .parts
            .iter()
            .map(|p| {
                format!(
                    "{{\"part\": {}, \"words\": {}, \"states\": {}, \"subs\": {}}}",
                    string(&p.name),
                    p.words,
                    p.states,
                    p.subs
                )
            })
            .collect();
        format!(
            "{{\"bank\": \"{:02o}\", \"words\": {}, \"room\": {}, \"parts\": [{}], \"constants\": {}, \"cadrs\": {}, \"far_pairs\": {}}}",
            self.bank,
            self.words,
            self.room,
            parts.join(", "),
            self.constants,
            self.cadrs,
            self.far_pairs
        )
    }
}

/// One root's part of the program's erasable (see [`RootErasable`]).
#[derive(Debug, Clone, PartialEq, Eq)]
pub struct RootErasableLine {
    /// The job's name, or `tasks` and theirs.
    pub root: String,
    /// The switched bank its workspaces are in, if they're in one.
    pub ebank: Option<u8>,
    pub workspaces: u32,
    /// Its states' words (the tasks' `run`s'), and before overlay.
    pub states: (u32, u32),
    /// Its subs' words, and before overlay.
    pub subs: (u32, u32),
    pub scheduler: u32,
    pub copies: u32,
}

/// One program's jobs' part of `FRAMES` (see [`ProgramErasable`]).
#[derive(Debug, Clone, PartialEq, Eq)]
pub struct ProgramErasableLine {
    pub program: String,
    pub jobs: Vec<String>,
    pub workspaces: u32,
    /// What those workspaces would take with no overlay.
    pub before_overlay: u32,
    /// The words of those other programs' jobs take too.
    pub shared: u32,
}

impl ProgramErasableLine {
    #[must_use]
    pub fn of(e: &ProgramErasable, interner: &Interner) -> Self {
        ProgramErasableLine {
            program: interner.get(e.program).to_string(),
            jobs: e.jobs.iter().map(|&j| interner.get(j).to_string()).collect(),
            workspaces: e.workspaces,
            before_overlay: e.unshared,
            shared: e.shared,
        }
    }
}

/// A root's name: a job's, or for the tasks, which share the interrupt context, `tasks (A, B)`;
/// each name between `quote`s.
#[must_use]
pub fn root_name(root: &RootName, interner: &Interner, quote: &str) -> String {
    match root {
        RootName::Job(name) => format!("{quote}{}{quote}", interner.get(*name)),
        RootName::Tasks(names) => format!(
            "tasks ({})",
            names
                .iter()
                .map(|&n| format!("{quote}{}{quote}", interner.get(n)))
                .collect::<Vec<_>>()
                .join(", ")
        ),
    }
}

impl RootErasableLine {
    #[must_use]
    pub fn of(e: &RootErasable, interner: &Interner) -> Self {
        RootErasableLine {
            root: root_name(&e.root, interner, ""),
            ebank: e.ebank,
            workspaces: e.workspaces,
            states: e.states,
            subs: e.subs,
            scheduler: e.scheduler,
            copies: e.copies,
        }
    }

    fn total(&self) -> u32 {
        self.workspaces + self.scheduler + self.copies
    }

    /// `(states 10 of 14, subs 4 of 6)`, leaving out what it has none of.
    fn overlay(&self) -> String {
        let states = if self.root.starts_with("tasks") { "runs" } else { "states" };
        let parts: Vec<String> = [(states, self.states), ("subs", self.subs)]
            .iter()
            .filter(|(_, (_, before))| *before > 0)
            .map(|(what, (words, before))| format!("{what} {words} of {before}"))
            .collect();
        if parts.is_empty() {
            String::new()
        } else {
            format!(" ({})", parts.join(", "))
        }
    }
}

/// A loop with no yield (W0008): while it runs, no job of lower priority does.
#[derive(Debug, Clone, PartialEq, Eq)]
pub struct QuietLoopLine {
    pub at: Location,
    /// The job whose copy of the loop it is.
    pub job: String,
    /// The state or sub it's in.
    pub body: String,
}

/// The loops of a program that don't yield, by job.
#[must_use]
pub fn quiet_loops(mir: &Mir, roots: &Roots, yields: &Yields, interner: &Interner, sources: &SourceMap) -> Vec<QuietLoopLine> {
    let mut lines = Vec::new();
    for (root, loops) in yields.quiet_loops.iter().enumerate() {
        let job = interner.get(mir.jobs[roots.jobs[root]].name);
        let mut these: Vec<(Span, QuietLoopLine)> = loops
            .iter()
            .map(|l| {
                let line = QuietLoopLine {
                    at: location(sources, l.span),
                    job: job.to_string(),
                    body: interner.get(mir.bodies[l.body].name).to_string(),
                };
                (l.span, line)
            })
            .collect();
        these.sort_by_key(|(span, _)| (span.file, span.lo));
        lines.extend(these.into_iter().map(|(_, line)| line));
    }
    lines
}

/// A state with exits and its callers. A pending return to it is one word, the site's number,
/// which `exit` dispatches on; the arms read everything else in place.
#[derive(Debug, Clone, PartialEq, Eq)]
pub struct ReturnArea {
    pub state: String,
    pub sites: Vec<ReturnSite>,
}

/// One `goto … then`.
#[derive(Debug, Clone, PartialEq, Eq)]
pub struct ReturnSite {
    pub at: Location,
    /// The state or arm it's in.
    pub body: String,
    /// The caller's values its arms read in place.
    pub reads: Vec<String>,
    /// The state whose pending return an arm hands on, read in place too.
    pub hands_on: Option<String>,
}

/// Where `span` starts.
fn location(sources: &SourceMap, span: Span) -> Location {
    let (line, column) = sources.file(span.file).line_col(span.lo);
    Location {
        file: sources.file(span.file).name.clone(),
        line,
        column,
    }
}

/// The returns of a program: each state with exits that some `goto … then` enters, and its sites.
/// One nothing enters, like a stdlib state the program doesn't use, has no return to report.
#[must_use]
pub fn returns(hir: &Hir, returns: &Returns, interner: &Interner, sources: &SourceMap) -> Vec<ReturnArea> {
    hir.fns
        .iter_enumerated()
        .filter(|&(id, f)| !f.exits.is_empty() && !returns.sites(id).is_empty())
        .map(|(id, _)| {
            let sites = returns
                .sites(id)
                .iter()
                .map(|site| {
                    let caller = &hir.fns[site.caller];
                    ReturnSite {
                        at: location(sources, site.span),
                        body: hir.qualified_name(site.caller, interner),
                        reads: site
                            .reads
                            .iter()
                            .map(|&local| interner.get(caller.locals[local].name).to_string())
                            .collect(),
                        hands_on: site.hands_on.then(|| hir.qualified_name(site.home, interner)),
                    }
                })
                .collect();
            ReturnArea {
                state: hir.qualified_name(id, interner),
                sites,
            }
        })
        .collect()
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
    /// The report for a program whose MIR is `mir`, whose range analysis found `facts`, whose
    /// LIR, `lir`, says what erasable it takes, and whose banks are `fixed`.
    ///
    /// A check whose test is made of several (both ends of a range) is one line: it's removed
    /// when every part is, and always fails when some part does. A stdlib body nothing reaches
    /// isn't counted: it has no code, and its checks aren't the program's.
    #[must_use]
    #[expect(clippy::too_many_arguments, reason = "what each part of the report is made from")]
    pub fn new(
        facts: &Facts,
        mir: &Mir,
        returns: Vec<ReturnArea>,
        lir: &Lir,
        frames: &Frames,
        quiet_loops: Vec<QuietLoopLine>,
        fixed: Fixed,
        timing: TimingSection,
        load: Option<LoadSection>,
        trusted: Trusted,
        interner: &Interner,
        sources: &SourceMap,
    ) -> Report {
        let mut sites: Vec<Site> = Vec::new();
        let mut index: HashMap<(BodyId, Span, Check), usize> = HashMap::new();
        let emitted: HashSet<BodyId> = lir.instances.iter().map(|instance| instance.body).collect();
        let counted = |record: &&CheckRecord| {
            emitted.contains(&record.body) || !sources.file(record.span.file).name.starts_with("<stdlib>/")
        };
        for record in facts.checks().iter().filter(counted) {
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
                let line = CheckLine {
                    at: location(sources, site.span),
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
            returns,
            erasable: Erasable::of(lir, frames),
            by_root: Erasable::by_root(lir, frames)
                .iter()
                .map(|e| RootErasableLine::of(e, interner))
                .collect(),
            by_program: Erasable::by_program(lir, frames)
                .iter()
                .map(|e| ProgramErasableLine::of(e, interner))
                .collect(),
            pad: pad::lines(lir, interner),
            fixed,
            quiet_loops,
            interpreter: Interpreter::of(lir, interner, sources),
            timing,
            load,
            trusted,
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
        if !self.returns.is_empty() {
            let _ = writeln!(
                out,
                "Returns: {} {} with exits; a `goto … then` saves only its site, 1 word",
                self.returns.len(),
                plural(self.returns.len(), "state", "states"),
            );
        }
        for r in &self.returns {
            let _ = writeln!(out, "  {}:", r.state);
            for site in &r.sites {
                let mut read: Vec<String> = site.reads.iter().map(|name| format!("`{name}`")).collect();
                if let Some(state) = &site.hands_on {
                    read.push(format!("the return of `{state}`"));
                }
                let read = if read.is_empty() {
                    String::new()
                } else {
                    format!(", reads {} in place", read.join(", "))
                };
                let _ = writeln!(
                    out,
                    "    {}:{}:{} in {}{read}",
                    site.at.file, site.at.line, site.at.column, site.body,
                );
            }
        }
        if !self.quiet_loops.is_empty() {
            let _ = writeln!(
                out,
                "Loops without a yield: {}; no job of lower priority runs while one does",
                self.quiet_loops.len()
            );
        }
        for l in &self.quiet_loops {
            let _ = writeln!(out, "  {}:{}:{} in {} ({})", l.at.file, l.at.line, l.at.column, l.body, l.job);
        }
        let e = &self.erasable;
        let _ = writeln!(
            out,
            "Erasable: {} of {} words, {} before overlay ({}): {} in workspaces, {} for the scheduler, {} for vars and their working copies, {} for tests{}",
            e.total(),
            Erasable::AVAILABLE,
            e.unshared_total(),
            saving(e.unshared_total(), e.total() + e.switched.values().sum::<u32>()),
            e.workspaces,
            e.scheduler,
            e.vars,
            e.tests,
            if e.spsin > 0 {
                format!(", {} for SPSIN", e.spsin)
            } else {
                String::new()
            }
        );
        if !e.switched.is_empty() {
            let banks: Vec<String> = e
                .switched
                .iter()
                .map(|(&bank, &words)| format!("E{bank} {words} of {}", Frames::switched_capacity(bank)))
                .collect();
            let _ = writeln!(out, "Switched erasable, for jobs' workspaces: {} words", banks.join(", "));
        }
        for j in &self.by_root {
            let _ = writeln!(
                out,
                "  {}: {} words: {} in workspaces{}{}, {} for the scheduler, {} for working copies",
                j.root,
                j.total(),
                j.workspaces,
                j.ebank.map(|bank| format!(" in E{bank}")).unwrap_or_default(),
                j.overlay(),
                j.scheduler,
                j.copies
            );
        }
        for p in &self.by_program {
            let _ = writeln!(
                out,
                "  program {} ({}): {} words in workspaces, {} before overlay ({}), {} of them shared with other programs' jobs",
                p.program,
                p.jobs.join(", "),
                p.workspaces,
                p.before_overlay,
                saving(p.before_overlay, p.workspaces),
                p.shared
            );
        }
        pad::text(&self.pad, &mut out);
        let f = &self.fixed;
        let banks: Vec<String> = f
            .banks
            .iter()
            .map(|line| format!("{:02o} {}", line.bank, line.words))
            .collect();
        let _ = writeln!(
            out,
            "Fixed: {} of {} words of code, in {} {} ({}); {} in bank 03 for the tables ({} left), {} in bank 02 ({} left)",
            f.code(),
            f.available,
            f.banks.len(),
            plural(f.banks.len(), "bank", "banks"),
            banks.join(", "),
            f.tables,
            f.tables_left(),
            f.bank02,
            f.bank02_left()
        );
        for line in &f.banks {
            let _ = writeln!(out, "  {}", line.text());
        }
        if f.far_calls + f.far_gotos > 0 {
            let _ = writeln!(
                out,
                "  far transfers: {} {}, {} {}",
                f.far_calls,
                plural(f.far_calls as usize, "call", "calls"),
                f.far_gotos,
                plural(f.far_gotos as usize, "goto", "gotos")
            );
        }
        let i = &self.interpreter;
        if let Some((at, body)) = &i.at {
            let _ = writeln!(
                out,
                "Interpreter: {} {}, deepest push-down {} of {} words ({}:{}:{} in {body})",
                i.regions,
                plural(i.regions, "region", "regions"),
                i.deepest,
                pushdown::LIMIT,
                at.file,
                at.line,
                at.column
            );
        }
        self.timing.text(&mut out);
        if let Some(load) = &self.load {
            load.text(&mut out);
        }
        self.trusted.text(&mut out);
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
        let _ = write!(out, "],\n  \"removed\": {},\n  \"returns\": [", self.removed);
        for (i, r) in self.returns.iter().enumerate() {
            let sites: Vec<String> = r
                .sites
                .iter()
                .map(|site| {
                    let reads: Vec<String> = site.reads.iter().map(|name| string(name)).collect();
                    format!(
                        "{{\"file\": {}, \"line\": {}, \"column\": {}, \"body\": {}, \"reads\": [{}], \"hands_on\": {}}}",
                        string(&site.at.file),
                        site.at.line,
                        site.at.column,
                        string(&site.body),
                        reads.join(", "),
                        site.hands_on.as_deref().map_or_else(|| "null".to_string(), string),
                    )
                })
                .collect();
            let _ = write!(
                out,
                "{}\n    {{\"state\": {}, \"sites\": [{}]}}",
                if i == 0 { "" } else { "," },
                string(&r.state),
                sites.join(", ")
            );
        }
        if !self.returns.is_empty() {
            out.push_str("\n  ");
        }
        out.push_str("],\n  \"quiet_loops\": [");
        for (i, l) in self.quiet_loops.iter().enumerate() {
            let _ = write!(
                out,
                "{}\n    {{\"file\": {}, \"line\": {}, \"column\": {}, \"body\": {}, \"job\": {}}}",
                if i == 0 { "" } else { "," },
                string(&l.at.file),
                l.at.line,
                l.at.column,
                string(&l.body),
                string(&l.job),
            );
        }
        if !self.quiet_loops.is_empty() {
            out.push_str("\n  ");
        }
        let e = &self.erasable;
        let _ = write!(
            out,
            "],\n  \"erasable\": {{\"workspaces\": {}, \"before_overlay\": {}, \"scheduler\": {}, \"vars\": {}, \"tests\": {}, \"spsin\": {}, \"available\": {}, \"switched\": [{}], \"by_root\": [",
            e.workspaces,
            e.unshared,
            e.scheduler,
            e.vars,
            e.tests,
            e.spsin,
            Erasable::AVAILABLE,
            e.switched
                .iter()
                .map(|(&bank, &words)| format!(
                    "{{\"bank\": {bank}, \"words\": {words}, \"available\": {}}}",
                    Frames::switched_capacity(bank)
                ))
                .collect::<Vec<_>>()
                .join(", ")
        );
        for (i, j) in self.by_root.iter().enumerate() {
            let _ = write!(
                out,
                "{}{{\"root\": {}, \"ebank\": {}, \"workspaces\": {}, \"states\": {{\"words\": {}, \"before_overlay\": {}}}, \"subs\": {{\"words\": {}, \"before_overlay\": {}}}, \"scheduler\": {}, \"copies\": {}}}",
                if i == 0 { "" } else { ", " },
                string(&j.root),
                j.ebank.map_or("null".to_string(), |bank| bank.to_string()),
                j.workspaces,
                j.states.0,
                j.states.1,
                j.subs.0,
                j.subs.1,
                j.scheduler,
                j.copies
            );
        }
        out.push_str("], \"by_program\": [");
        for (i, p) in self.by_program.iter().enumerate() {
            let jobs: Vec<String> = p.jobs.iter().map(|j| string(j)).collect();
            let _ = write!(
                out,
                "{}{{\"program\": {}, \"jobs\": [{}], \"workspaces\": {}, \"before_overlay\": {}, \"shared\": {}}}",
                if i == 0 { "" } else { ", " },
                string(&p.program),
                jobs.join(", "),
                p.workspaces,
                p.before_overlay,
                p.shared
            );
        }
        let f = &self.fixed;
        let banks: Vec<String> = f.banks.iter().map(BankLine::json).collect();
        let _ = write!(
            out,
            "]}},\n  \"pad\": {},\n  \"fixed\": {{\"banks\": [{}], \"far_calls\": {}, \"far_gotos\": {}, \"tables\": {}, \"tables_left\": {}, \"bank02\": {}, \"bank02_left\": {}, \"available\": {}}},\n  ",
            pad::json(&self.pad),
            banks.join(", "),
            f.far_calls,
            f.far_gotos,
            f.tables,
            f.tables_left(),
            f.bank02,
            f.bank02_left(),
            f.available
        );
        let i = &self.interpreter;
        let at = i.at.as_ref().map_or_else(
            || "null".to_string(),
            |(at, body)| {
                format!(
                    "{{\"file\": {}, \"line\": {}, \"column\": {}, \"body\": {}}}",
                    string(&at.file),
                    at.line,
                    at.column,
                    string(body)
                )
            },
        );
        let _ = write!(
            out,
            "\"interpreter\": {{\"regions\": {}, \"deepest\": {}, \"limit\": {}, \"at\": {at}}},\n  ",
            i.regions,
            i.deepest,
            pushdown::LIMIT
        );
        self.timing.json(&mut out);
        out.push_str(",\n  ");
        if let Some(load) = &self.load {
            load.json(&mut out);
            out.push_str(",\n  ");
        }
        self.trusted.json(&mut out);
        out.push_str("\n}\n");
        out
    }
}

/// How much smaller `after` is than `before`: `−60%`, to the nearest percent.
fn saving(before: u32, after: u32) -> String {
    let saved = before.saturating_sub(after);
    format!("\u{2212}{}%", (saved * 100 + before / 2) / before.max(1))
}

fn plural<'a>(n: usize, one: &'a str, many: &'a str) -> &'a str {
    if n == 1 { one } else { many }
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
