//! The Moonshot compiler. `compile` runs the whole pipeline, top to bottom:
//!
//! ```text
//! source ─lex/parse─► AST ─resolve─► HIR ─typeck─► HIR ─build─► MIR ─analysis─► ─lower─► LIR ─layout/emit─► yaYUL
//! ```
//!
//! Each layer is verified as it's built (in debug builds and tests). Errors are collected within a
//! phase and stop the pipeline at the end of it.

pub mod alarm;
pub mod analysis;
pub mod banks;
pub mod copies;
pub mod effect;
pub mod emit;
pub mod exits;
pub mod guard;
pub mod hir;
pub mod interface;
pub mod layout;
pub mod lir;
pub mod literal;
pub mod lower;
pub mod mir;
pub mod mir_build;
pub mod pattern;
pub mod points;
pub mod report;
pub mod resolve;
pub mod symbol;
pub mod typeck;
pub mod types;
pub mod units;
pub mod verify;

use agc::{
    Word,
    arith::{Words, machine::DoubleWord},
};
use syntax::{Code, Diagnostic, Diagnostics, FileId, SourceMap, diagnostic::render_all};

use crate::{
    hir::Hir,
    layout::{Erasable, Frames, Layout},
    lir::Lir,
    mir::Mir,
    resolve::ParsedFile,
    symbol::Interner,
    types::Types,
    verify::verified,
};

/// The standard library: each module's name, file name and source.
const STDLIB: &[(&str, &str, &str)] = &[
    ("$tests", "<stdlib>/tests.moon", include_str!("stdlib/tests.moon")),
    ("$task", "<stdlib>/task.moon", include_str!("stdlib/task.moon")),
    ("$program", "<stdlib>/program.moon", include_str!("stdlib/program.moon")),
    ("$dps", "<stdlib>/dps.moon", include_str!("stdlib/dps.moon")),
    ("$pipa", "<stdlib>/pipa.moon", include_str!("stdlib/pipa.moon")),
    ("$imu", "<stdlib>/imu.moon", include_str!("stdlib/imu.moon")),
    ("$lm", "<stdlib>/lm.moon", include_str!("stdlib/lm.moon")),
    ("$rcs", "<stdlib>/rcs.moon", include_str!("stdlib/rcs.moon")),
    ("$att", "<stdlib>/att.moon", include_str!("stdlib/att.moon")),
    ("$fdai", "<stdlib>/fdai.moon", include_str!("stdlib/fdai.moon")),
    ("$lr", "<stdlib>/lr.moon", include_str!("stdlib/lr.moon")),
    ("$dsky", "<stdlib>/dsky.moon", include_str!("stdlib/dsky.moon")),
    ("$pinball", "<stdlib>/pinball.moon", include_str!("stdlib/pinball.moon")),
];

/// The runtime library's waits, `wait` and `wait_until`: states named alone, as the entry file's
/// are, which resolution adds to a program that names them.
const WAITS: (&str, &str) = ("<stdlib>/waits.moon", include_str!("stdlib/waits.moon"));

/// What every program has in its entry module: `MAIN`, the job a fresh start starts, and `OnError`.
const PRELUDE: (&str, &str) = ("<stdlib>/job.moon", include_str!("stdlib/job.moon"));

/// `MAIN`'s `goto` in the prelude, which a test build makes `goto test;`.
const MAIN_GOES_TO_MAIN: &str = "goto main;";

/// The DSKY job's `noun`, `load`, `verb` and `change_program` for a program that defines none of
/// them, which resolution adds to its entry module.
const DSKY_HOOKS: (&str, &str) = ("<stdlib>/dsky_hooks.moon", include_str!("stdlib/dsky_hooks.moon"));

/// How many test words the program template reserves, `TESTRAW0` on, for
/// `$tests::set_raw(slot: n, value: e)` to store values in and the harness to read.
pub const TEST_WORDS: u8 = 16;

/// How to compile a program.
#[derive(Debug, Clone, Copy, Default, PartialEq, Eq)]
pub struct Options {
    /// Verification mode (architecture 10): every check range analysis removed is compiled
    /// anyway, and so is every branch it decided, raising [`alarm::ANALYSIS_WRONG`] if the
    /// analysis was wrong. The test suite runs every program this way too.
    pub verify_analyses: bool,
    /// Spreads the code over the banks (crate::banks::place): each part goes in the next bank
    /// with room after the last one's, so that nearly every goto and call is far. For tests: a
    /// program that fits fits this way too.
    pub spread_banks: bool,
    /// Puts every job's own workspaces that can go in a switched erasable bank in one, the next bank
    /// round in turn (crate::layout::Frames::laid_out), not only when unswitched erasable is short.
    /// For tests: every program then runs with jobs in switched banks.
    pub spread_ebanks: bool,
    /// Poisons the workspaces (`verify::overlay::poison`): each body's entry writes a poison
    /// value over the words of its workspace that hold no input, and the overlay is laid out as
    /// without it. For tests: a broken overlay, or a word read before it is written, then reads
    /// poison at once. The test suite runs every program this way.
    pub poison: bool,
    /// Breaks one rule of the overlay on purpose, and makes the overlay verifier's errors
    /// [`Compilation::overlay_errors`] instead of a panic. For the tests that show a broken
    /// overlay fails: only a build with the `mutation` feature has it.
    #[cfg(any(test, feature = "mutation"))]
    pub mutation: Option<layout::overlay::Mutation>,
    /// Makes WCET's bounds wrong in one way on purpose, for the tests that show an undercount
    /// fails a run (proposal timing, 8): only a build with the `mutation` feature has it.
    #[cfg(any(test, feature = "mutation"))]
    pub wcet_mutation: Option<analysis::wcet::Mutation>,
    /// Breaks a rule of lowering on purpose, for the tests that show it matters: only a build
    /// with the `mutation` feature has it.
    /// The load check's findings a test's `expect-timing:` header names, which are then kept in
    /// [`Compilation::load`] and not made errors: only the codes [`TimingNotes::with`] takes. For
    /// the tests that stress the runtime past what the check bounds, not a CLI flag.
    pub timing_notes: TimingNotes,
    #[cfg(any(test, feature = "mutation"))]
    pub lower_mutation: Option<lower::Mutation>,
}

/// Which of the load check's findings are notes, not errors (load.md 17): of E1006 to E1009 and
/// E1011 only, the codes a worst case that really is too much makes. A test that stresses the
/// runtime (a task every 1 cs, a save made long on purpose) names them; the others, declarations,
/// unbounded rates and the Night Watchman, are errors everywhere.
#[derive(Debug, Clone, Copy, Default, PartialEq, Eq)]
pub struct TimingNotes(u8);

impl TimingNotes {
    const CODES: [Code; 5] = [
        Code::Overload,
        Code::DeadlineMissed,
        Code::PeriodOverrun,
        Code::RuptLock,
        Code::InterruptLate,
    ];

    /// These and `code`, or `None` for a code that can't be a note.
    #[must_use]
    pub fn with(self, code: Code) -> Option<Self> {
        let i = Self::CODES.iter().position(|&c| c == code)?;
        Some(Self(self.0 | 1 << i))
    }

    /// Whether a finding with `code` is a note.
    #[must_use]
    pub fn allows(self, code: Code) -> bool {
        Self::CODES
            .iter()
            .position(|&c| c == code)
            .is_some_and(|i| self.0 & 1 << i != 0)
    }
}

impl Options {
    /// [`Options::wcet_mutation`], which a build without the feature never has.
    fn wcet_mutation(&self) -> Option<analysis::wcet::Mutation> {
        #[cfg(any(test, feature = "mutation"))]
        return self.wcet_mutation;
        #[cfg(not(any(test, feature = "mutation")))]
        None
    }

    /// [`Options::lower_mutation`], which a build without the feature never has.
    fn lower_mutation(&self) -> Option<lower::Mutation> {
        #[cfg(any(test, feature = "mutation"))]
        return self.lower_mutation;
        #[cfg(not(any(test, feature = "mutation")))]
        None
    }

    /// [`Options::mutation`], which a build without the feature never has.
    fn mutation(&self) -> Option<layout::overlay::Mutation> {
        #[cfg(any(test, feature = "mutation"))]
        return self.mutation;
        #[cfg(not(any(test, feature = "mutation")))]
        None
    }

    /// Whether a mutation breaks what the overlay verifier checks, so that its errors are
    /// collected, not a compiler bug.
    fn overlay_broken(&self) -> bool {
        self.mutation().is_some() || matches!(self.lower_mutation(), Some(lower::Mutation::ReadBeforeWrite(_)))
    }
}

/// A layer `--dump` can print.
#[derive(Debug, Clone, Copy, PartialEq, Eq)]
pub enum Stage {
    Hir,
    Mir,
    Lir,
}

impl Stage {
    #[must_use]
    pub fn from_name(name: &str) -> Option<Stage> {
        match name {
            "hir" => Some(Stage::Hir),
            "mir" => Some(Stage::Mir),
            "lir" => Some(Stage::Lir),
            _ => None,
        }
    }
}

/// Everything one run of the compiler made: the sources, the diagnostics, and each layer it got
/// as far as building.
pub struct Compilation {
    sources: SourceMap,
    /// The entry file, in `sources`.
    entry: FileId,
    /// A test build's test side, in `sources`: a file whose items join the entry module's, and
    /// whose `test` state `MAIN` goes to instead of `main` ([`compile_test`]).
    test: Option<FileId>,
    interner: Interner,
    types: Types,
    diagnostics: Diagnostics,
    hir: Option<Hir>,
    returns: Option<exits::Returns>,
    mir: Option<Mir>,
    facts: Option<analysis::ranges::Facts>,
    roots: Option<analysis::roots::Roots>,
    yields: Option<analysis::yields::Yields>,
    lir: Option<Lir>,
    placement: Option<banks::Placement>,
    frames: Option<Frames>,
    overlay_errors: Vec<String>,
    timing: Option<analysis::wcet::Timing>,
    load: Option<analysis::load::Load>,
    timing_errors: Vec<String>,
    assembly: Option<String>,
    points: Vec<points::RestartPoint>,
}

impl Compilation {
    #[must_use]
    pub fn sources(&self) -> &SourceMap {
        &self.sources
    }

    pub fn diagnostics(&self) -> &[Diagnostic] {
        &self.diagnostics
    }

    #[must_use]
    pub fn has_errors(&self) -> bool {
        self.diagnostics.has_errors()
    }

    /// Whether it has errors other than the load check's: for the tests of other passes, whose
    /// small programs needn't be ones the CPU could run.
    #[cfg(test)]
    pub(crate) fn has_untimed_errors(&self) -> bool {
        let timed = |d: &Diagnostic| self.load.as_ref().is_some_and(|l| l.findings.contains(d));
        self.diagnostics.iter().any(|d| d.is_error() && !timed(d))
    }

    /// The diagnostics as the CLI prints them.
    #[must_use]
    pub fn render_diagnostics(&self) -> String {
        render_all(&self.diagnostics, &self.sources)
    }

    /// The yaYUL assembly, if the program compiled.
    #[must_use]
    pub fn assembly(&self) -> Option<&str> {
        self.assembly.as_deref()
    }

    /// The points a restart test can force a GOJAM at, with their labels in the assembly: empty
    /// unless the program compiled.
    #[must_use]
    pub fn restart_points(&self) -> &[points::RestartPoint] {
        &self.points
    }

    /// Where the code went in fixed memory, if the program fit.
    #[must_use]
    pub fn placement(&self) -> Option<&banks::Placement> {
        self.placement.as_ref()
    }

    /// The words of each fixed bank, 00 to 43, the assembled program uses, the runtime's and its
    /// own, as yaYUL's usage table counts them: empty unless the program compiled. A test checks
    /// it against the table, which keeps placement's sizes honest.
    #[must_use]
    pub fn fixed_usage(&self) -> Vec<(banks::Bank, u32)> {
        let (Some(lir), Some(placement), Some(_)) = (&self.lir, &self.placement, &self.assembly) else {
            return Vec::new();
        };
        let mut usage: Vec<(banks::Bank, u32)> = (0..0o44).map(|bank| (bank, agc::runtime::runtime_words(bank))).collect();
        for (bank, words) in placement.used(lir) {
            usage[usize::from(bank)].1 += words;
        }
        usage
    }

    /// Where each workspace is in `FRAMES`, if the program compiled.
    #[must_use]
    pub fn frames(&self) -> Option<&Frames> {
        self.frames.as_ref()
    }

    /// What the overlay verifier found wrong, under [`Options::mutation`]: empty otherwise, since
    /// any error is a compiler bug.
    #[must_use]
    pub fn overlay_errors(&self) -> &[String] {
        &self.overlay_errors
    }

    /// Each segment's, task's and inhibited stretch's WCET, if the program compiled.
    #[must_use]
    pub fn timing(&self) -> Option<&analysis::wcet::Timing> {
        self.timing.as_ref()
    }

    /// The marks for yaAGC's `mark-file`: a `LABEL INDEX` line for each, its index its
    /// [`analysis::wcet::MarkId`]. Empty unless the program compiled.
    #[must_use]
    pub fn mark_file(&self) -> String {
        use syntax::index::Idx;
        let ids = self.timing.iter().flat_map(|t| t.marks.iter_enumerated());
        ids.map(|(id, _)| format!("{} {}\n", id.label(), id.index())).collect()
    }

    /// A mark's name in a timing failure: its body, its place as `--dump=lir` shows it, and why
    /// it's there, as `main i3.bb0+2 (LIMIT call)`.
    #[must_use]
    pub fn mark_name(&self, id: analysis::wcet::MarkId) -> String {
        let (Some(timing), Some(lir)) = (&self.timing, &self.lir) else {
            return format!("{id:?}");
        };
        let mark = &timing.marks[id];
        let kinds: Vec<String> = mark.kinds.iter().map(ToString::to_string).collect();
        let body = self.interner.get(lir.instances[mark.at.instance].name);
        format!("{body} {} ({})", mark.place(lir), kinds.join(", "))
    }

    /// A segment's name in a timing failure and the coverage file, the same in every build of
    /// the program: `job MAIN, state main, dispatched`, `task READ`, `sub f`.
    #[must_use]
    pub fn segment_name(&self, id: analysis::wcet::SegmentId) -> String {
        use analysis::wcet::SegmentKind;
        let (Some(timing), Some(lir)) = (&self.timing, &self.lir) else {
            return format!("{id:?}");
        };
        let s = &timing.segments[id];
        let body = self.interner.get(lir.instances[s.start.instance].name);
        match s.kind {
            SegmentKind::State { job, how } => {
                let job = lir
                    .jobs
                    .iter()
                    .find(|j| j.row == job)
                    .map_or("?", |j| self.interner.get(j.name));
                format!("job {job}, state {body}, {}", report::how_text(how))
            }
            SegmentKind::Task(_) => format!("task {body}"),
            SegmentKind::Sub => format!("sub {body}"),
        }
    }

    /// Why WCET couldn't bound the program, under [`Options::mutation`]: empty otherwise, since
    /// any error is a compiler bug.
    #[must_use]
    pub fn timing_errors(&self) -> &[String] {
        &self.timing_errors
    }

    /// The load check's result, if WCET bounded the program and the build is one that flies (no
    /// `--verify-analyses`, no `--poison`).
    #[must_use]
    pub fn load(&self) -> Option<&analysis::load::Load> {
        self.load.as_ref()
    }

    /// The LIR, if the compiler got as far as building it.
    #[must_use]
    pub fn lir(&self) -> Option<&Lir> {
        self.lir.as_ref()
    }

    /// The lowered body of the state or sub named `name` (its qualified name, `MAIN.start` for a
    /// job's), if the LIR was built and lowered it.
    #[must_use]
    pub fn instance(&self, name: &str) -> Option<&lir::LirBody> {
        let lir = self.lir.as_ref()?;
        lir.instances.iter().find(|body| self.interner.get(body.name) == name)
    }

    /// Each pad var's label in the assembly and the address [`lir::Lir::pad_address`] gives it,
    /// which the report gives the ground: empty unless the program compiled. A test checks it
    /// against yaYUL's symbol table.
    #[must_use]
    pub fn pad_addresses(&self) -> Vec<(String, u16)> {
        let (Some(lir), Some(_)) = (&self.lir, &self.assembly) else {
            return Vec::new();
        };
        lir.globals
            .iter_enumerated()
            .filter_map(|(g, _)| Some((emit::global_words(g), lir.pad_address(g)?)))
            .collect()
    }

    /// The words a pad load puts in erasable, at their addresses: `loads` gives each pad var's
    /// value, by its name, as the `// pad: NAME = VALUE` lines of a test do. A value is what it
    /// would be as the var's first value: the program is compiled again with each `pad var X: T;`
    /// read as `var X: T = VALUE;`, and its errors are the value's. A pad var with no value, or a
    /// value for a name that isn't one, is an error naming it: an unloaded pad would fly as zeros.
    pub fn pad_load(&self, loads: &[(String, String)]) -> Result<Vec<(u16, u16)>, String> {
        let (Some(hir), Some(lir)) = (&self.hir, &self.lir) else {
            return Err("the program didn't compile".into());
        };
        let pads: Vec<_> = lir
            .globals
            .iter_enumerated()
            .filter(|(_, global)| global.pad.is_some())
            .collect();
        let named = |g| self.interner.get(hir.globals[g].name);
        if let Some((name, _)) = loads.iter().find(|(name, _)| !pads.iter().any(|&(g, _)| named(g) == name)) {
            return Err(format!("`pad: {name} = …` loads no pad var of the program"));
        }
        if pads.is_empty() {
            return Ok(Vec::new());
        }
        let mut text = self.sources.file(self.entry).text.clone();
        // From the last, so that each span still holds when its turn comes.
        for &(g, _) in pads.iter().rev() {
            let span = hir.globals[g].span;
            assert_eq!(span.file, self.entry, "a pad var is in the entry file");
            let Some((_, value)) = loads.iter().find(|(name, _)| name == named(g)) else {
                return Err(format!(
                    "pad var `{}` isn't loaded: it needs a `// pad: {0} = …` line",
                    named(g)
                ));
            };
            // The span is the name's: `pad` comes before it, and the type runs to the `;`.
            let (lo, hi) = (span.lo as usize, span.hi as usize);
            let pad = text[..lo].rfind("pad").expect("`pad var` comes before a pad var's name");
            let end = hi + text[hi..].find(';').expect("a pad var's type ends at a `;`");
            let declared = format!("var {}{} = {value};", &text[lo..hi], &text[hi..end]);
            text.replace_range(pad..=end, &declared);
        }
        let mut sources = SourceMap::new();
        let entry = sources.add(self.sources.file(self.entry).name.clone(), text);
        let loaded = match self.test {
            Some(test) => {
                let file = self.sources.file(test);
                let test = sources.add(file.name.clone(), file.text.clone());
                compile_test(sources, entry, test, Options::default())
            }
            None => compile(sources, entry, Options::default()),
        };
        let Some(loaded_lir) = loaded.lir.as_ref().filter(|_| !loaded.has_errors()) else {
            return Err(format!(
                "the pad values don't compile as first values:\n{}",
                loaded.render_diagnostics()
            ));
        };
        let mut words = Vec::new();
        for (g, _) in pads {
            let address = lir.pad_address(g).expect("a pad var has an address");
            let values = loaded_lir.globals[g].init.iter().flat_map(|&k| match loaded_lir.consts[k] {
                Words::Single(word) => vec![word],
                Words::Double(DoubleWord { hi, lo }) => vec![hi, lo],
            });
            words.extend((address..).zip(values.map(Word::bits)));
        }
        Ok(words)
    }

    /// The build report, if the program compiled.
    #[must_use]
    pub fn report(&self) -> Option<report::Report> {
        let (mir, facts, lir) = (self.mir.as_ref()?, self.facts.as_ref()?, self.lir.as_ref()?);
        let returns = report::returns(self.hir.as_ref()?, self.returns.as_ref()?, &self.interner, &self.sources);
        let fixed = report::Fixed::of(self.placement.as_ref()?, lir, &self.interner);
        let timing = report::TimingSection::of(self.timing.as_ref()?, lir, &self.interner);
        let trusted = report::Trusted::of(self.timing.as_ref()?, mir, lir, &self.interner, &self.sources);
        Some(report::Report::new(
            facts,
            mir,
            returns,
            lir,
            self.frames.as_ref()?,
            report::quiet_loops(
                mir,
                self.roots.as_ref()?,
                self.yields.as_ref()?,
                &self.interner,
                &self.sources,
            ),
            fixed,
            timing,
            self.load.as_ref().map(|l| report::LoadSection::of(l, &self.interner)),
            trusted,
            &self.interner,
            &self.sources,
        ))
    }

    /// The text form of a layer, if the compiler got as far as building it.
    #[must_use]
    pub fn dump(&self, stage: Stage) -> Option<String> {
        match stage {
            Stage::Hir => self.hir.as_ref().map(|h| h.dump(&self.interner, &self.types)),
            Stage::Mir => self.mir.as_ref().map(|m| m.dump(&self.interner, &self.types)),
            Stage::Lir => self.lir.as_ref().map(|l| l.dump(&self.interner)),
        }
    }
}

/// Compiles the program whose entry point is `entry`, one of `sources`' files. The standard
/// library is added to the source map.
#[must_use]
pub fn compile(sources: SourceMap, entry: FileId, options: Options) -> Compilation {
    compile_with(sources, entry, None, options)
}

/// Compiles the test build of the program whose entry point is `entry`: the program, and `test`,
/// its test side (docs/testing.md), whose items join the entry module's. `MAIN` goes to the test
/// side's `state test ()`, which starts what the test needs and goes to the program's `main`. The
/// program's own code is the same as in its flight build, [`compile`] of `entry` alone.
#[must_use]
pub fn compile_test(sources: SourceMap, entry: FileId, test: FileId, options: Options) -> Compilation {
    compile_with(sources, entry, Some(test), options)
}

fn compile_with(sources: SourceMap, entry: FileId, test: Option<FileId>, options: Options) -> Compilation {
    let mut c = Compilation {
        sources,
        entry,
        test,
        interner: Interner::default(),
        types: Types::default(),
        diagnostics: Diagnostics::new(),
        hir: None,
        returns: None,
        mir: None,
        facts: None,
        roots: None,
        yields: None,
        lir: None,
        placement: None,
        frames: None,
        overlay_errors: Vec::new(),
        timing: None,
        load: None,
        timing_errors: Vec::new(),
        assembly: None,
        points: Vec::new(),
    };
    run(&mut c, entry, test, options);
    c.diagnostics.sort();
    c
}

fn run(c: &mut Compilation, entry: FileId, test: Option<FileId>, options: Options) {
    // Parse. Every file is parsed, whatever the errors in the others.
    let stdlib: Vec<(&str, FileId)> = STDLIB
        .iter()
        .map(|&(module, name, text)| (module, c.sources.add(name, text)))
        .collect();
    let prelude = match test {
        None => c.sources.add(PRELUDE.0, PRELUDE.1),
        // A test build's `MAIN` goes to the test side's `test`, which goes to `main`.
        Some(_) => {
            let text = PRELUDE.1.replacen(MAIN_GOES_TO_MAIN, "goto test;", 1);
            assert_ne!(text, PRELUDE.1, "<stdlib>/job.moon's MAIN goes to `main`");
            c.sources.add(PRELUDE.0, text)
        }
    };
    let waits = c.sources.add(WAITS.0, WAITS.1);
    let hooks = c.sources.add(DSKY_HOOKS.0, DSKY_HOOKS.1);
    let mut parse = |file| {
        let (ast, diagnostics) = syntax::parser::parse(&c.sources, file);
        c.diagnostics.append(diagnostics);
        ast
    };
    let entry_ast = parse(entry);
    let test_ast = test.map(&mut parse);
    let stdlib_asts: Vec<_> = stdlib.iter().map(|&(_, file)| parse(file)).collect();
    let prelude_ast = parse(prelude);
    let waits_ast = parse(waits);
    let hooks_ast = parse(hooks);
    if c.has_errors() {
        return;
    }

    // Resolve names, then check types. Types are checked even where names failed to resolve, so
    // one run reports both.
    let entry = ParsedFile {
        file: entry,
        ast: &entry_ast,
    };
    let test = test.zip(test_ast.as_ref()).map(|(file, ast)| ParsedFile { file, ast });
    let stdlib: Vec<(&str, ParsedFile)> = stdlib
        .iter()
        .zip(&stdlib_asts)
        .map(|(&(module, file), ast)| (module, ParsedFile { file, ast }))
        .collect();
    let prelude = ParsedFile {
        file: prelude,
        ast: &prelude_ast,
    };
    let waits = ParsedFile {
        file: waits,
        ast: &waits_ast,
    };
    let hooks = ParsedFile {
        file: hooks,
        ast: &hooks_ast,
    };
    let Some(mut hir) = resolve::resolve(
        entry,
        &stdlib,
        resolve::EntryFiles {
            test,
            prelude,
            waits,
            hooks,
        },
        &mut c.interner,
        &mut c.types,
        &mut c.diagnostics,
    ) else {
        return;
    };
    typeck::check(&mut hir, &c.interner, &mut c.types, &mut c.diagnostics);
    if c.has_errors() {
        return;
    }
    verified(|| hir.verify(&c.types));
    let Some(returns) = exits::returns(&hir, &c.interner, &mut c.diagnostics) else {
        c.hir = Some(hir);
        return;
    };

    // MIR, and the analyses over it.
    let mut mir = mir_build::build(&hir, &returns, &c.types, &mut c.interner, &mut c.diagnostics);
    mir.coalesce_copies(&c.types);
    c.hir = Some(hir);
    c.returns = Some(returns);
    if c.has_errors() {
        c.mir = Some(mir);
        return;
    }
    verified(|| mir.verify(&c.types));
    let calls = analysis::CallGraph::build(&mir);
    analysis::check_recursion(&mir, &calls, &c.interner, &mut c.diagnostics);
    c.mir = Some(mir);
    if c.has_errors() {
        return;
    }
    let mir = c.mir.as_ref().expect("just built");
    let facts = analysis::ranges::analyse(mir, &c.types);
    analysis::ranges::warn_always_failing(&facts, &mut c.diagnostics);
    let hir = c.hir.as_ref().expect("built before MIR");
    analysis::check_requires(mir, hir, &facts, &c.interner, &mut c.diagnostics);
    analysis::effects::check_once(mir, &facts, &c.interner, &mut c.diagnostics);
    analysis::roots::check_requests(mir, &facts, &c.interner, &mut c.diagnostics);
    if c.has_errors() {
        c.facts = Some(facts);
        return;
    }

    // The backend.
    let roots = analysis::roots::Roots::find(mir, &facts);
    roots.check_writers(mir, &c.types, &c.interner, &mut c.diagnostics);
    roots.check_outputs(mir, &c.interner, &mut c.diagnostics);
    roots.check_refusals(mir, &c.interner, &mut c.diagnostics);
    roots.check_interrupt_code(mir, &c.types, &c.interner, &mut c.diagnostics);
    analysis::aborts::check_abort_jobs(mir, hir, &c.types, &facts, &roots, &c.interner, &mut c.diagnostics);
    if c.has_errors() {
        c.facts = Some(facts);
        c.roots = Some(roots);
        return;
    }
    let yields = analysis::yields::Yields::find(mir, &c.types, &facts, &roots, &c.interner, &mut c.diagnostics);
    let lowered = lower::lower(
        mir,
        &c.types,
        lower::Analyses {
            facts: &facts,
            roots: &roots,
            yields: &yields,
        },
        options.verify_analyses,
        options.lower_mutation(),
        &c.interner,
        &mut c.diagnostics,
    );
    c.facts = Some(facts);
    c.roots = Some(roots);
    c.yields = Some(yields);
    let Ok(mut lir) = lowered else { return };
    let asm: std::collections::HashSet<syntax::Span> = mir
        .bodies
        .iter()
        .flat_map(|body| body.blocks.iter())
        .flat_map(|block| &block.stmts)
        .filter_map(|stmt| match stmt {
            mir::Stmt::Asm { span, .. } => Some(*span),
            _ => None,
        })
        .collect();
    lir::peephole::run(&mut lir, &asm);
    verified(|| lir.verify());
    verified(|| lower::verify_exits(&lir, mir, c.facts.as_ref().expect("analysed")));
    if analysis::pushdown::check(&analysis::pushdown::regions(&lir), &mut c.diagnostics) {
        c.lir = Some(lir);
        return;
    }
    if options.poison {
        verify::overlay::poison(&mut lir);
        verified(|| lir.verify());
    }
    let mut placement = match banks::place(&lir, options.spread_banks) {
        Ok(placement) => placement,
        Err(full) => {
            fixed_full(c, &lir, full);
            c.lir = Some(lir);
            return;
        }
    };
    placement.apply(&mut lir);
    verified(|| lir.verify());
    verified(|| placement.verify(&lir));
    // Like the overlay check below, in every build: near-first sizing rests on it.
    let overflows = placement.overflows(&lir);
    assert!(
        overflows.is_empty(),
        "compiler bug: placement overfills a bank:\n  {}",
        overflows.join("\n  ")
    );
    // After placement, which settles what comes after each instruction.
    if asm_skips(mir, &lir, &mut c.diagnostics) {
        c.lir = Some(lir);
        return;
    }
    // After placement: a far call's return address is two words.
    let frames = Frames::laid_out(
        &lir,
        &layout::overlay::captures(mir),
        options.spread_ebanks,
        options.mutation(),
    );
    if let Some(past) = Erasable::first_past_the_end(&lir, &frames) {
        let erasable = Erasable::of(&lir, &frames);
        let body = &lir.instances[past];
        c.diagnostics.emit(
            Diagnostic::error(
                Code::ErasableFull,
                format!(
                    "the program needs {} words of erasable, and it has {}",
                    erasable.total(),
                    Erasable::AVAILABLE
                ),
                body.span,
                format!("`{}`'s workspace is the first that doesn't fit", c.interner.get(body.name)),
            )
            .with_note(format!(
                "{} words in workspaces ({} before overlay), {} for the scheduler, {} for `var`s and their working copies, {} for tests{}",
                erasable.workspaces,
                erasable.unshared,
                erasable.scheduler,
                erasable.vars,
                erasable.tests,
                if erasable.spsin > 0 { format!(", {} for SPSIN", erasable.spsin) } else { String::new() }
            ))
            .with_note(format!("the largest workspaces: {}", largest_workspaces(&lir, &frames, &c.interner)))
            .with_note(format!(
                "by root: {}",
                Erasable::by_root(&lir, &frames)
                    .iter()
                    .map(|e| format!("{} {} words", report::root_name(&e.root, &c.interner, "`"), e.total()))
                    .collect::<Vec<_>>()
                    .join(", ")
            ))
            .with_note(if erasable.switched.is_empty() {
                "no job's workspaces could go in a switched bank (E3 to E7, 255 or 256 words each): a job's go there whole, and only if no other context names them; tasks' never do".to_string()
            } else {
                format!(
                    "jobs' workspaces in switched banks: {}; no other job's fits in one",
                    erasable
                        .switched
                        .iter()
                        .map(|(bank, words)| format!("E{bank} {words} words"))
                        .collect::<Vec<_>>()
                        .join(", ")
                )
            }),
        );
        c.lir = Some(lir);
        return;
    }
    // Unlike the other verifiers, this one runs in every build: the overlay rests on it.
    // A failure in code an `@asm` is in is the `@asm`'s (E0307); any other is a compiler bug.
    if let Err(errors) = verify::overlay::check(&lir, &frames) {
        let list: Vec<String> = errors.iter().map(ToString::to_string).collect();
        if !options.overlay_broken() {
            let Some(blamed) = asm_blamed(mir, &lir, &errors) else {
                panic!("compiler bug: the overlay is wrong:\n  {}", list.join("\n  "));
            };
            for (span, error) in blamed {
                c.diagnostics.emit(
                    Diagnostic::error(
                        Code::AsmUnchecked,
                        "the overlay can't be checked through the code this `@asm` is in",
                        span,
                        "in this code",
                    )
                    .with_note(format!("the overlay verifier found {}", error.what))
                    .with_help("a call into the runtime from an `@asm` needs the calling sequence the compiler lowers it with"),
                );
            }
            c.lir = Some(lir);
            return;
        }
        c.overlay_errors = list;
    }
    // And the TC Trap's: a run the trap would restart on is the `@asm`'s it's in (E0308), or a
    // compiler bug.
    if let Err(errors) = verify::tc_trap::check(&lir, interface::interface())
        && options.mutation().is_none()
    {
        let Some(blamed) = asm_blamed(mir, &lir, &errors) else {
            let list: Vec<String> = errors.iter().map(ToString::to_string).collect();
            panic!(
                "compiler bug: the TC Trap would restart the program:\n  {}",
                list.join("\n  ")
            );
        };
        for (span, error) in blamed {
            c.diagnostics.emit(
                Diagnostic::error(
                    Code::AsmTcTrap,
                    "the TC Trap would restart the program in the code this `@asm` is in",
                    span,
                    "in this code",
                )
                .with_note(format!("the verifier found {}", error.what))
                .with_note(format!(
                    "yaAGC restarts the AGC when 5 ms pass with no `TC`-like instruction, or with only those; the limit is {} mct either way",
                    verify::tc_trap::LIMIT
                )),
            );
        }
        c.lir = Some(lir);
        return;
    }
    // So does WCET: code it can't bound is the `@asm`'s it's in (E0306), or a compiler bug.
    match analysis::wcet::analyse(&lir, interface::interface(), options.wcet_mutation()) {
        Ok(timing) => {
            // A budget is a claim about the program as it flies: the checks `--verify-analyses`
            // keeps and the words `--poison` writes aren't in it.
            if !options.verify_analyses && !options.poison {
                let hir = c.hir.as_ref().expect("lowered from HIR");
                analysis::budgets::check(hir, mir, &lir, &timing, &c.sources, &c.interner, &mut c.diagnostics);
                let (facts, roots) = (c.facts.as_ref().expect("analysed"), c.roots.as_ref().expect("found"));
                let load = analysis::load::check(hir, mir, facts, roots, &lir, &timing, &c.interner);
                for d in load.findings.iter().filter(|d| !options.timing_notes.allows(d.code)) {
                    c.diagnostics.emit(d.clone());
                }
                c.load = Some(load);
            }
            c.timing = Some(timing);
        }
        Err(errors) => {
            let list: Vec<String> = errors.iter().map(ToString::to_string).collect();
            if options.mutation().is_none() && options.wcet_mutation().is_none() {
                let Some(blamed) = asm_blamed(mir, &lir, &errors) else {
                    panic!("compiler bug: WCET can't bound the program:\n  {}", list.join("\n  "));
                };
                for (span, error) in blamed {
                    c.diagnostics.emit(
                        Diagnostic::error(
                            Code::AsmUnbounded,
                            "WCET can't bound the code this `@asm` is in",
                            span,
                            "in this code",
                        )
                        .with_note(format!("the analysis found that it {}", error.what))
                        .with_help("WCET follows a call into the runtime only by the way on the interface declares for it"),
                    );
                }
                c.lir = Some(lir);
                return;
            }
            c.timing_errors = list;
        }
    }
    let layout = Layout::new(&lir, &placement, frames.clone());
    c.assembly = Some(emit::emit(
        &lir,
        &layout,
        &placement,
        &c.sources,
        &c.interner,
        c.timing.as_ref(),
    ));
    c.points = points::restart_points(mir, &lir, &layout, &c.interner);
    c.lir = Some(lir);
    c.placement = Some(placement);
    c.frames = Some(frames);
}

/// Each of `errors` with the `@asm` in the code it names, if every one names code with an
/// `@asm` in it: otherwise the compiler, not an `@asm`, made one of them.
pub(crate) fn asm_blamed<'e>(
    mir: &Mir,
    lir: &Lir,
    errors: &'e [verify::VerifyError],
) -> Option<Vec<(syntax::Span, &'e verify::VerifyError)>> {
    let asm: std::collections::HashSet<syntax::Span> = mir
        .bodies
        .iter()
        .flat_map(|body| body.blocks.iter())
        .flat_map(|block| &block.stmts)
        .filter_map(|stmt| match stmt {
            mir::Stmt::Asm { span, .. } => Some(*span),
            _ => None,
        })
        .collect();
    let asm_in = |instance: lir::InstanceId| {
        lir.instances[instance].items.iter().find_map(|item| match item {
            lir::Item::Insn { span, .. } if asm.contains(span) => Some(*span),
            _ => None,
        })
    };
    if errors.is_empty() {
        return None;
    }
    errors
        .iter()
        .map(|error| match error.body {
            verify::Where::Lir(Some(instance)) => Some((asm_in(instance)?, error)),
            _ => None,
        })
        .collect()
}

/// E0305: an `@asm` `TS` that may overflow, or `CCS`, can skip onto what isn't an instruction.
/// What follows the `@asm` is the compiler's code, laid out by now; a skip the compiler's own
/// code makes that doesn't land is the overlay verifier's to refuse, as a compiler bug. Returns
/// whether it reported any.
fn asm_skips(mir: &Mir, lir: &Lir, diagnostics: &mut Diagnostics) -> bool {
    use agc::isa::Op;
    use lir::flow::Landing;
    let asm: std::collections::HashSet<syntax::Span> = mir
        .bodies
        .iter()
        .flat_map(|body| body.blocks.iter())
        .flat_map(|block| &block.stmts)
        .filter_map(|stmt| match stmt {
            mir::Stmt::Asm {
                op: Op::Ts | Op::Ccs,
                span,
                ..
            } => Some(*span),
            _ => None,
        })
        .collect();
    let mut reported = std::collections::HashSet::new();
    for stray in lir::flow::stray_skips(lir) {
        let lir::Item::Insn { op, span, .. } = lir.instances[stray.instance].items[stray.item] else {
            unreachable!("only instructions skip")
        };
        if !asm.contains(&span) || !reported.insert(span) {
            continue;
        }
        let onto = match stray.landing {
            Landing::Data(_) => "onto data",
            Landing::Inside(_) => "into the middle of an instruction",
            Landing::PastEnd => "past the end of the code",
            Landing::Insn(_) => unreachable!("a stray skip doesn't land on an instruction"),
        };
        let diagnostic = if op == Op::Ts {
            Diagnostic::error(
                Code::AsmSkip,
                format!("this `TS` can overflow, and its skip goes {onto}"),
                span,
                "A may hold an overflow here",
            )
            .with_note("on an overflow, `TS` skips the next word, so the word after that must start an instruction")
            .with_help("load A so that it can't overflow, or follow the `TS` with `@asm(effect: repeatable) NOOP;` for the skip to pass over")
        } else {
            Diagnostic::error(
                Code::AsmSkip,
                format!(
                    "this `CCS` can skip {} word{}, {onto}",
                    stray.words - 1,
                    if stray.words == 2 { "" } else { "s" }
                ),
                span,
                "goes to one of the next four words, by the sign of its operand",
            )
            .with_help("follow the `CCS` with the four one-word instructions it chooses between")
        };
        diagnostics.emit(diagnostic);
    }
    !reported.is_empty()
}

/// E0818's list of what takes the most: the three largest workspaces in unswitched erasable,
/// largest first, each with its words before overlay.
fn largest_workspaces(lir: &lir::Lir, frames: &layout::Frames, interner: &Interner) -> String {
    let mut sizes: Vec<(u32, &str)> = lir
        .instances
        .iter_enumerated()
        .filter(|(id, body)| frames.workspaces[*id].ebank.is_none() && body.frame.words() > 0)
        .map(|(_, body)| (body.frame.words(), interner.get(body.name)))
        .collect();
    sizes.sort_by(|a, b| b.0.cmp(&a.0).then(a.1.cmp(b.1)));
    sizes
        .iter()
        .take(3)
        .map(|(words, name)| format!("`{name}` {words} words"))
        .collect::<Vec<_>>()
        .join(", ")
}

/// E0819: the program's code doesn't fit in fixed memory.
fn fixed_full(c: &mut Compilation, lir: &Lir, full: banks::Full) {
    let mir = c.mir.as_ref().expect("lowered from MIR");
    let name = |unit| banks::unit_name(lir, unit, &c.interner, "`");
    let span = |unit| lir.instances[banks::unit_instance(lir, unit)].span;
    let largest = || {
        format!(
            "the largest parts: {}",
            banks::largest(lir, 10)
                .iter()
                .map(|&(unit, words)| format!("{} {words} words", name(unit)))
                .collect::<Vec<_>>()
                .join(", ")
        )
    };
    let diagnostic = match full {
        banks::Full::Unit {
            unit: banks::Unit::Init,
            words,
        } => {
            let var = banks::init_overflow(lir);
            Diagnostic::error(
                Code::FixedFull,
                format!("the vars' first values take {words} words of fixed memory to set, more than a bank holds"),
                mir.globals[var].span,
                format!(
                    "`{}` is the first var whose value doesn't fit",
                    c.interner.get(mir.globals[var].name)
                ),
            )
            .with_note(format!(
                "the fresh start sets every var to its first value, in one bank of {} words",
                banks::bank_room()
            ))
        }
        banks::Full::Unit { unit, words } => Diagnostic::error(
            Code::FixedFull,
            format!("{} takes {words} words of fixed memory, more than a bank holds", name(unit)),
            span(unit),
            "a state's, sub's or `run`'s code, with its constants, goes in one bank",
        )
        .with_note(format!(
            "a bank has room for {} words; split it into states or subs",
            banks::bank_room()
        )),
        banks::Full::Banks { unit } => {
            let (least, available) = (banks::least(lir), banks::available());
            let message = if least > available {
                format!("the program's code needs at least {least} words of fixed memory, and it has {available}")
            } else {
                format!(
                    "the program's code doesn't fit in the banks of fixed memory: it needs at least {least} words of the {available}, but each part goes in one bank, and the ends of the banks are left over"
                )
            };
            Diagnostic::error(
                Code::FixedFull,
                message,
                span(unit),
                format!("{} is the first part that doesn't fit", name(unit)),
            )
            .with_note(largest())
        }
        banks::Full::Jobs => {
            let name = lir.jobs[crate::emit::READY_BITS].name;
            let job = mir.jobs.iter().find(|job| job.name == name).expect("each row is a MIR job");
            Diagnostic::error(
                Code::TooManyJobs,
                format!(
                    "the program starts {} jobs, with `MAIN` and `DSKY`, but at most {}",
                    lir.jobs.len(),
                    crate::emit::READY_BITS
                ),
                mir.bodies[job.start].span,
                format!("`{}` is the first past them", c.interner.get(name)),
            )
            .with_note("the scheduler finds the job to run in one word, a bit for each job")
        }
        banks::Full::Tables { words } => {
            // Jobs, then programs, then tasks: the first that takes the tables past their room.
            // The rows LIR has, as [`banks::table_words`] counts them: a job, task or program that
            // nothing starts or selects has none.
            let job_span = |name| {
                let job = mir.jobs.iter().find(|job| job.name == name).expect("each row is a MIR job");
                mir.bodies[job.start].span
            };
            let program_span = |name| {
                mir.programs
                    .iter()
                    .find(|program| program.name == name)
                    .expect("each row is a MIR program")
                    .span
            };
            let rows: Vec<_> = lir
                .jobs
                .iter()
                .map(|job| (banks::JOB_TABLE_WORDS, job.name, job_span(job.name)))
                .chain(
                    lir.programs
                        .iter()
                        .map(|program| (banks::PROGRAM_TABLE_WORDS, program.name, program_span(program.name))),
                )
                .chain(
                    lir.tasks
                        .iter()
                        .map(|task| (banks::TASK_TABLE_WORDS, task.name, lir.instances[task.run].span)),
                )
                .collect();
            // The words that aren't a row's (the select words, and the table's end) come first.
            let mut used = words - rows.iter().map(|&(words, ..)| words).sum::<u32>();
            let &(_, first, span) = rows
                .iter()
                .find(|&&(words, ..)| {
                    used += words;
                    used > banks::table_room()
                })
                .expect("the tables are past their room");
            Diagnostic::error(
                Code::FixedFull,
                format!(
                    "too many jobs, tasks and programs: their tables take {words} words of fixed-fixed memory, and there are {}",
                    banks::table_room()
                ),
                span,
                format!("`{}` is the first that doesn't fit", c.interner.get(first)),
            )
            .with_note(format!(
                "a job takes {} words of the tables, a task {} and a program {}",
                banks::JOB_TABLE_WORDS,
                banks::TASK_TABLE_WORDS,
                banks::PROGRAM_TABLE_WORDS
            ))
        }
    };
    c.diagnostics.emit(diagnostic);
}
