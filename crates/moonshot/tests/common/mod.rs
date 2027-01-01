//! What the integration tests share: adapting a compilation for the harness, and finding the AGC
//! tools.

use std::{cell::RefCell, path::Path, sync::OnceLock};

use harness::{CompileOutcome, Diagnostic, Observation, Oracle, Rope, Script, Severity, TestPlan, Toolchain, WorkDir, YaAgc};
use moonshot::Compilation;

pub const SKIP_AGC_ENV: &str = "MOONSHOT_SKIP_AGC";
pub const REPO_ROOT: &str = concat!(env!("CARGO_MANIFEST_DIR"), "/../..");

/// What the harness needs from a compilation. It only sees this, never the compiler.
pub fn outcome(compilation: &Compilation) -> CompileOutcome {
    if let (false, Some(assembly)) = (compilation.has_errors(), compilation.assembly()) {
        let warnings = (!compilation.diagnostics().is_empty()).then(|| compilation.render_diagnostics());
        return CompileOutcome::Compiled {
            assembly: assembly.to_string(),
            warnings,
            points: compilation
                .restart_points()
                .iter()
                .map(|point| (point.name.clone(), point.labels.clone()))
                .collect(),
        };
    }
    let diagnostics = compilation
        .diagnostics()
        .iter()
        .map(|d| {
            let span = d.primary.span;
            let (line, col) = compilation.sources().file(span.file).line_col(span.lo);
            Diagnostic {
                severity: match d.severity {
                    syntax::Severity::Error => Severity::Error,
                    syntax::Severity::Warning => Severity::Warning,
                    syntax::Severity::Note => Severity::Note,
                },
                code: d.code.as_str().to_string(),
                at: Some((syntax::index::to_u32(line), syntax::index::to_u32(col))),
                message: d.message.clone(),
            }
        })
        .collect();
    CompileOutcome::Failed {
        diagnostics,
        rendered: compilation.render_diagnostics(),
    }
}

/// yaYUL and yaAGC, or `None` when they're missing and `MOONSHOT_SKIP_AGC=1` says to skip what
/// needs them.
pub fn locate_toolchain() -> Option<Toolchain> {
    match Toolchain::locate() {
        Ok(toolchain) => Some(toolchain),
        Err(_) if std::env::var_os(SKIP_AGC_ENV).is_some_and(|v| v == "1") => None,
        Err(e) => panic!("{e:#}\n\nTo run only the compile-time tests, set {SKIP_AGC_ENV}=1."),
    }
}

/// The yaAGC the tests share, or `None` when [`locate_toolchain`] says to skip.
pub fn oracle() -> Option<&'static YaAgc> {
    static ORACLE: OnceLock<Option<YaAgc>> = OnceLock::new();
    ORACLE.get_or_init(|| locate_toolchain().map(YaAgc::new)).as_ref()
}

/// Compiles `source`, a program with a `harness::plan` header, and checks it against the header:
/// its diagnostics, or what it leaves when it runs on yaAGC. Returns the run, if it ran. `relative`
/// is its repo-relative path, which it's compiled under (so snapshots don't depend on the
/// checkout's path) and which names its `.stderr` snapshot.
///
/// On a failed run the program's directory (assembly, listing, rope, I/O log) is kept, and the
/// error says where.
pub fn check_program(name: &str, relative: &str, source: &str) -> Result<Option<Observation>, String> {
    check_program_with(name, relative, source, moonshot::Options::default())
}

/// The load check's findings `plan`'s `expect-timing:` line names, as notes.
pub fn timing_notes(plan: &TestPlan) -> moonshot::TimingNotes {
    plan.timing.iter().fold(moonshot::TimingNotes::default(), |notes, code| {
        let code = syntax::Code::ALL
            .iter()
            .find(|c| c.as_str() == code)
            .expect("a code the plan checked");
        notes.with(*code).expect("a code that can be a note")
    })
}

/// That the load check found each code `plan`'s `expect-timing:` line names: a stale line fails.
fn check_timing(plan: &TestPlan, compilation: &Compilation) -> Result<(), String> {
    if plan.timing.is_empty() {
        return Ok(());
    }
    let Some(load) = compilation.load() else {
        return Err("`expect-timing:` needs a program the load check reaches".into());
    };
    for code in &plan.timing {
        if !load.findings.iter().any(|d| d.code.as_str() == code) {
            return Err(format!("`expect-timing:` names {code}, which the load check doesn't find"));
        }
    }
    Ok(())
}

/// [`check_program`], with `options` under every build it makes: a mutation (memory.md 5, proposal
/// timing 8) breaks each the same way.
pub fn check_program_with(
    name: &str,
    relative: &str,
    source: &str,
    options: moonshot::Options,
) -> Result<Option<Observation>, String> {
    check_split_program(name, relative, source, None, options)
}

/// [`check_program_with`] of a program with a test side (docs/testing.md), `test`: its
/// repo-relative path and text. The header is the test side's, and every build is the test build.
pub fn check_split_program(
    name: &str,
    relative: &str,
    source: &str,
    test: Option<(&str, &str)>,
    options: moonshot::Options,
) -> Result<Option<Observation>, String> {
    let (header_relative, header) = test.unwrap_or((relative, source));
    let path = Path::new(REPO_ROOT).join(header_relative);
    let plan = TestPlan::parse(&path, header).map_err(|e| format!("{header_relative}: {e}"))?;
    let compile = |options| match test {
        Some(test) => moonshot::compile_test_source(relative, source, test, options),
        None => moonshot::compile_source(relative, source, options),
    };
    let options = moonshot::Options {
        timing_notes: timing_notes(&plan),
        ..options
    };

    let compilation = compile(options);
    check_timing(&plan, &compilation).map_err(|e| format!("{relative}: {e}"))?;
    let again = compile(options);
    if compilation.assembly() != again.assembly() {
        return Err("compiled to different assembly on a second run".into());
    }

    let compiled = outcome(&compilation);
    if plan.check_compile(&compiled)?.is_none() {
        return Ok(None);
    }

    let Some(oracle) = oracle() else {
        eprintln!("{name}: skipped: {SKIP_AGC_ENV}=1 and this program runs on yaAGC");
        return Ok(None);
    };

    let script = plan.script().expect("a program that compiles has a script");
    // Every run logs its marks, and checks them against the bounds (proposal timing, 5.3).
    // Its coverage files are named for its path: examples and tests share names.
    let program = relative.trim_end_matches(".moon").replace('/', "-");
    // A mutated build's bounds are wrong on purpose: its runs leave no coverage.
    let mutated = options.mutation.is_some() || options.wcet_mutation.is_some();
    // Each build is assembled once: its runs after the first (its restarts) reuse the rope, and the
    // yaAGCs idle on it.
    let ropes: RefCell<Vec<(String, WorkDir, Rope)>> = RefCell::default();
    let run_checked = |run: &str, c: &Compilation, script: &Script, check: &dyn Fn(&Observation) -> Result<(), String>| {
        let name = &format!("{name}{run}");
        let assembly = c.assembly().expect("a program that runs compiled");
        let usage = c.fixed_usage();
        let mut ropes = ropes.borrow_mut();
        let at = match ropes.iter().position(|(built, ..)| built == assembly) {
            Some(at) => at,
            None => {
                let mut dir = WorkDir::new(name).map_err(|e| format!("{e:#}"))?;
                let rope = oracle
                    .toolchain
                    .assemble(assembly, &dir, name)
                    .map_err(|e| format!("{e:#}\n  (files kept in {})", dir.keep().display()))?;
                ropes.push((assembly.to_owned(), dir, rope));
                ropes.len() - 1
            }
        };
        let (_, dir, rope) = &mut ropes[at];
        Ok(&*rope)
            .and_then(|rope| {
                let script = script.clone().loaded(c.pad_load(&plan.pad)?);
                let script = moonshot::timing::marked(c, rope, script)?;
                // Placement sized each bank as yaYUL fills it: a bank it got wrong could overflow
                // with no error from yaYUL.
                let assembled = rope.fixed_usage();
                if assembled != usage {
                    let differ: Vec<String> = assembled
                        .iter()
                        .zip(&usage)
                        .filter(|(a, b)| a != b)
                        .map(|((bank, words), (_, expected))| {
                            format!("bank {bank:02o}: {words} words, placement said {expected}")
                        })
                        .collect();
                    return Err(format!("fixed memory isn't as placement counted it: {}", differ.join("; ")));
                }
                // The report gives the ground each pad var's address: it must be yaYUL's.
                for (label, expected) in c.pad_addresses() {
                    if rope.address(&label) != Some(expected) {
                        return Err(format!(
                            "pad var {label} is at {:?} in the listing, the report says {expected:o}",
                            rope.address(&label).map(|a| format!("{a:o}"))
                        ));
                    }
                }
                oracle.run(rope, &script).map_err(|e| format!("{e:#}"))
            })
            .and_then(|observation| {
                check(&observation).map_err(|e| format!("{e}\n--- debugger\n{}", observation.transcript))?;
                let measured = moonshot::timing::check(c, &observation).map_err(|e| format!("timing: {e}"))?;
                if !mutated {
                    let run = format!("{program}{run}");
                    coverage(&run, &moonshot::timing::coverage(c, &run, &measured))?;
                }
                Ok(observation)
            })
            .map_err(|e| format!("{e}\n  (files kept in {})", dir.keep().display()))
    };
    // The runs are poisoned (memory.md 5): a word the overlay gave two owners that one still
    // needed reads as poison. Poisoning adds code, so placement can make a different call far,
    // which gives its return address two words and lays the overlay out another way: then the
    // program runs unpoisoned too, so that the layout that ships is run. Under
    // `MOONSHOT_SWEEP=full` it always does.
    let poisoned = compile(moonshot::Options { poison: true, ..options });
    poisoned_as_flown(&compilation, &poisoned).map_err(|e| format!("{relative}: {e}"))?;
    if poisoned.frames() != compilation.frames() || std::env::var("MOONSHOT_SWEEP").as_deref() == Ok("full") {
        run_checked("-unpoisoned", &compilation, &script, &|o| plan.check_run(o))?;
    }
    if poisoned.assembly().is_none() {
        return Err(format!("didn't compile with --poison:\n{}", poisoned.render_diagnostics()));
    }
    let observation = run_checked("", &poisoned, &script, &|o| plan.check_run(o))?;

    // Restart tests (semantics 16.6): a run for each `restart-at:`, with its GOJAM.
    let CompileOutcome::Compiled { points, .. } = outcome(&poisoned) else {
        unreachable!("it compiled")
    };
    let restarts = plan.restart_scripts(&points).map_err(|e| format!("{relative}: {e}"))?;
    for (i, (restart, script)) in restarts.iter().enumerate() {
        run_checked(&format!("-restart{i}"), &poisoned, script, &|o| {
            plan.check_restart(restart, o)
        })?;
    }

    // Verification mode (architecture 10): the checks range analysis removed are compiled as
    // traps, and the program must still do what its header says. A trap raises its own alarm,
    // which no header expects.
    // It's spread over the banks too (crate::banks), a part a bank in turn, so that the gotos and
    // calls between its parts are far, and each job that can goes in a switched erasable bank:
    // every program tests banking.
    let options = moonshot::Options {
        verify_analyses: true,
        spread_banks: true,
        spread_ebanks: true,
        poison: true,
        ..options
    };
    // Its restart tests run spread too: a GOJAM between banks, and the resume tables and save
    // routines away from the code they go to.
    let verified = compile(options);
    let CompileOutcome::Compiled { points, .. } = outcome(&verified) else {
        return Err(format!(
            "didn't compile with --verify-analyses --poison:\n{}",
            verified.render_diagnostics()
        ));
    };
    let wrong = |e: String| {
        format!(
            "with --verify-analyses (alarm {:05o} means range analysis was wrong): {e}",
            compiler::alarm::ANALYSIS_WRONG
        )
    };
    run_checked("-verified", &verified, &script, &|o| plan.check_run(o)).map_err(wrong)?;
    let restarts = plan.restart_scripts(&points).map_err(|e| format!("{relative}: {e}"))?;
    for (i, (restart, script)) in restarts.iter().enumerate() {
        run_checked(&format!("-verified-restart{i}"), &verified, script, &|o| {
            plan.check_restart(restart, o)
        })
        .map_err(wrong)?;
    }
    Ok(Some(observation))
}

/// Where each run's timing coverage goes, a directory for each test binary (proposal timing, 5.5):
/// `scripts/timing-coverage.sh` lists what no run reached.
pub const COVERAGE_DIR: &str = concat!(env!("CARGO_TARGET_TMPDIR"), "/timing/", env!("CARGO_CRATE_NAME"));

/// Writes run `name`'s coverage file. The first of a test binary's runs empties the directory, so
/// it holds one test run's.
fn coverage(name: &str, json: &str) -> Result<(), String> {
    static EMPTIED: OnceLock<()> = OnceLock::new();
    let dir = Path::new(COVERAGE_DIR);
    EMPTIED.get_or_init(|| {
        let _ = std::fs::remove_dir_all(dir);
    });
    std::fs::create_dir_all(dir)
        .and_then(|()| std::fs::write(dir.join(format!("{name}.json")), json))
        .map_err(|e| format!("writing timing coverage to {}: {e}", dir.display()))
}

/// The poisoned build lays the overlay out as the flight build does (memory.md 5): poison goes
/// only where the words hold nothing yet, and the allocator doesn't count it. Its code can move
/// the banks so that a sub's calls are far in one build and near in the other, which gives its
/// return address a word more or less; that alone may move the words, by at most a word a sub.
fn poisoned_as_flown(flight: &Compilation, poisoned: &Compilation) -> Result<(), String> {
    let (Some(flown), Some(frames)) = (flight.frames(), poisoned.frames()) else {
        return Ok(());
    };
    if flown == frames {
        return Ok(());
    }
    let ret = |c: &Compilation| -> Vec<u8> {
        let lir = c.lir().expect("laid out");
        lir.instances
            .iter()
            .map(|body| body.frame.header.map_or(0, |h| h.ret_address_words()))
            .collect()
    };
    let moved = ret(flight).iter().zip(ret(poisoned)).filter(|&(a, b)| *a != b).count();
    let words = |f: &compiler::layout::Frames| f.words + f.switched.values().sum::<u32>();
    if moved == 0 || words(frames).abs_diff(words(flown)) > u32::try_from(moved).unwrap() {
        return Err(format!(
            "poison laid the overlay out another way: {} words of workspaces, {} in the flight build, with {moved} return addresses of another size",
            words(frames),
            words(flown)
        ));
    }
    Ok(())
}
