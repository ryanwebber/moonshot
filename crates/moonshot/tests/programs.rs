//! Runs every program in `tests/programs`, and every example in `examples/`, through the harness
//! and checks it against the expectations in its header. `harness::plan` documents the headers and the `.stderr`
//! snapshots.
//!
//! Programs that run need yaYUL and yaAGC (see `scripts/install-agc-tools.sh`). Without them the
//! test fails, unless `MOONSHOT_SKIP_AGC=1` is set, which skips only the programs that run.
//!
//! Every run records the cycle at which the program reached `EXIT` in
//! `target/tmp/cycles/<name>.txt`, and prints it.

mod common;
mod sweep;

use std::{collections::BTreeSet, path::Path};

use common::{REPO_ROOT, locate_toolchain};
use compiler::layout::overlay::Mutation;
use harness::{Action, Observation, Oracle, Script, TestPlan, Toolchain, When, WorkDir, YaAgc, plan::Expectation};

fn record_cycles(name: &str, cycles: Option<u64>) {
    let Some(cycles) = cycles else { return };
    eprintln!("{name}: EXIT at cycle {cycles}");
    let dir = Path::new(env!("CARGO_TARGET_TMPDIR")).join("cycles");
    std::fs::create_dir_all(&dir).unwrap();
    std::fs::write(dir.join(format!("{name}.txt")), format!("{cycles}\n")).unwrap();
}

/// Checks `tests/programs/<name>.moon`. build.rs generates one test per program that calls this.
fn run_program(name: &str) {
    check_program_in("tests/programs", name, name);
}

/// Checks `tests/programs/restart/<name>.moon`, a program about restarts, and sweeps it: it must
/// survive a GOJAM at every instruction (see [`sweep::sweep_program`]), placed as it is and spread
/// over the banks, fixed and erasable, and, where poisoning moved the overlay, in the layout that
/// ships. `MOONSHOT_SWEEP=full` sweeps every layout; a sampled sweep, the default suite's quick
/// check, sweeps one, picked by the program's name so a seed replays the same one. build.rs
/// generates one test per program there that calls this.
fn run_restart_program(file: &str) {
    let name = format!("restart_{file}");
    check_program_in("tests/programs/restart", file, &name);
    let relative = format!("tests/programs/restart/{file}.moon");
    let source = std::fs::read_to_string(Path::new(REPO_ROOT).join(&relative)).unwrap();
    let shipped = header_options(&relative, &source);
    let spread = moonshot::Options {
        spread_banks: true,
        spread_ebanks: true,
        ..sweep::poisoned()
    };
    let mut layouts = vec![("sweep", sweep::poisoned()), ("spread-sweep", spread)];
    if !poisoned_layout_ships(&relative, &source, shipped) {
        layouts.push(("sweep-unpoisoned", shipped));
    }
    if harness::sweep::Mode::from_env(&name) != harness::sweep::Mode::Full {
        let pick = file.bytes().map(usize::from).sum::<usize>() % layouts.len();
        layouts = vec![layouts.swap_remove(pick)];
    }
    for (suffix, options) in layouts {
        let swept = sweep::sweep_program(&format!("{name}-{suffix}"), &relative, &source, None, options);
        if let Some(swept) = swept.unwrap_or_else(|e| panic!("{e}")) {
            swept.check().unwrap_or_else(|e| panic!("{relative} ({suffix}): {e}"));
        }
    }
}

fn header_options(relative: &str, source: &str) -> moonshot::Options {
    let plan = TestPlan::parse(&Path::new(REPO_ROOT).join(relative), source).unwrap_or_else(|e| panic!("{relative}: {e}"));
    moonshot::Options {
        timing_notes: common::timing_notes(&plan),
        ..moonshot::Options::default()
    }
}

/// Whether `--poison` lays out `source`'s overlay as the `shipped` build does.
fn poisoned_layout_ships(relative: &str, source: &str, shipped: moonshot::Options) -> bool {
    let plain = moonshot::compile_source(relative, source, shipped);
    let poisoned = moonshot::compile_source(relative, source, moonshot::Options { poison: true, ..shipped });
    plain.frames() == poisoned.frames()
}

/// Checks `<dir>/<file>.moon`, as `name` in failure messages and the cycles it records.
fn check_program_in(dir: &str, file: &str, name: &str) {
    let relative = format!("{dir}/{file}.moon");
    let path = Path::new(REPO_ROOT).join(&relative);
    let source = std::fs::read_to_string(&path).unwrap_or_else(|e| panic!("{relative}: {e}"));
    match common::check_program(name, &relative, &source) {
        Ok(observation) => record_cycles(name, observation.and_then(|o| o.exit)),
        Err(e) => panic!("{e}"),
    }
}

mod program {
    include!(concat!(env!("OUT_DIR"), "/program_tests.rs"));
}

mod restart {
    include!(concat!(env!("OUT_DIR"), "/restart_tests.rs"));
}

/// Checkpoint D: the sweep catches a broken save. A runtime whose restart path no longer redoes
/// a save that a GOJAM interrupted (its save-pending check, `TC REDOSAVS`, made a `NOOP`) must
/// fail the sweep of 16.6's countdown, and of a state that goes to itself: a restart in the middle
/// of that save runs the state again with some of its parameters already new. (16.6's own saves
/// can't show that one: each goes into `wait` or out of its arm, never into the state running.)
#[test]
fn the_sweep_fails_a_runtime_that_forgets_pending_saves() {
    let runtime = runtime_without_redosavs("runtime-without-redosavs");
    let sweep = |relative: &str| sweep_on(&runtime, "broken-save-sweep", relative);
    let Some(countdown) = sweep("tests/programs/restart/ex16_6.moon") else {
        return;
    };
    assert!(
        !countdown.failures.is_empty(),
        "every one of {} GOJAMs passed without the save-pending check",
        countdown.sweep.cycles.len()
    );
    eprintln!(
        "{} of {} GOJAMs failed, as they should",
        countdown.failures.len(),
        countdown.sweep.cycles.len()
    );

    // The swap's own `restart-at:` lines catch it too: the ones in the middle of its save.
    let relative = "tests/programs/restart/goto_swaps.moon";
    let Some(swapped) = sweep(relative) else {
        return;
    };
    let failed: Vec<&str> = swapped
        .restart_at
        .iter()
        .filter(|(_, cycle)| swapped.failures.iter().any(|(failed, _)| failed == cycle))
        .map(|(line, _)| line.as_str())
        .collect();
    eprintln!("and so did {failed:?}");
    assert!(
        failed
            .iter()
            .any(|line| line.starts_with("restart-at: pair.save, hit 2, after")),
        "no restart-at line of {relative} failed without the save-pending check: {:?}",
        swapped.restart_at
    );
}

/// Checkpoint E: a task's staged stores survive a sweep that GOJAMs inside the task, and the sweep
/// would see them torn. `restart/task_staged.moon` passes its sweep with every program test; here,
/// on the runtime without the save-pending check, a GOJAM in the middle of the task's end save
/// leaves its `var`s half published, and the sweep fails there.
#[test]
fn the_sweep_fails_a_task_whose_end_save_is_not_redone() {
    let runtime = runtime_without_redosavs("runtime-without-redosavs-task");
    let relative = "tests/programs/restart/task_staged.moon";
    let Some(swept) = sweep_on(&runtime, "broken-task-save-sweep", relative) else {
        return;
    };
    // Each `restart-at` line that failed, and how.
    let failed: Vec<(&str, &str)> = swept
        .restart_at
        .iter()
        .filter_map(|(line, cycle)| {
            let (_, why) = swept.failures.iter().find(|(failed, _)| failed == cycle)?;
            Some((line.as_str(), why.as_str()))
        })
        .collect();
    eprintln!(
        "{} of {} GOJAMs failed, as they should, among them {failed:?}",
        swept.failures.len(),
        swept.sweep.cycles.len()
    );
    // Code 1 is WATCH seeing the three `var`s disagree: a torn publish, not some other failure.
    let torn = "ended in `goto $tests::fail(code: 1)`";
    assert!(
        failed
            .iter()
            .any(|(line, why)| line.starts_with("restart-at: PAIR.run.save") && why.starts_with(torn)),
        "no restart-at line in PAIR's end save left the `var`s torn without the save-pending check: {failed:?}"
    );
}

/// Checkpoint I: the restart sweep runs over a program with heavy overlap. Like every restart
/// program, overlay_heavy is run poisoned and swept (its own test); this checks, from the report's
/// JSON, that it is heavy: the overlay keeps under a third of its workspace words, and its two
/// programs' jobs share words.
#[test]
fn a_restart_program_overlaps_heavily() {
    let relative = "tests/programs/restart/overlay_heavy.moon";
    let source = std::fs::read_to_string(Path::new(REPO_ROOT).join(relative)).unwrap();
    let compilation = moonshot::compile_source(relative, &source, moonshot::Options::default());
    let report = compiler::report::json::parse(&compilation.report().expect("it compiles").json()).unwrap();
    let erasable = &report["erasable"];
    let (after, before) = (
        erasable["workspaces"].as_u64().unwrap(),
        erasable["before_overlay"].as_u64().unwrap(),
    );
    let total = erasable["by_root"]
        .iter()
        .map(|root| root["workspaces"].as_u64().unwrap())
        .sum::<u64>();
    assert!(3 * after < before, "{after} words of {before} before overlay");
    assert!(after < total, "the roots' {total} words share none");
    for program in erasable["by_program"].iter() {
        assert!(program["shared"].as_u64().unwrap() > 0, "{program:?} shares nothing");
    }
}

/// The overlay's rules each matter (memory.md 5): for each [`Mutation`] (TaskOverJob's in its own
/// test), a program whose layout it breaks. The program passes as laid out; the overlay verifier
/// refuses the broken layout (it panics in a build without a mutation, so here its errors are
/// collected instead); and, its refusal let through, the program fails at run time, and the
/// restart rule's breakage only under the sweep.
#[test]
fn the_overlay_s_rules_each_fail_a_program_broken() {
    // Each with how its run fails: the first line of the failure, which is the poisoned run's, or
    // the unpoisoned run's before it where poison lays the overlay out another way.
    let cases: [(Mutation, &str, &[&str]); 8] = [
        (
            Mutation::ParamToTemporary,
            "overlay_restart_rule",
            &["TESTW0 = 0 (octal 00000), expected 12"],
        ),
        (
            Mutation::SaveInputToTarget,
            "overlay_save_inputs",
            &["TESTW1 = 7 (octal 00007), expected 4"],
        ),
        (
            Mutation::CaptureToSub,
            "overlay_captures",
            &["TESTW1 = 6 (octal 00006), expected 7"],
        ),
        (
            Mutation::JobOverJob,
            "overlay_programs",
            &["ended in `goto $tests::fail(code: 2)`"],
        ),
        (
            Mutation::YieldLiveOverJob,
            "overlay_transients",
            &["ended in `goto $tests::fail(code: 1)`"],
        ),
        (
            Mutation::SharedOverJob,
            "overlay_shared",
            &["ended in `goto $tests::fail(code: 1)`"],
        ),
        (
            Mutation::CalleeOverCaller,
            "overlay_call_chain",
            &[
                "ASSRTVAL = 0 (octal 00000), expected 10",
                // Or a callee's temporaries take the word a caller keeps its return address in.
                "didn't reach EXIT",
            ],
        ),
        (
            Mutation::TemporaryOverTemporary,
            "overlay_temporaries",
            &["TESTW0 = 56 (octal 00070), expected 20"],
        ),
    ];
    for (mutation, file, fails) in cases {
        if !overlay_case_fails(mutation, file, fails) {
            return; // no yaAGC
        }
    }

    // Unpoisoned, the restart rule's breakage shows only when a GOJAM reruns `step`: its
    // undisturbed run passes, and the sweep fails it. (Poisoned, the word `doubled`'s poison goes
    // into is `n`'s, so every run fails.)
    let (mutation, relative) = (Mutation::ParamToTemporary, "tests/programs/restart/overlay_restart_rule.moon");
    let source = std::fs::read_to_string(Path::new(REPO_ROOT).join(relative)).unwrap();
    let options = moonshot::Options {
        mutation: Some(mutation),
        ..moonshot::Options::default()
    };
    let Some(swept) = sweep::sweep_program("mutated-sweep", relative, &source, None, options).unwrap_or_else(|e| panic!("{e}"))
    else {
        return;
    };
    assert!(
        !swept.failures.is_empty(),
        "{relative} with {mutation:?}, unpoisoned: every one of {} GOJAMs passed",
        swept.sweep.cycles.len()
    );
    eprintln!(
        "and unpoisoned its sweep failed {} of {} GOJAMs",
        swept.failures.len(),
        swept.sweep.cycles.len()
    );
}

/// A `var`'s stores take effect at its writer's save (semantics 8.3), through a working copy
/// where a store can't wait for it. Under [`StoreInPlace`](compiler::lower::Mutation::StoreInPlace)
/// there are no copies and a store goes straight to the `var`, so a restart between a store and
/// its save runs the store again on top of itself: each program, which passes its own sweep,
/// fails this one. `var_dropped_body`'s and `task_staged`'s `runs` need their copies;
/// `var_untouched_state`'s `count` has none, its store waiting for the save.
#[test]
fn a_var_s_stores_fail_the_sweep_unless_they_wait_for_the_save() {
    for file in ["var_dropped_body", "var_untouched_state", "task_staged"] {
        let relative = format!("tests/programs/restart/{file}.moon");
        let source = std::fs::read_to_string(Path::new(REPO_ROOT).join(&relative)).unwrap();
        let options = moonshot::Options {
            lower_mutation: Some(compiler::lower::Mutation::StoreInPlace),
            ..header_options(&relative, &source)
        };
        let swept = sweep::sweep_program(&format!("stores-in-place-{file}"), &relative, &source, None, options);
        let Some(swept) = swept.unwrap_or_else(|e| panic!("{e}")) else {
            return; // no yaAGC
        };
        assert!(
            !swept.failures.is_empty(),
            "{relative} with stores in place: every one of {} GOJAMs passed",
            swept.sweep.cycles.len()
        );
        eprintln!(
            "{relative}: stores in place failed {} of {} GOJAMs",
            swept.failures.len(),
            swept.sweep.cycles.len()
        );
    }
}

/// Whether `file` compiles, the overlay verifier refuses it under `mutation`, and the mutated
/// program fails with one of `fails` in the first line; false when there is no yaAGC to run it on.
fn overlay_case_fails(mutation: Mutation, file: &str, fails: &[&str]) -> bool {
    let relative = format!("tests/programs/restart/{file}.moon");
    let source = std::fs::read_to_string(Path::new(REPO_ROOT).join(&relative)).unwrap();
    let options = |mutation| moonshot::Options {
        mutation,
        ..moonshot::Options::default()
    };
    assert!(
        moonshot::compile_source(&relative, &source, options(None))
            .overlay_errors()
            .is_empty(),
        "{relative}: the overlay verifier refused the allocator's layout"
    );
    let broken = moonshot::compile_source(&relative, &source, options(Some(mutation)));
    assert!(
        !broken.overlay_errors().is_empty(),
        "{relative}: the overlay verifier let {mutation:?} through"
    );
    let name = format!("mutated-{file}");
    match common::check_program_with(&name, &relative, &source, options(Some(mutation))) {
        Ok(None) => false, // no yaAGC
        Ok(Some(_)) => panic!("{relative} passed with {mutation:?}"),
        Err(e) => {
            let first = e.lines().next().unwrap_or("");
            assert!(
                fails.iter().any(|fails| first.contains(fails)),
                "{relative} with {mutation:?} failed another way: {e}"
            );
            true
        }
    }
}

/// TaskOverJob's case of [`the_overlay_s_rules_each_fail_a_program_broken`]. SAMPLE's ten
/// temporaries reach past MAIN's count word: with fewer, the mutated layout may put them on the
/// word `mix` keeps its return address in, and MAIN hangs instead of failing.
#[test]
fn the_overlay_s_task_over_job_rule_fails_a_program_broken() {
    // SAMPLE's temporaries and MAIN's share words: MAIN's writes overflow SAMPLE's sums (alarm
    // 3001), and its count never gets to the 22 that `check` waits for, or a sum reads what
    // SAMPLE's temporaries left (TESTW0 not 0). Where the restarts land moves with every cycle the
    // interrupts and the restart path take, and some timings leave MAIN short of EXIT instead, or
    // have every `mix` read its clobbered sum as no sample taken, so `spin` fails with code 1.
    overlay_case_fails(
        Mutation::TaskOverJob,
        "overlay_task_in_sub",
        &[
            "TESTW1 = 0 (octal 00000), expected 22",
            // Any count of unsound calls: -1, 3, 8 and -41 have all been seen.
            "TESTW0 = ",
            "didn't reach EXIT",
            "goto $tests::fail(code: 1)",
        ],
    );
}

/// A copy of `runtime/` in `dir` whose restart path no longer redoes a save that a GOJAM
/// interrupted: its save-pending check, `TC REDOSAVS`, is a `NOOP`.
fn runtime_without_redosavs(dir: &str) -> std::path::PathBuf {
    const CHECK: &str = "RSTREDO\t\tTC\tREDOSAVS";
    let runtime = Path::new(env!("CARGO_TARGET_TMPDIR")).join(dir);
    copy_dir(&Path::new(REPO_ROOT).join("runtime"), &runtime);
    let restart_path = runtime.join("sched/restart.agc");
    let text = std::fs::read_to_string(&restart_path).unwrap();
    assert_eq!(
        text.matches(CHECK).count(),
        1,
        "the save-pending check moved: update this test"
    );
    std::fs::write(&restart_path, text.replace(CHECK, "RSTREDO\t\tNOOP\t")).unwrap();
    runtime
}

/// The sweep of the program at `relative` on `runtime`; `None` without yaAGC.
fn sweep_on(runtime: &Path, name: &str, relative: &str) -> Option<sweep::Swept> {
    sweep_on_with(runtime, name, relative, sweep::poisoned())
}

fn sweep_on_with(runtime: &Path, name: &str, relative: &str, options: moonshot::Options) -> Option<sweep::Swept> {
    let source = std::fs::read_to_string(Path::new(REPO_ROOT).join(relative)).unwrap();
    let swept = sweep::sweep_program(name, relative, &source, Some(runtime), options);
    swept.unwrap_or_else(|e| panic!("{e}"))
}

/// A save redone after a restart must run in its job's erasable bank (proposal memory, 4.6):
/// with `--spread-ebanks`, COUNT's workspaces are in E4, and a `REDOSAVS` that left EBANK at the
/// restart path's E3 would write its next state's parameters into E3's words. two_roots passes
/// its counts in parameters, so a GOJAM in the middle of COUNT's save shows it.
#[test]
fn the_sweep_fails_a_runtime_that_redoes_saves_in_the_wrong_ebank() {
    const SET: &str = "\t\tCA\tSAVEB\t\t# IN THE EBANK ITS CALLER HAD, AS SAVE RAN IT: SAVE\n\t\tTS\tEBANK\t";
    let runtime = Path::new(env!("CARGO_TARGET_TMPDIR")).join("runtime-without-redosavs-ebank");
    copy_dir(&Path::new(REPO_ROOT).join("runtime"), &runtime);
    let save = runtime.join("sched/save.agc");
    let text = std::fs::read_to_string(&save).unwrap();
    assert_eq!(text.matches(SET).count(), 1, "REDOSAVS's EBANK moved: update this test");
    // NOOPs, a word each, so that the runtime is the size placement counts.
    std::fs::write(
        &save,
        text.replace(
            SET,
            "\t\tNOOP\t\t\t# IN THE EBANK ITS CALLER HAD, AS SAVE RAN IT: SAVE\n\t\tNOOP\t",
        ),
    )
    .unwrap();
    let options = moonshot::Options {
        spread_ebanks: true,
        ..sweep::poisoned()
    };
    let relative = "tests/programs/restart/two_roots.moon";
    let Some(swept) = sweep_on_with(&runtime, "wrong-ebank-sweep", relative, options) else {
        return;
    };
    assert!(
        !swept.failures.is_empty(),
        "every one of {} GOJAMs passed with REDOSAVS in E3",
        swept.sweep.cycles.len()
    );
    eprintln!(
        "{} of {} GOJAMs failed, as they should",
        swept.failures.len(),
        swept.sweep.cycles.len()
    );
}

/// A run that ends in `$tests::fail` fails its test with the fail's code, though its `expect:`
/// line holds, and a test with no header fails unless it ends in `$tests::pass`.
#[test]
fn a_test_fails_on_tests_fail() {
    if common::oracle().is_none() {
        return;
    }
    let source = "// expect: TESTW0 = 1\n\
                  state main () {\n\
                  \x20   $tests::set_raw(slot: 0, value: 1);\n\
                  \x20   goto $tests::fail(code: 0o17);\n\
                  }\n";
    let Err(e) = common::check_program("fails_on_fail", "tests/fails_on_fail.moon", source) else {
        panic!("a run that ended in $tests::fail passed");
    };
    assert!(e.starts_with("ended in `goto $tests::fail(code: 15)`"), "{e}");

    let source = "state main () {\n    done;\n}\n";
    let Err(e) = common::check_program("done_without_pass", "tests/done_without_pass.moon", source) else {
        panic!("a test with no header passed without $tests::pass");
    };
    assert!(e.starts_with("ended without `goto $tests::pass`"), "{e}");
}

/// An `expect-timing:` line turns the findings it names into notes, and fails a test whose load
/// check doesn't find one of them, or finds another.
#[test]
fn an_expect_timing_line_fails_on_a_code_not_found() {
    let busy = "job BUSY(priority: 10) {\n\
                \x20   state start () {\n\
                \x20       goto wait(for: 1cs) then goto start;\n\
                \x20   }\n\
                }\n\
                state main () {\n\
                \x20   $core::start(BUSY);\n\
                \x20   goto $tests::pass;\n\
                }\n";
    let noted = format!("// expect-timing: E1006\n{busy}");
    if let Err(e) = common::check_program("timing_noted", "tests/timing_noted.moon", &noted) {
        assert!(!e.contains("failed to compile") && !e.contains("expect-timing"), "{e}");
    }

    let Err(e) = common::check_program("timing_unnamed", "tests/timing_unnamed.moon", busy) else {
        panic!("an overloaded test with no `expect-timing:` compiled");
    };
    assert!(e.contains("error[E1006]"), "{e}");

    let stale = format!("// expect-timing: E1007\n{noted}");
    let Err(e) = common::check_program("timing_stale", "tests/timing_stale.moon", &stale) else {
        panic!("a stale `expect-timing:` line passed");
    };
    assert!(e.contains("names E1007, which the load check doesn't find"), "{e}");
}

/// Copies the directory `from` to `to`, replacing what was there.
fn copy_dir(from: &Path, to: &Path) {
    let _ = std::fs::remove_dir_all(to);
    std::fs::create_dir_all(to).unwrap();
    for entry in std::fs::read_dir(from).unwrap() {
        let entry = entry.unwrap();
        let target = to.join(entry.file_name());
        if entry.file_type().unwrap().is_dir() {
            copy_dir(&entry.path(), &target);
        } else {
            std::fs::copy(entry.path(), &target).unwrap();
        }
    }
}

/// Checks `examples/<name>.moon`, which build.rs generates one test per example to call. An
/// example is a program test with more asked of it: it must run to `EXIT` as its header
/// expects, compile with no warnings, and if it quotes its build report (an indented comment
/// block that starts `//     Checks remaining:`, `//     Interpreter:`, `//     Timing` or `//     Trusted`), each section it quotes must be
/// what the compiler reports.
///
/// An example with a test side, `<name>.test.moon` beside it (docs/testing.md), is a flight
/// program: its header is the test side's, and it's tested in its test build. Its flight build,
/// the program alone, must compile with no warnings and have none of `$tests`' words.
fn run_example(name: &str) {
    let relative = format!("examples/{name}.moon");
    let path = Path::new(REPO_ROOT).join(&relative);
    let source = std::fs::read_to_string(&path).unwrap_or_else(|e| panic!("{relative}: {e}"));
    let test_relative = format!("examples/{name}.test.moon");
    let test_path = Path::new(REPO_ROOT).join(&test_relative);
    let test_source = test_path.exists().then(|| std::fs::read_to_string(&test_path).unwrap());
    let test = test_source.as_deref().map(|text| (test_relative.as_str(), text));
    let (header_path, header) = test.map_or((&path, source.as_str()), |(_, text)| (&test_path, text));
    let plan = TestPlan::parse(header_path, header).unwrap_or_else(|e| panic!("{relative}: {e}"));
    assert!(
        matches!(plan.expectation, Expectation::Values(_) | Expectation::Pass),
        "{relative}: an example must run to `EXIT`, to the result its `// expect:` lines give or to `goto $tests::pass`"
    );
    let options = moonshot::Options::default();
    let flight = moonshot::compile_source(&relative, &source, options);
    if test.is_some() {
        assert!(
            flight.diagnostics().is_empty(),
            "{relative}: its flight build must compile with no errors or warnings:\n{}",
            flight.render_diagnostics()
        );
        let words = test_words(flight.assembly().expect("it compiled"));
        assert_eq!(words, Vec::<&str>::new(), "{relative}: its flight build has test words");
    }
    let tested;
    let compilation = match test {
        Some(test) => {
            tested = moonshot::compile_test_source(&relative, &source, test, options);
            &tested
        }
        None => &flight,
    };
    assert!(
        compilation.diagnostics().is_empty(),
        "{relative}: an example must compile with no errors or warnings:\n{}",
        compilation.render_diagnostics()
    );
    let json = compilation.report().expect("it compiled").json();
    if let Err(e) = compiler::report::json::parse(&json) {
        panic!("{relative}: the report's JSON doesn't read back: {e}\n{json}");
    }
    if let Some(quoted) = quoted_report(&source) {
        // A program quotes its own build's report: the flight build's, when it has a test side.
        let report = flight.report().expect("it compiled").text();
        let mut sections = report_sections(&report).into_iter();
        for quote in report_sections(&quoted) {
            assert!(
                sections.any(|s| s == quote),
                "{relative}: the build report it quotes is out of date: the compiler says\n{report}\nwhere it quotes\n{quote}"
            );
        }
    }
    match common::check_split_program(name, &relative, &source, test, options) {
        Ok(observation) => record_cycles(&format!("example_{name}"), observation.and_then(|o| o.exit)),
        Err(e) => panic!("{e}"),
    }
}

/// The words of `$tests` an assembly defines: `ASSRTVAL`, and `TESTEND`, `TESTFAIL` and the
/// slots (`lir::TestWords`).
fn test_words(assembly: &str) -> Vec<&str> {
    assembly
        .lines()
        .filter_map(|line| {
            line.split_whitespace()
                .next()
                .filter(|_| !line.starts_with(char::is_whitespace))
        })
        .filter(|label| label.starts_with("TEST") || *label == agc::runtime::ASSRTVAL)
        .collect()
}

/// The build report an example quotes: the comment lines indented by four more spaces, from the
/// one that starts `Checks remaining:`, `Erasable`, `Interpreter:`, `Timing`, `Trusted` or `Load` on, with the comment
/// marks taken off.
fn quoted_report(source: &str) -> Option<String> {
    const INDENT: &str = "//     ";
    let mut lines = source
        .lines()
        .skip_while(|line| {
            !["Checks remaining:", "Erasable", "Interpreter:", "Timing", "Trusted", "Load"]
                .iter()
                .any(|s| line.starts_with(&format!("//     {s}")))
        })
        .peekable();
    lines.peek()?;
    Some(
        lines
            .map_while(|line| line.strip_prefix(INDENT))
            .map(|line| format!("{line}\n"))
            .collect(),
    )
}

/// A report's sections: each line that isn't indented, with the indented lines under it. An
/// example may quote some of them, in order, and leave the others out.
fn report_sections(report: &str) -> Vec<String> {
    let mut sections: Vec<String> = Vec::new();
    for line in report.lines() {
        match sections.last_mut() {
            Some(section) if line.starts_with(' ') => section.push_str(line),
            _ => sections.push(line.to_string()),
        }
        sections.last_mut().expect("just pushed").push('\n');
    }
    sections
}

/// A run on a pooled yaAGC, one `reset` after a run of the same rope, is the run a fresh yaAGC
/// makes: the same values, the same cycle at EXIT and the same I/O. examples/p66 runs jobs,
/// waits and a program select in the harness's world, so a reset that left any timer, counter or
/// interrupt behind would show as a different descent.
#[test]
fn a_pooled_yaagc_runs_a_program_as_a_fresh_one() {
    let Some(oracle) = common::oracle() else { return };
    let relative = "examples/p66.moon";
    let path = Path::new(REPO_ROOT).join(relative);
    let source = std::fs::read_to_string(&path).unwrap();
    let plan = TestPlan::parse(&path, &source).unwrap();
    let compilation = moonshot::compile_source(relative, &source, moonshot::Options::default());
    let assembly = compilation.assembly().expect("p66 compiles");
    // Untraced: a traced run of p66 takes seconds. reset_matches_a_fresh_yaagc compares traces.
    let script = plan.script().unwrap();
    let dir = WorkDir::new("pooled-p66").unwrap();
    let rope = oracle.toolchain.assemble(assembly, &dir, "pooled-p66").unwrap();
    let seen = |mut observation: Observation| {
        observation.transcript.clear();
        observation
    };
    let fresh = seen(oracle.run(&rope, &script).unwrap());
    for run in 1..=2 {
        let pooled = seen(oracle.run(&rope, &script).unwrap());
        assert!(format!("{rope:?}").contains("1 idle yaAGCs"), "run {run} reused the yaAGC");
        assert_eq!(pooled.symbols, fresh.symbols, "pooled run {run}: the values");
        assert_eq!(pooled.exit, fresh.exit, "pooled run {run}: EXIT's cycle");
        assert_eq!(pooled.io, fresh.io, "pooled run {run}: the I/O");
        assert_eq!(pooled.cycles, fresh.cycles, "pooled run {run}: the cycles");
    }
}

mod example {
    include!(concat!(env!("OUT_DIR"), "/example_tests.rs"));
}

/// examples/README.md links every example, and only those that exist, so the list can't drift
/// from the directory.
#[test]
fn examples_are_in_the_readme() {
    let dir = Path::new(REPO_ROOT).join("examples");
    let readme = std::fs::read_to_string(dir.join("README.md")).unwrap();
    let listed: BTreeSet<&str> = readme
        .split("](")
        .skip(1)
        .filter_map(|rest| rest.split_once(')').map(|(target, _)| target))
        .filter(|target| target.ends_with(".moon"))
        .collect();
    let files: BTreeSet<String> = std::fs::read_dir(&dir)
        .unwrap()
        .map(|entry| entry.unwrap().file_name().to_string_lossy().into_owned())
        .filter(|name| name.ends_with(".moon"))
        .collect();
    let missing: Vec<&String> = files.iter().filter(|f| !listed.contains(f.as_str())).collect();
    let stale: Vec<&&str> = listed.iter().filter(|l| !files.contains(**l)).collect();
    assert!(
        missing.is_empty(),
        "examples/README.md doesn't link these examples: {missing:?}"
    );
    assert!(
        stale.is_empty(),
        "examples/README.md links examples that don't exist: {stale:?}"
    );
}

/// examples/p66.moon and examples/descent.moon fly the same DAP, ROD and navigation: each part
/// is a block between `// shared: <name>` and `// end shared: <name>` lines, the same text in
/// both files, as there are no modules of a program's own to share it through.
#[test]
fn p66_and_descent_share_their_code() {
    fn blocks(file: &str) -> Vec<(String, String)> {
        let text = std::fs::read_to_string(Path::new(REPO_ROOT).join(file)).unwrap();
        let mut blocks = Vec::new();
        let mut rest = text.as_str();
        while let Some((_, after)) = rest.split_once("\n// shared: ") {
            let (name, _) = after.split_once('\n').unwrap();
            let end = format!("\n// end shared: {name}\n");
            let (block, tail) = after
                .split_once(end.as_str())
                .unwrap_or_else(|| panic!("{file}: `shared: {name}` has no `end shared: {name}`"));
            blocks.push((name.to_string(), block.to_string()));
            rest = tail;
        }
        blocks
    }
    let p66 = blocks("examples/p66.moon");
    let descent = blocks("examples/descent.moon");
    let names = |blocks: &[(String, String)]| blocks.iter().map(|(name, _)| name.clone()).collect::<Vec<_>>();
    assert!(!p66.is_empty(), "examples/p66.moon has no shared blocks");
    assert_eq!(names(&p66), names(&descent), "the two files share different blocks");
    for ((name, a), (_, b)) in p66.iter().zip(&descent) {
        assert!(
            a == b,
            "the shared block `{name}` differs between examples/p66.moon and examples/descent.moon"
        );
    }
}

/// examples/time_to_ground.moon is example 16.1 of docs/semantics.md, so the example the
/// design shows is one that runs. Its code block ends with the `// expect:` line, which the
/// file has in its header instead.
#[test]
fn time_to_ground_is_semantics_16_1() {
    let doc = std::fs::read_to_string(Path::new(REPO_ROOT).join("docs/semantics.md")).unwrap();
    let block = doc
        .split_once("\n### 16.1 ")
        .and_then(|(_, section)| section.split_once("```moonshot\n"))
        .and_then(|(_, rest)| rest.split_once("\n```"))
        .map(|(block, _)| block)
        .expect("semantics.md has a section 16.1 with a moonshot code block");
    let block = block
        .trim_end()
        .strip_suffix("// expect: ASSRTVAL = 60")
        .expect("16.1 ends with its expect line");
    let example = std::fs::read_to_string(Path::new(REPO_ROOT).join("examples/time_to_ground.moon")).unwrap();
    let (_header, body) = example
        .split_once("\n\n")
        .expect("the example has a header, then a blank line");
    assert_eq!(
        body.trim_end(),
        block.trim_end(),
        "examples/time_to_ground.moon and semantics.md 16.1 differ"
    );
}
/// semantics.md 16.5 is what tests/programs/ex16_5.moon runs with the crew's keys and
/// restart/ex16_5.moon sweeps: each has the section's code block as it stands, then its test part.
#[test]
fn ex16_5_is_semantics_16_5() {
    let doc = std::fs::read_to_string(Path::new(REPO_ROOT).join("docs/semantics.md")).unwrap();
    let block = doc
        .split_once("\n### 16.5 ")
        .and_then(|(_, section)| section.split_once("```moonshot\n"))
        .and_then(|(_, rest)| rest.split_once("\n```"))
        .map(|(block, _)| block)
        .expect("semantics.md has a section 16.5 with a moonshot code block");
    for file in ["tests/programs/ex16_5.moon", "tests/programs/restart/ex16_5.moon"] {
        let program = std::fs::read_to_string(Path::new(REPO_ROOT).join(file)).unwrap();
        assert!(
            program.contains(block),
            "{file} doesn't have semantics.md 16.5's code as it stands"
        );
    }
}
/// semantics.md 16.7 shows what the `goto` in the arm of 16.2's wait becomes, and it's what
/// the compiler makes of tests/programs/restart/ex16_2.moon (16.2's phase-3 form): the same
/// instructions with the same operands, but for the names of labels and addresses, which the doc
/// makes readable. A name must stand for the same thing everywhere it's used, both ways round.
#[test]
fn semantics_16_7_is_what_the_goto_becomes() {
    // 16.2's shared `display_value`, which ex16_2 doesn't have (phase 4 brings shared data): the
    // save routine copies its working copy with these two lines, and nothing else does.
    const EXCLUDED: [&str; 2] = ["CA G1.WC.DISPVAL", "TS DISPLAY_VALUE"];

    let doc = std::fs::read_to_string(Path::new(REPO_ROOT).join("docs/semantics.md")).unwrap();
    let block = doc
        .split_once("\n### 16.7 ")
        .and_then(|(_, section)| section.split_once("```\n"))
        .and_then(|(_, rest)| rest.split_once("\n```"))
        .map(|(block, _)| block)
        .expect("semantics.md has a section 16.7 with a code block");
    let mut doc_lines = instructions(block);
    let before = doc_lines.len();
    doc_lines.retain(|(_, op, operand)| !EXCLUDED.contains(&format!("{op} {operand}").as_str()));
    assert_eq!(
        before - doc_lines.len(),
        EXCLUDED.len(),
        "16.7 no longer has the excluded lines"
    );

    let relative = "tests/programs/restart/ex16_2.moon";
    let source = std::fs::read_to_string(Path::new(REPO_ROOT).join(relative)).unwrap();
    let compilation = moonshot::compile_source(relative, &source, header_options(relative, &source));
    let assembly = compilation.assembly().expect("ex16_2 compiles");
    // The arm's goto, from its source comment to the jump into the new state; then the save
    // routine it names, which may follow it straight away.
    let (_, goto) = assembly
        .split_once("\n# STATE COUNTER.countdown.then.reached ")
        .and_then(|(_, arm)| {
            arm.split_once(
                "# goto wait_until(time: tick_at) then goto countdown(remaining: remaining - 1, tick_at: tick_at + 2cs);",
            )
        })
        .and_then(|(_, rest)| rest.split_once('\n'))
        .expect("ex16_2 has the goto, in the arm of its wait");
    let goto = &goto[..goto.find("\t# ").unwrap_or(goto.len())];
    let cadr = instructions(goto)
        .into_iter()
        .find(|(_, op, _)| op == "CAF")
        .map(|(_, _, operand)| operand)
        .expect("the goto saves");
    let routine = cadr_target(assembly, &cadr);
    let goto = &goto[..goto.find(&format!("\n{routine}\t")).unwrap_or(goto.len())];
    let mut generated = instructions(goto);
    let start = assembly
        .find(&format!("\n{routine}\t"))
        .expect("the save routine is in the assembly");
    let body = &assembly[start + 1..];
    let end = body.find("TCF\tSWRETURN").expect("the routine ends at SWRETURN") + "TCF\tSWRETURN".len();
    generated.extend(instructions(&body[..end]));

    let mut names: Vec<(String, String)> = Vec::new();
    let mut same = |doc: &str, generated: &str| -> bool {
        match names.iter().find(|(d, g)| d == doc || g == generated) {
            Some((d, g)) => d == doc && g == generated,
            None => {
                names.push((doc.to_owned(), generated.to_owned()));
                true
            }
        }
    };
    let shown = |lines: &[(Option<String>, String, String)]| -> String {
        lines
            .iter()
            .map(|(label, op, operand)| format!("{:<16}{op:<8}{operand}", label.as_deref().unwrap_or("")))
            .collect::<Vec<_>>()
            .join("\n")
    };
    let mismatch = format!(
        "semantics.md 16.7 isn't what the compiler makes of {relative}'s goto.\n--- 16.7\n{}\n--- generated\n{}",
        shown(&doc_lines),
        shown(&generated)
    );
    assert_eq!(doc_lines.len(), generated.len(), "{mismatch}");
    for ((doc_label, doc_op, doc_operand), (label, op, operand)) in doc_lines.iter().zip(&generated) {
        let numeric = matches!(op.as_str(), "OCT" | "DEC");
        let operands_match = if numeric {
            doc_operand == operand
        } else {
            same(doc_operand, operand)
        };
        let labels_match = match (doc_label, label) {
            (Some(d), Some(g)) => same(d, g),
            (None, None) => true,
            _ => false,
        };
        assert!(
            doc_op == op && operands_match && labels_match,
            "{doc_op} {doc_operand} against {op} {operand}\n{mismatch}"
        );
    }
}

/// The instructions in a listing: each line's label (if it has one), opcode and operand, with
/// comments, blank lines and the spaces inside an operand left out.
fn instructions(listing: &str) -> Vec<(Option<String>, String, String)> {
    listing
        .lines()
        .map(|line| line.split_once('#').map_or(line, |(code, _)| code))
        .filter(|code| !code.trim().is_empty())
        .map(|code| {
            let label = (!code.starts_with([' ', '\t'])).then(|| code.split_whitespace().next().unwrap().to_owned());
            let mut words = code.split_whitespace().skip(usize::from(label.is_some()));
            let op = words.next().unwrap_or_default().to_owned();
            (label, op, words.collect())
        })
        // A mark (proposal timing, 5.1) is an EQUALS, which takes no word.
        .filter(|(_, op, _)| op != "EQUALS")
        .collect()
}

/// The label a `CADRSnn + n` constant names, `nn` the bank's pool.
fn cadr_target(assembly: &str, constant: &str) -> String {
    let (pool, n) = constant
        .split_once('+')
        .filter(|(pool, _)| pool.starts_with("CADRS"))
        // Past 7 the offset is decimal, `+11D` (emit.rs `address`).
        .and_then(|(pool, n)| Some((pool, n.strip_suffix('D').unwrap_or(n).parse::<usize>().ok()?)))
        .unwrap_or_else(|| panic!("the save's CADR is {constant}, not one of a CADRS pool"));
    let table = &assembly[assembly.find(&format!("\n{pool}\t")).expect("the assembly has the pool") + 1..];
    let line = table.lines().nth(n).expect("CADRS has the entry");
    line.split_whitespace().last().unwrap().to_owned()
}

/// After `EXIT` the AGC idles: it keeps tickling the night watchman, and nothing restarts it. The
/// run watches `ENDOFJOB`, which the last job ends at once before the scheduler goes to `EXIT`; a
/// breakpoint on `EXIT` would stop every time round its loop.
#[test]
fn exit_idles_without_restarting() {
    let Some(toolchain) = locate_toolchain() else { return };
    let name = "exit_idles";
    let compilation = moonshot::compile_source("exit_idles.moon", "state main () { done; }\n", moonshot::Options::default());
    let dir = WorkDir::new(name).unwrap();
    let seconds = 0.2;
    let script = Script::for_seconds(seconds).point(agc::runtime::ENDOFJOB);
    let observation = run_timed(&toolchain, &compilation, &dir, name, script).unwrap_or_else(|e| panic!("{e}"));
    assert!(
        observation.hits.iter().any(|hit| hit.label == agc::runtime::ENDOFJOB),
        "never reached ENDOFJOB:\n{}",
        observation.transcript
    );
    assert_eq!(observation.restarts, [], "restarted after EXIT:\n{}", observation.transcript);
    assert!(observation.cycles >= harness::oracle::cycles(seconds));
}

/// When every job has ended the rope goes to P00, as `GOTOPOOH` does: `EXIT` selects P00's row, so
/// PROG shows 00, and the AGC idles with the DSKY live, taking keys, and nothing restarts it. J
/// runs 30 cs, so that a 120 ms tick of pinball's sees P01 and PROG shows it: a program that
/// comes and goes between two leaves PROG blank, as a fresh start does.
#[test]
fn a_finished_program_goes_to_p00_with_the_dsky_live() {
    let Some(toolchain) = locate_toolchain() else { return };
    let name = "end_p00";
    let source = "program P01 (number: 1) { J }\n\
                  job J (priority: 10) {\n\
                  state start () { goto wait(for: 30cs) then goto finish; }\n\
                  state finish () { done; }\n\
                  }\n\
                  state main () { goto $program::select(next: P01); }\n";
    let compilation = moonshot::compile_source("end_p00.moon", source, moonshot::Options::default());
    let dir = WorkDir::new(name).unwrap();
    let seconds = 2.0;
    let keys = harness::dsky::parse_keys("V06N36").unwrap();
    let script = Script::for_seconds(seconds)
        .point(agc::runtime::ENDOFJOB)
        .keys(&keys, harness::dsky::KEY_INTERVAL)
        .read("SELPROG");
    let observation = run_timed(&toolchain, &compilation, &dir, name, script).unwrap_or_else(|e| panic!("{e}"));
    assert!(
        observation.hits.iter().any(|hit| hit.label == agc::runtime::ENDOFJOB),
        "never reached ENDOFJOB:\n{}",
        observation.transcript
    );
    assert_eq!(
        observation.restarts,
        [],
        "restarted after the end:\n{}",
        observation.transcript
    );
    assert!(observation.cycles >= harness::oracle::cycles(seconds));
    assert_eq!(observation.value("SELPROG").map(agc::Word::bits), Some(0), "SELPROG");
    let display = observation.display();
    assert_eq!(display.field(harness::dsky::Field::Prog), "00", "{display}");
    assert_eq!(display.field(harness::dsky::Field::Verb), "06", "{display}");
    assert_eq!(display.field(harness::dsky::Field::Noun), "36", "{display}");
}

/// A select's walk steps only the rows some program lists, as the analysis charges it
/// (`Lir::listed_rows`): select_walk_unlisted.moon has ten rows, three of them listed (SEL, A and
/// B), and selects three times, so `SELDO`, a row's step, runs three times a walk, where walks of
/// every row would run it thirty times.
#[test]
fn a_select_walk_steps_only_the_listed_rows() {
    let Some(toolchain) = locate_toolchain() else { return };
    let name = "select_walk_steps";
    let relative = "tests/programs/select_walk_unlisted.moon";
    let source = std::fs::read_to_string(Path::new(REPO_ROOT).join(relative)).unwrap();
    let compilation = moonshot::compile_source(relative, &source, header_options(relative, &source));
    let dir = WorkDir::new(name).unwrap();
    let script = Script::to_exit().point("SELDO");
    let observation = run_timed(&toolchain, &compilation, &dir, name, script).unwrap_or_else(|e| panic!("{e}"));
    let steps = observation.hits.iter().filter(|hit| hit.label == "SELDO").count();
    assert!(observation.exit.is_some(), "never reached EXIT:\n{}", observation.transcript);
    assert_eq!(steps, 9, "SELDO's runs");
}

/// The load check's responses cover what a run takes: W's start from MAIN's select (the release)
/// to its first sleep, and each wake from its due to the next sleep, the due taken at its earliest,
/// 19 cs after the sleep before (a wait's first wake may come 1 cs early). W is above L, the
/// slack, whose runs are in the way of each release but the last; W is the only job that sleeps.
#[test]
fn a_run_s_responses_are_within_their_bounds() {
    use compiler::analysis::load::{Bound, Release};
    let Some(toolchain) = locate_toolchain() else { return };
    let name = "response_bounds";
    let source = "var wakes: int in 0 .. 10 = 0;\n\
                  job W(priority: 30) {\n\
                  \x20   state start () { goto wait(for: 20cs) then goto woke; }\n\
                  \x20   state woke () {\n\
                  \x20       wakes = saturate((wakes + 1) as int in 0 .. 10);\n\
                  \x20       if wakes == 5 { goto $tests::pass; }\n\
                  \x20       goto wait(for: 20cs) then goto woke;\n\
                  \x20   }\n\
                  }\n\
                  job L(priority: 10) {\n\
                  \x20   state start () { if wakes < 4 { goto start; } done; }\n\
                  }\n\
                  program P1(number: 1) { W, L }\n\
                  state main () { goto $program::select(next: P1); }\n";
    let compilation = moonshot::compile_source("response_bounds.moon", source, moonshot::Options::default());
    let load = compilation
        .load()
        .unwrap_or_else(|| panic!("{}", compilation.render_diagnostics()));
    let jobs = &compilation.lir().unwrap().jobs;
    let bound = |release| {
        // W is the job at priority 30.
        let w = |r: &&compiler::analysis::load::Response| r.root < jobs.len() && jobs[r.root].priority == 30;
        let r = load.responses.of.iter().filter(w).find(|r| r.release == release).unwrap();
        let Bound::Met(thirds) = r.bound else { panic!("{r:?}") };
        thirds / 3
    };
    let (start, wake) = (bound(Release::Start), bound(Release::Wake));
    let dir = WorkDir::new(name).unwrap();
    let script = Script::to_exit().point("SELECTP").point("SLEEPJOB");
    let observation = run_timed(&toolchain, &compilation, &dir, name, script).unwrap_or_else(|e| panic!("{e}"));
    let at = |label: &str| -> Vec<u64> {
        observation
            .hits
            .iter()
            .filter(|h| h.label == label)
            .map(|h| h.cycle)
            .collect()
    };
    // Each activation ends at a sleep, the last at EXIT: `$tests::pass` ends the program.
    let (select, ends) = (at("SELECTP"), [at("SLEEPJOB"), at("EXIT")].concat());
    let (select, first) = (select[0], ends[0]);
    assert!(
        first - select <= start,
        "W's start took {} mct, over its bound of {start}",
        first - select
    );
    let early = harness::oracle::cycles(0.19);
    let wakes: Vec<u64> = ends.windows(2).map(|w| w[1] - w[0] - early).collect();
    assert_eq!(wakes.len(), 5, "{:?}", observation.hits);
    for took in wakes {
        assert!(took <= wake, "a wake of W took {took} mct, over its bound of {wake}");
    }
}

/// How late T5RUPT runs the T5 task while MAIN selects (docs/nassp.md section 3, Known costs):
/// t5_select_late.moon's DAP runs every 10 cs while MAIN selects between P1 and P2, with two
/// jobs asleep and two T3 tasks armed. T5DISP sets TIME5 again as it starts, so a run's gap from
/// the one before, less the 10 cs, is how late that T5RUPT was taken (give or take TIME5's 10 ms
/// tick). T5RUPT is above every other interrupt the AGC takes, so it waits for at most one
/// stretch with interrupts off: the longest of the job code's and of the other handlers' runs.
/// The load check's bound for DAP's response is the same wait, with DAP's run and T5RUPT's:
/// the program passes it.
#[test]
fn the_t5_task_waits_for_at_most_one_interrupts_off_stretch() {
    let Some(toolchain) = locate_toolchain() else { return };
    let name = "t5_select_late";
    let relative = "tests/programs/t5_select_late.moon";
    let source = std::fs::read_to_string(Path::new(REPO_ROOT).join(relative)).unwrap();
    let compilation = moonshot::compile_source(relative, &source, header_options(relative, &source));
    let responses = &compilation.load().expect("the load check ran").responses;
    let handler = responses.alarms.handler.expect("the handlers' runs have a bound");
    let bound = responses.blocking.max(handler).div_ceil(3);
    // The load check's bound for DAP's response, from its due tick to its run's end.
    let lir = compilation.lir().expect("lowered");
    let t5 = |r: &&compiler::analysis::load::Response| {
        r.root >= lir.jobs.len() && lir.tasks[r.root - lir.jobs.len()].timer == compiler::hir::Timer::T5
    };
    let dap = responses.of.iter().find(t5);
    let Some(compiler::analysis::load::Bound::Met(response)) = dap.map(|r| r.bound) else {
        panic!("DAP's response: {dap:?}")
    };
    let response = response.div_ceil(3);
    assert!(
        response <= harness::oracle::cycles(0.1),
        "DAP's response {response} mct, over its 10 cs"
    );
    let point = compilation
        .restart_points()
        .iter()
        .find(|point| point.name == "DAP.run.entry");
    let entry = point.expect("DAP's run has an entry").labels[0].clone();
    let dir = WorkDir::new(name).unwrap();
    let script = Script::to_exit().point(&entry).point("SELECTP");
    let observation = run_timed(&toolchain, &compilation, &dir, name, script).unwrap_or_else(|e| panic!("{e}"));
    assert!(observation.exit.is_some(), "never reached EXIT:\n{}", observation.transcript);
    let at = |label: &str| -> Vec<u64> {
        observation
            .hits
            .iter()
            .filter(|h| h.label == label)
            .map(|h| h.cycle)
            .collect()
    };
    let (runs, selects) = (at(&entry), at("SELECTP"));
    assert!(selects.len() >= 9, "{} selects", selects.len());
    let period = harness::oracle::cycles(0.1);
    let late: Vec<(u64, bool)> = runs
        .windows(2)
        .map(|w| {
            let select = selects.iter().any(|&s| w[0] < s && s < w[1]);
            ((w[1] - w[0]).saturating_sub(period), select)
        })
        .collect();
    let worst = late.iter().map(|l| l.0).max().expect("DAP ran twice");
    let worst_select = late.iter().filter(|l| l.1).map(|l| l.0).max().unwrap_or(0);
    eprintln!(
        "{} runs, {} selects: worst lateness {worst} mct, {worst_select} mct with a select between, against the longest stretch, {bound}",
        runs.len(),
        selects.len()
    );
    assert!(
        worst <= bound,
        "a T5 run {worst} mct late, over the longest interrupts-off stretch, {bound}: {late:?}"
    );
    assert!(
        worst <= response,
        "a T5 run {worst} mct late, over the load check's response {response}"
    );
}

/// examples/p66's test flown with the CoG off the thrust axis, 3 cm in Y and 2 cm in Z, and
/// moving with the fuel as the DPS burns: p66's GTS trim drives the gimbal toward where the thrust
/// passes through the CoG (about pitch -0.7 deg, roll -1.0 at touchdown). Trimmed, the thrust is
/// tilted about 1.4 deg from the attitude the DAP holds, which pushes the LM sideways (3.8 m/s
/// by touchdown left alone). So from 8 s the crew null that on the RHC, as in Luminary's P66
/// (`crew-nulls`, harness::world::World::crew): they lean the LM against the drift with the
/// stick's rate command, and it lands within the on-axis test's 1.2 m/s sideways (0.49 measured)
/// and its touchdown time and rate. Steering, the LM turns, so `turns` checks it has stopped only
/// until 8 s, and the jets fire for 17-34 s over the flight, by build. The trim bounds are wide:
/// they are read at the end of the flight, and the jets firing through the landing keep the trim
/// driving after touchdown.
#[test]
fn p66_trims_an_off_axis_cog() {
    let (relative, test_relative) = ("examples/p66.moon", "examples/p66.test.moon");
    let source = std::fs::read_to_string(Path::new(REPO_ROOT).join(relative)).unwrap();
    let mut test = std::fs::read_to_string(Path::new(REPO_ROOT).join(test_relative)).unwrap();
    for (from, to) in [
        (
            "pipa-scale 300 -200 500 ppm",
            "pipa-scale 300 -200 500 ppm, cog 0.03 -0.02 m, cog-shift -0.02 0.01 mm/kg, crew-nulls from 8s",
        ),
        (
            "turns 0 0 0 deg/s within 1.2 deg/s from 7.5s",
            "turns 0 0 0 deg/s within 1.2 deg/s from 7.5s to 8s",
        ),
        // Code layout moves jet-time (17.6 to 34.0 s measured, by build; reordering p66's `Mode`
        // alone took the verified build from 34.0 to 18.5 s, and its trim pitch from -0.05 to
        // -0.68 deg): the flight is chaotic.
        ("jet-time 5 .. 15 s", "jet-time 10 .. 40 s"),
        ("trim-pitch -0.3 .. 0.3 deg", "trim-pitch -1.1 .. -0.1 deg"),
        ("trim-roll -0.3 .. 0.3 deg", "trim-roll -1.7 .. -0.4 deg"),
        // Navigation's rate on the ground ends 0.09 to 0.13 m/s out in this flight, by build.
        ("if abs(fix.hdot) > 0.125m/s {", "if abs(fix.hdot) > 0.25m/s {"),
    ] {
        assert!(test.contains(from), "{test_relative} no longer says `{from}`");
        test = test.replacen(from, to, 1);
    }
    let options = moonshot::Options::default();
    if let Err(e) = common::check_split_program("p66_off_axis", relative, &source, Some((test_relative, &test)), options) {
        panic!("{e}");
    }
}

/// examples/p66's ROD out of propellant: with DRY_MASS raised to 7484 kg, ROD's mass, 7500 kg at
/// P66's start and some 4 kg less each pass, fails rodcomp's `requires` a few passes in, and the
/// `else` aborts to P71 with ALM_NO_FUEL: SAFE's SAFING holds the hover thrust and ends, and with
/// every job ended the run stops at EXIT. The flight is p66.test.moon's up to the ROD click that
/// enters P66, with its world and pad.
#[test]
fn p66_aborts_when_rods_mass_runs_out() {
    let (relative, test_relative) = ("examples/p66.moon", "examples/p66.test.moon");
    let source = std::fs::read_to_string(Path::new(REPO_ROOT).join(relative)).unwrap();
    let full = "const DRY_MASS: Mass        = 6_750.0kg;";
    assert!(source.contains(full), "{relative} no longer says `{full}`");
    let source = source.replacen(full, "const DRY_MASS: Mass        = 7_484.0kg;", 1);
    let flight = std::fs::read_to_string(Path::new(REPO_ROOT).join(test_relative)).unwrap();
    let mut test = String::from("// expect-alarm: 01410\n// max-time: 15s\n");
    for line in flight.lines() {
        let kept = [
            "// world:",
            "// pad:",
            "// input: 0cs ",
            "// input: 10cs ",
            "// input: 120cs ",
            "// input: 125cs ",
        ];
        if kept.iter().any(|k| line.starts_with(k)) {
            test.push_str(line);
            test.push('\n');
        }
    }
    test.push_str("\nstate test () {\n    goto main;\n}\n");
    let options = moonshot::Options::default();
    if let Err(e) = common::check_split_program("p66_dry", relative, &source, Some((test_relative, &test)), options) {
        panic!("{e}");
    }
}

/// P66's selects against its DAP, measured over examples/p66's whole flight in its test build:
/// P64's start, the handover to P66 and SAFE's at the end each run with interrupts off
/// (runtime/sched/select.agc, SELECTP to SELBACK), and the DAP's DAPREAD runs every 10 cs on
/// T5RUPT. Each select's run, and the lateness of a DAPREAD run with a select between it and the
/// last, must stay within the load check's longest interrupts-off stretch, and every DAPREAD run
/// within its response bound. examples/p66.moon quotes what it measures.
#[test]
fn p66_selects_hold_the_dap_at_most_one_stretch() {
    let Some(toolchain) = locate_toolchain() else { return };
    let name = "p66_select_dap";
    let (relative, test_relative) = ("examples/p66.moon", "examples/p66.test.moon");
    let source = std::fs::read_to_string(Path::new(REPO_ROOT).join(relative)).unwrap();
    let test = std::fs::read_to_string(Path::new(REPO_ROOT).join(test_relative)).unwrap();
    let plan = TestPlan::parse(&Path::new(REPO_ROOT).join(test_relative), &test).unwrap();
    let compilation = moonshot::compile_test_source(relative, &source, (test_relative, &test), moonshot::Options::default());
    let responses = &compilation.load().expect("the load check ran").responses;
    let bound = responses.blocking.div_ceil(3);
    let lir = compilation.lir().expect("lowered");
    let dap = responses
        .of
        .iter()
        .find(|r| r.root >= lir.jobs.len() && lir.tasks[r.root - lir.jobs.len()].timer == compiler::hir::Timer::T5);
    let Some(compiler::analysis::load::Bound::Met(response)) = dap.map(|r| r.bound) else {
        panic!("DAP's response: {dap:?}")
    };
    let response = response.div_ceil(3);
    let point = compilation
        .restart_points()
        .iter()
        .find(|point| point.name == "DAPREAD.run.entry");
    let entry = point.expect("DAPREAD's run has an entry").labels[0].clone();
    let dir = WorkDir::new(name).unwrap();
    let pad = compilation.pad_load(&plan.pad).unwrap();
    let script = plan
        .script()
        .expect("it runs")
        .loaded(pad)
        .point(&entry)
        .point("SELECTP")
        .point("SELBACK");
    let rope = toolchain
        .assemble(compilation.assembly().expect("it compiled"), &dir, name)
        .unwrap();
    let observation = YaAgc::new(toolchain.clone())
        .run(&rope, &script)
        .unwrap_or_else(|e| panic!("{e:#}"));
    plan.check_run(&observation).unwrap_or_else(|e| panic!("{e}"));
    let at = |label: &str| -> Vec<u64> {
        observation
            .hits
            .iter()
            .filter(|h| h.label == label)
            .map(|h| h.cycle)
            .collect()
    };
    let (runs, selects, backs) = (at(&entry), at("SELECTP"), at("SELBACK"));
    // P64's start, the handover to P66 and SAFE's at the end.
    assert_eq!(selects.len(), 3, "{selects:?}");
    assert_eq!(backs.len(), 3, "{backs:?}");
    let longest = selects.iter().zip(&backs).map(|(s, b)| b - s).max().unwrap();
    let period = harness::oracle::cycles(0.1);
    let late: Vec<(u64, bool)> = runs
        .windows(2)
        .map(|w| {
            let select = selects.iter().any(|&s| w[0] < s && s < w[1]);
            ((w[1] - w[0]).saturating_sub(period), select)
        })
        .collect();
    let worst = late.iter().map(|l| l.0).max().expect("DAP ran twice");
    let worst_select = late.iter().filter(|l| l.1).map(|l| l.0).max().unwrap_or(0);
    eprintln!(
        "{} DAP runs, {} selects, the longest {longest} mct: worst lateness {worst} mct, {worst_select} mct with a \
         select between; longest stretch {bound}, DAP's response {response} mct, of {period}",
        runs.len(),
        selects.len()
    );
    assert!(
        longest <= bound,
        "a select ran {longest} mct, over the longest stretch, {bound}"
    );
    assert!(
        worst_select <= bound,
        "a DAP run {worst_select} mct late across a select, over the longest stretch, {bound}"
    );
    assert!(
        worst <= response,
        "a DAP run {worst} mct late, over the load check's response {response}"
    );
}

/// DOWNRUPT over examples/p66's whole flight in its test build: yaAGC requests it every 20 ms
/// (1706 mct, from cycle 0), and a request still pending when the next comes merges with it, so
/// that period's word pair is never written and NASSP's telemetry sends the last one again. The
/// DAP is two T5 tasks, DAPREAD and DAPFIRE, 5 cs apart, each shorter than the period, so no
/// request waits past the next: the flight loses no pair. Only the fresh start, which runs under
/// INHINT for some 4300 mct (FRESHGO, runtime/sched/restart.agc), loses the first periods' (1
/// and 2). The load check's bound still says a pair can be lost, as it counts the longest stretch
/// with interrupts off anywhere; docs/nassp.md's gap 12 has the history.
#[test]
fn p66_downlist_loses_no_pair_in_flight() {
    use compiler::analysis::load::Bound;
    let Some(toolchain) = locate_toolchain() else { return };
    let name = "p66_downrupt";
    let (relative, test_relative) = ("examples/p66.moon", "examples/p66.test.moon");
    let source = std::fs::read_to_string(Path::new(REPO_ROOT).join(relative)).unwrap();
    let test = std::fs::read_to_string(Path::new(REPO_ROOT).join(test_relative)).unwrap();
    let plan = TestPlan::parse(&Path::new(REPO_ROOT).join(test_relative), &test).unwrap();
    let compilation = moonshot::compile_test_source(relative, &source, (test_relative, &test), moonshot::Options::default());
    let latency = &compilation.load().expect("the load check ran").responses.alarms.latency;
    let down = latency
        .iter()
        .find(|l| l.rupt == compiler::interface::Rupt::Down)
        .expect("DOWNRUPT's latency");
    let (Bound::Met(bound) | Bound::Over(bound)) = down.bound else {
        panic!("DOWNRUPT's latency: {down:?}")
    };
    let bound = bound.div_ceil(3);
    let dir = WorkDir::new(name).unwrap();
    let pad = compilation.pad_load(&plan.pad).unwrap();
    let script = plan.script().expect("it runs").loaded(pad).point("DODOWNTM");
    let rope = toolchain
        .assemble(compilation.assembly().expect("it compiled"), &dir, name)
        .unwrap();
    let observation = YaAgc::new(toolchain.clone())
        .run(&rope, &script)
        .unwrap_or_else(|e| panic!("{e:#}"));
    plan.check_run(&observation).unwrap_or_else(|e| panic!("{e}"));
    let period = harness::oracle::cycles(1.0) / 50;
    // Each DODOWNTM as its request's period and its latency.
    let runs: Vec<(u64, u64)> = observation
        .hits
        .iter()
        .filter(|h| h.label == "DODOWNTM")
        .map(|h| (h.cycle / period, h.cycle % period))
        .collect();
    let (first, last) = (runs[0].0, runs[runs.len() - 1].0);
    let lost: Vec<u64> = (first..=last).filter(|k| !runs.iter().any(|r| r.0 == *k)).collect();
    let mut sorted: Vec<u64> = runs.iter().map(|r| r.1).collect();
    sorted.sort_unstable();
    let worst = sorted[sorted.len() - 1];
    eprintln!(
        "{} DOWNRUPTs, {} periods lost: latency least {}, median {}, 99th percentile {}, worst {worst} mct; \
         the load check's bound {bound}, of {period}",
        runs.len(),
        lost.len(),
        sorted[0],
        sorted[sorted.len() / 2],
        sorted[sorted.len() * 99 / 100]
    );
    // The fresh start's INHINT is over by period 5 (100 ms); from then on, every request is
    // answered within its period.
    let start = 5;
    let flight: Vec<u64> = lost.iter().copied().filter(|&k| k >= start).collect();
    assert!(flight.is_empty(), "periods with no word pair in flight: {flight:?}");
    let late = runs.iter().filter(|r| r.0 >= start).map(|r| r.1).max().unwrap();
    assert!(
        late < period,
        "a DOWNRUPT {late} mct late in flight, over its period {period}"
    );
    assert!(
        worst <= bound,
        "a DOWNRUPT {worst} mct late, over the load check's bound {bound}"
    );
}

/// For code with no branches or calls (so `wrap`, which has no check) but the yield at entry, the LIR's static cost
/// (each instruction once, as the `--dump=lir` header gives it) is exactly how long it runs. This checks the ISA table's costs
/// against yaAGC: from `main`'s entry to `ENDOFJOB`, where its `done` goes, is `main`.
#[test]
fn straight_line_cost_matches_yaagc() {
    straight_line_cost(
        "straight_line_cost",
        "state main () {\n\
         \x20   var a: int = 5;\n\
         \x20   var b: int = wrap(a + 7);\n\
         \x20   b = wrap(b - a);\n\
         \x20   a = -b;\n\
         \x20   let c: int = wrap(a - 3);\n\
         \x20   a = wrap(c + b);\n\
         \x20   b = wrap(0 - a);\n\
         \x20   done;\n\
         }\n",
    );
}

/// The same for records: a literal, nested, written field by field; a whole record of an odd
/// number of words copied; and fields read and written in place.
#[test]
fn straight_line_record_cost_matches_yaagc() {
    straight_line_cost(
        "straight_line_record_cost",
        "type V = { x: int, y: dp<B14> };\n\
         type W = { v: V, n: int, u: V };\n\
         state main () {\n\
         \x20   var w = W { v: V { x: 1, y: 2 }, n: 3, u: V { x: 4, y: 5 } };\n\
         \x20   var c = w;\n\
         \x20   c.u.y = w.v.y;\n\
         \x20   c.v = w.u;\n\
         \x20   w.n = wrap(c.n + c.u.x);\n\
         \x20   done;\n\
         }\n",
    );
}

/// The same for `vec`s: a literal, arithmetic component by component, a `vec` times a number,
/// and components read and written in place.
#[test]
fn straight_line_vec_cost_matches_yaagc() {
    straight_line_cost(
        "straight_line_vec_cost",
        "state main () {\n\
         \x20   var v: vec<int> = [1, 2, 3];\n\
         \x20   let k: sp<B2> = 1.5;\n\
         \x20   var w = wrap(v - [4, 5, 6]);\n\
         \x20   w = -w;\n\
         \x20   w[1] = v[2];\n\
         \x20   let p: vec<dp<B16>> = w * k;\n\
         \x20   done;\n\
         }\n",
    );
}

/// The label `main`'s entry is at: where `MAIN`'s start state goes, the first thing the job runs.
fn main_entry(compilation: &moonshot::Compilation) -> String {
    let point = compilation.restart_points().iter().find(|point| point.name == "main.entry");
    point.expect("main has an entry").labels[0].clone()
}

fn straight_line_cost(name: &str, source: &str) {
    let Some(toolchain) = locate_toolchain() else { return };
    let compilation = moonshot::compile_source(&format!("{name}.moon"), source, moonshot::Options::default());
    let main = compilation
        .instance("main")
        .unwrap_or_else(|| panic!("{name}:\n{}", compilation.render_diagnostics()));
    // Less the yield's `TC CHANG1`: with no other job waiting, `CCS NEWJOB` skips it.
    let expected = u64::from(compiler::lir::cost(&main.items)) - 1;
    let entry = main_entry(&compilation);

    let dir = WorkDir::new(name).unwrap();
    let script = Script::for_seconds(0.1)
        .without_downrupt()
        .point(&entry)
        .point(agc::runtime::ENDOFJOB);
    let observation = run_timed(&toolchain, &compilation, &dir, name, script).unwrap_or_else(|e| panic!("{e}"));
    let measured = observation
        .code_cycles_between(&entry, agc::runtime::ENDOFJOB)
        .unwrap_or_else(|| panic!("didn't go from main's entry to ENDOFJOB:\n{}", observation.transcript));
    eprintln!("{name}: {measured} MCT from main's entry to ENDOFJOB");
    assert_eq!(measured, expected, "{}", compilation.dump(compiler::Stage::Lir).unwrap());
}

/// What each way of handling a failure costs, on the path that fits and the one that doesn't:
/// the table in docs/ir.md ("What checks cost"), measured on yaAGC. Each case is one statement, and
/// its cost is the run from its job's entry to `ENDOFJOB` less the same program without it. The job
/// is `OnError::Continue`, so a failing case includes `CHKFAIL` recording its first code.
///
/// The second table is checks range analysis proved can't fail, on ranged variables: each lowers
/// as the code without its check. It has its own setup, so the first table's runs don't change.
#[test]
fn check_costs_match_yaagc() {
    let Some(toolchain) = locate_toolchain() else { return };
    const SETUP: &str = "    var a: int = 5;\n    var b: int = 7;\n    var z: int = 0;\n    \
                         var big: int = 16000;\n    var k: int = 1000;\n    var x: dp<B14> = 5;\n    \
                         var y: dp<B14> = 10000;\n";
    // (name, the statement, MCT)
    const CASES: &[(&str, &str, u64)] = &[
        ("sp_wrap", "let r: int = wrap(a + b);", 4),
        ("sp_checked", "let r: int = a + b;", 7),
        ("sp_saturate", "let r: int = saturate(a + b);", 7),
        ("sp_checked_overflow", "let r: int = big + k;", 69),
        ("sp_saturate_overflow", "let r: int = saturate(big + k);", 18),
        ("dp_wrap", "let r: dp<B14> = wrap(x + x);", 39),
        ("dp_checked", "let r: dp<B14> = x + x;", 41),
        ("dp_checked_overflow", "let r: dp<B14> = y + y;", 106),
        ("dp_saturate_overflow", "let r: dp<B14> = saturate(y + y);", 55),
        // At `sp<B3>`, as `int`'s quotient of two `int`s always fits.
        ("div_checked", "let r: sp<B3> = (a / b) as sp<B3>;", 43),
        ("div_by_zero", "let r: int = (a / z) as int;", 71),
        ("div_saturate_by_zero", "let r: int = saturate((a / z) as int);", 20),
        ("div_quotient_too_large", "let r: sp<B1> = (big / b) as sp<B1>;", 120),
        ("narrow_checked", "let r: sp<B3> = a as sp<B3>;", 11),
        ("narrow_checked_lost", "let r: sp<B3> = big as sp<B3>;", 73),
        ("narrow_saturate_lost", "let r: sp<B3> = saturate(big as sp<B3>);", 22),
        ("clamp_inside", "let r: int = clamp(a, lo: z, hi: b);", 18),
        ("clamp_below", "let r: int = clamp(z, lo: a, hi: b);", 20),
        ("clamp_above", "let r: int = clamp(big, lo: a, hi: b);", 23),
        ("check_holds", "check(a < b, alarm: 0o4001);", 9),
        ("check_fails", "check(a > b, alarm: 0o4001);", 58),
        ("alarm", "alarm(0o4001);", 40),
    ];
    const TYPES: &str = "type Tiny = int in 0..7;\ntype Positive = int in 1..100;\ntype Few = dp<B14> in 0..100;\n";
    const RANGED: &str = "    var a: int = 5;\n    var b: int = 7;\n    var s: Tiny = 5;\n    \
                          var p: Positive = 7;\n    var f: Few = 5;\n";
    const PROVEN: &[(&str, &str, u64)] = &[
        ("sp_proven", "let r: int = s + s;", 6),
        ("dp_proven", "let r: dp<B14> = f + f;", 39),
        // The divisor may be zero, but the quotient fits.
        ("div_proven_quotient", "let r: int = (a / b) as int;", 30),
        ("div_proven", "let r: sp<B3> = (s / p) as sp<B3>;", 27),
        ("narrow_proven", "let r: sp<B3> = s as sp<B3>;", 8),
    ];
    // In a job of its own, so that a failed check goes on: measured from its start to its end.
    // Started 3 cs in, past T4RUPT's first run (RSTHW sets it 2-3 cs away), and 12 cs before its
    // next, and with DOWNRUPT off, so no interrupt but T3RUPT's lands in a case.
    let run = |name: &str, prelude: &str, setup: &str, body: &str| {
        let source = format!(
            "{prelude}job CHECKS (priority: 10, on_error: OnError::Continue) {{\n\
             state start () {{\n{setup}{body}    done;\n}}\n}}\n\
             state main () {{ goto wait(for: 3cs) then goto go; }}\n\
             state go () {{ $core::start(CHECKS); done; }}\n"
        );
        let compilation = moonshot::compile_source(&format!("{name}.moon"), &source, moonshot::Options::default());
        let dir = WorkDir::new(name).unwrap();
        let point = compilation
            .restart_points()
            .iter()
            .find(|point| point.name == "CHECKS.start.entry");
        let entry = point.expect("CHECKS has an entry").labels[0].clone();
        let script = Script::for_seconds(0.1)
            .without_downrupt()
            .point(&entry)
            .point(agc::runtime::ENDOFJOB);
        let observation = run_timed(&toolchain, &compilation, &dir, name, script).unwrap_or_else(|e| panic!("{e}"));
        observation
            .code_cycles_between(&entry, agc::runtime::ENDOFJOB)
            .unwrap_or_else(|| {
                panic!(
                    "{name} didn't go from CHECKS's entry to ENDOFJOB:\n{}",
                    observation.transcript
                )
            })
    };
    let mut wrong = Vec::new();
    for (table, prelude, setup, cases) in [("check_cost", "", SETUP, CASES), ("proven_cost", TYPES, RANGED, PROVEN)] {
        let baseline = run(&format!("{table}_baseline"), prelude, setup, "");
        for &(name, stmt, expected) in cases {
            let measured = run(&format!("{table}_{name}"), prelude, setup, &format!("    {stmt}\n")) - baseline;
            eprintln!("{name}: {measured} MCT");
            if measured != expected {
                wrong.push(format!("{name}: {measured} MCT, the table says {expected}"));
            }
        }
    }
    assert!(wrong.is_empty(), "{}", wrong.join("\n"));
}

/// Each undercount the timing checks must catch (proposal timing, 8): with the bounds wrong that
/// way, a program whose run takes the way fails where it's pinned, its first failure line counted
/// from its `--dump=lir`. A mutation that stops failing, or fails elsewhere, fails this test.
#[test]
fn each_undercount_fails_a_program_where_pinned() {
    use compiler::analysis::wcet::Mutation as Wcet;
    // Each with its program and the first line of its failure, which is the poisoned run's.
    // Under `MOONSHOT_SWEEP=full`, or where poisoning lays the frames out another way, the
    // unpoisoned run comes first, and fails as the fourth says, where that differs.
    let cases = [
        // `CAF; TS` ×2 (poison), `CAF; XCH; CAE; AD; TS; TC` 19, then `exit_with`'s
        // `EXTEND QXCH; CAE; XCH` 7 to its `TC EXIT`: two `CAE`s (`value` is read by reference).
        (
            Wcet::CaeCostsOne,
            "addition",
            "timing: piece main i0+6 (CHANG1 return) → $tests::exit_with i1+3 (EXIT call): measured 18 > static 16",
            Some("timing: piece main i0+2 (CHANG1 return) → $tests::exit_with i1+3 (EXIT call): measured 18 > static 16"),
        ),
        // Every loop's head is a mark, so its rounds are pieces each within its bound; only the
        // segment sums them. Its bound less the dispatch: 889 − 158, less 8 × 19, 69, 19, 5 × 19
        // and 33 for the rounds not counted.
        (
            Wcet::NoLoopMultiplier,
            "for_loop",
            "timing: segment job MAIN, state main, dispatched: measured 743 > static 391",
            Some("timing: segment job MAIN, state main, dispatched: measured 711 > static 359"),
        ),
        // `CAF; TS; TC` 5, `test`'s 16, `CAE; XCH; TC` 5 and `exit_with`'s 7: 33, less the subs'
        // 23.
        (
            Wcet::NoSubCode,
            "function_call",
            "timing: piece main i0+4 (CHANG1 return) → $tests::exit_with i2+3 (EXIT call): measured 29 > static 6",
            Some("timing: piece main i0+2 (CHANG1 return) → $tests::exit_with i2+3 (EXIT call): measured 25 > static 6"),
        ),
        // From TESTW5's `LIMIT` back, through TESTW6's `EXTEND MP k6; EXTEND BZF i0.l10`, which
        // falls through, to the `TC LIMIT` at `i0.l9`.
        (
            Wcet::NoFallThrough,
            "saturate_and_wrap",
            "timing: piece main i0.l7+3 (LIMIT return) → main i0.l9+1 (LIMIT call): measured 25 > static 24",
            None,
        ),
        // `saturate(a + b)`'s `TS` skips its `TCF` into the first `TC LIMIT`: a way the analysis
        // never took.
        (
            Wcet::NoTsSkip,
            "saturate_and_wrap",
            "timing: unknown piece main i0+80 (CHANG1 return) → main i0+94 (LIMIT call) (measured 29)",
            Some("timing: unknown piece main i0+2 (CHANG1 return) → main i0+16 (LIMIT call) (measured 29)"),
        ),
        // LOW yields at its loop's head to HIGH, which woke from its wait.
        (
            Wcet::FreeSwitch,
            "jobs_preempt",
            "timing: yield LOW.start i13.bb1+1 (CHANG1 call) → wait i16.bb1.checkpoint (start, INHINT, SLEEPJOB return): measured 173 > static 0",
            None,
        ),
        // The prelude's `MAIN.start`, which starts `main`: `INHINT`, then `OWNWORD`, `SAVE`,
        // `SWRETURN` and `OWNWORD` to `RELINT`, free; only its 9 of code is left of the stretch's
        // bound. Its pieces still count the calls, so only the stretch fails.
        (
            Wcet::FreeInhibitedCalls,
            "goto_states",
            "timing: stretch from MAIN.start i3.bb0.checkpoint (INHINT, CHANG1 return): measured 145 > static 9",
            None,
        ),
        // `OWNWORD`'s return mark on its inline row data: the job comes back past it, to the next
        // mark, a way the analysis never took that doesn't come in at a start.
        (
            Wcet::EarlyReturnMark(agc::runtime::Symbol::Ownword),
            "goto_states",
            "timing: unknown piece MAIN.start i3.bb0.checkpoint+1 (OWNWORD call) → MAIN.start i3.bb0.checkpoint+3 (SAVE call) \
             (measured 23)",
            None,
        ),
        // `main`'s first `TC CLOCKNOW`, which the interface says costs 7.
        (
            Wcet::Cheaper(agc::runtime::Symbol::Clocknow),
            "goto_waits",
            "timing: piece main i0+14 (CHANG1 return, CLOCKNOW call) → main i0+15 (CLOCKNOW return): measured 7 > static 6",
            Some("timing: piece main i0+2 (CHANG1 return, CLOCKNOW call) → main i0+3 (CLOCKNOW return): measured 7 > static 6"),
        ),
    ];
    let full = std::env::var("MOONSHOT_SWEEP").as_deref() == Ok("full");
    let mut wrong = Vec::new();
    for (mutation, file, poisoned, unpoisoned) in cases {
        let relative = format!("tests/programs/{file}.moon");
        let source = std::fs::read_to_string(Path::new(REPO_ROOT).join(&relative)).unwrap();
        let options = moonshot::Options {
            wcet_mutation: Some(mutation),
            ..moonshot::Options::default()
        };
        let poison_build = moonshot::compile_source(&relative, &source, moonshot::Options { poison: true, ..options });
        let unpoisoned_first = full || poison_build.frames() != moonshot::compile_source(&relative, &source, options).frames();
        let fails = if unpoisoned_first {
            unpoisoned.unwrap_or(poisoned)
        } else {
            poisoned
        };
        match common::check_program_with(&format!("undercount-{file}"), &relative, &source, options) {
            Ok(None) => return, // no yaAGC
            Ok(Some(_)) => wrong.push(format!("{relative} passed with {mutation:?}")),
            Err(e) => {
                let first = e.lines().next().unwrap_or("");
                if first != fails {
                    wrong.push(format!("{relative} with {mutation:?} failed another way: {first}"));
                }
            }
        }
    }
    assert!(wrong.is_empty(), "{}", wrong.join("\n"));
}

/// Assembles `c` in `dir` and runs `script` on a yaAGC of `toolchain`'s, timed: its marks are
/// checked against `c`'s bounds (proposal timing, 5.3), as every program run's are.
pub fn run_timed(
    toolchain: &Toolchain,
    c: &moonshot::Compilation,
    dir: &WorkDir,
    name: &str,
    script: Script,
) -> Result<Observation, String> {
    let assembly = c.assembly().ok_or_else(|| format!("{name}:\n{}", c.render_diagnostics()))?;
    let rope = toolchain.assemble(assembly, dir, name).map_err(|e| format!("{e:#}"))?;
    let script = moonshot::timing::marked(c, &rope, script)?;
    let observation = YaAgc::new(toolchain.clone())
        .run(&rope, &script)
        .map_err(|e| format!("{e:#}"))?;
    moonshot::timing::check(c, &observation).map_err(|e| format!("timing: {e}\n--- debugger\n{}", observation.transcript))?;
    Ok(observation)
}

/// One task run's CPU, measured on yaAGC: each run of a task that only counts, from T3RUPT to
/// its TASKOVER and from T3RUPT to the interrupt's RESUME (RSMGO), less the timers' increments.
/// About half of the first is the task's own restart protocol (SAVE, its end save, SWRETURN), and
/// TASKNEXT a fifth; after TASKOVER, the entry goes back on the list and SETT3 sets T3. A run that
/// took the entry off the list and walked it back on in its end save costs about 230 mct more.
#[test]
fn a_task_run_is_cheap() {
    const TO_TASKOVER: u64 = 315;
    const TO_RESUME: u64 = 540;
    let Some(toolchain) = locate_toolchain() else { return };
    let name = "task_run_cost";
    let source = "var count: int = 0;\n\
                  task TICK (every: 4cs) {\n\
                  \x20   sub run() {\n\
                  \x20       count = wrap(count + 1);\n\
                  \x20   }\n\
                  }\n\
                  state main () {\n\
                  \x20   $core::arm(TICK, at: $clock::now());\n\
                  \x20   goto wait(for: 30cs) then goto check;\n\
                  }\n\
                  state check () {\n\
                  \x20   $core::disarm(TICK);\n\
                  \x20   goto $tests::pass;\n\
                  }\n";
    let compilation = moonshot::compile_source(&format!("{name}.moon"), source, moonshot::Options::default());
    let dir = WorkDir::new(name).unwrap();
    let script = Script::for_seconds(0.5).point("T3RUPT").point("TASKOVER").point("RSMGO");
    let observation = run_timed(&toolchain, &compilation, &dir, name, script).unwrap_or_else(|e| panic!("{e}"));
    let code = |from: &harness::oracle::Hit, to: &harness::oracle::Hit| (to.cycle - from.cycle) - (to.timers - from.timers);
    let hits = &observation.hits;
    let runs: Vec<(u64, u64)> = hits
        .iter()
        .enumerate()
        .filter(|(_, hit)| hit.label == "T3RUPT")
        .filter_map(|(i, hit)| {
            let after = || hits[i + 1..].iter();
            let over = after().take_while(|h| h.label != "T3RUPT").find(|h| h.label == "TASKOVER")?;
            let resume = after().find(|h| h.label == "RSMGO")?;
            Some((code(hit, over), code(hit, resume)))
        })
        .collect();
    assert!(runs.len() >= 5, "{name}: {} runs of TICK in 30 cs", runs.len());
    for &(over, resume) in &runs {
        assert!(
            over <= TO_TASKOVER && resume <= TO_RESUME,
            "{name}: a run took {over} mct to TASKOVER (budget {TO_TASKOVER}) and {resume} to RESUME \
             (budget {TO_RESUME}); every run: {runs:?}"
        );
    }
}

/// `$rcs::fire`'s selection (docs/proposals/hardware.md 5.1), every word: `hardware_rcs.moon` fires
/// the 27 (yaw, pitch, roll) in order, Minus, None, Plus, and then turns the jets off. Each call
/// writes channel 5 and then channel 6, whole, and the words are the proposal's: yaw +P `00125`
/// and −P `00252` on channel 6; on channel 5 the U and V pairs, U = Q + R and V = R − Q.
#[test]
fn rcs_fires_the_selection_table() {
    let relative = "tests/programs/hardware_rcs.moon";
    let source = std::fs::read_to_string(Path::new(REPO_ROOT).join(relative)).unwrap();
    let Some(observation) = common::check_program("rcs_table", relative, &source).unwrap_or_else(|e| panic!("{e}")) else {
        return;
    };
    let ch6 = |yaw: i8| match yaw {
        1 => 0o125,
        -1 => 0o252,
        _ => 0,
    };
    let ch5 = |pitch: i8, roll: i8| {
        let (u, v) = (pitch + roll, roll - pitch);
        let u = match u.signum() {
            1 => 0o204,
            -1 => 0o110,
            _ => 0,
        };
        let v = match v.signum() {
            1 => 0o041,
            -1 => 0o022,
            _ => 0,
        };
        u | v
    };
    let mut want: Vec<(u16, u16)> = Vec::new();
    for yaw in [-1, 0, 1] {
        for pitch in [-1, 0, 1] {
            for roll in [-1, 0, 1] {
                want.push((5, ch5(pitch, roll)));
                want.push((6, ch6(yaw)));
            }
        }
    }
    want.extend([(5, 0), (6, 0)]);
    // The proposal's named words: pitch alone, roll alone, and pitch with roll.
    assert_eq!([ch5(1, 0), ch5(-1, 0), ch5(0, 1), ch5(0, -1)], [0o226, 0o151, 0o245, 0o132]);
    assert_eq!([ch5(1, 1), ch5(-1, -1), ch5(-1, 1), ch5(1, -1)], [0o204, 0o110, 0o041, 0o022]);
    let jets: Vec<(u16, u16)> = observation
        .io
        .iter()
        .filter(|w| w.channel == 5 || w.channel == 6)
        .map(|w| (w.channel, w.value))
        .collect();
    let fired = &jets[jets.len().saturating_sub(want.len())..];
    assert_eq!(fired, &want[..], "every write to channels 5 and 6: {jets:?}");
}

/// `$rcs::open` and `fire_axes` fire only the jets channel 32's valves leave (hardware_valves.moon),
/// by the world's own valve table: channel 5 loses each closed jet, and channel 6 each yaw couple
/// with a closed jet, so a yaw never pushes.
#[test]
fn rcs_fires_only_the_jets_the_valves_leave() {
    let relative = "tests/programs/hardware_valves.moon";
    let source = std::fs::read_to_string(Path::new(REPO_ROOT).join(relative)).unwrap();
    let Some(observation) = common::check_program("rcs_valves", relative, &source).unwrap_or_else(|e| panic!("{e}")) else {
        return;
    };
    let couples = [0o005, 0o120, 0o012, 0o240];
    let mut want: Vec<(u16, u16)> = Vec::new();
    for channel32 in [
        0o77777, 0o77776, 0o77775, 0o77773, 0o77767, 0o77757, 0o77737, 0o77677, 0o77577, 0o77736, 0o77400,
    ] {
        let closed = harness::world::closed_jets(channel32);
        let (closed5, closed6) = (closed & 0o377, closed >> 8);
        for (ch5, ch6) in [(0o245, 0o125), (0o132, 0o252)] {
            let kept6 = couples
                .iter()
                .filter(|&&c| c & ch6 == c && c & closed6 == 0)
                .fold(0, |w, c| w | c);
            want.push((5, ch5 & !closed5));
            want.push((6, kept6));
        }
    }
    want.extend([(5, 0), (6, 0)]);
    // Valve 1 alone closes A4D (channel 5 bit 2) and A4R, which takes +P's B2L-A4R couple.
    assert_eq!(want[4..6], [(5, 0o245 & !0o002), (6, 0o005)]);
    let jets: Vec<(u16, u16)> = observation
        .io
        .iter()
        .filter(|w| w.channel == 5 || w.channel == 6)
        .map(|w| (w.channel, w.value))
        .collect();
    let fired = &jets[jets.len().saturating_sub(want.len())..];
    assert_eq!(fired, &want[..], "every write to channels 5 and 6: {jets:?}");
}

/// A restart turns the jets off, and nothing but a state's `fire` turns them on again
/// (restart/jets.moon): a GOJAM at points across the wait between its two fires clears channels 5
/// and 6, and the next write of a jet is `last`'s own, from its SETJETS, after the wait: the wait
/// resumes, and `start`'s roll jets stay off. Then `finish` turns them off.
#[test]
fn a_restart_turns_the_jets_off() {
    let Some(toolchain) = locate_toolchain() else { return };
    let name = "jets_restart";
    let relative = "tests/programs/restart/jets.moon";
    let source = std::fs::read_to_string(Path::new(REPO_ROOT).join(relative)).unwrap();
    let compilation = moonshot::compile_source(relative, &source, header_options(relative, &source));
    let dir = WorkDir::new(name).unwrap();
    let script = Script::to_exit().point("SETJETS");
    let setjets = |o: &Observation| -> Vec<u64> {
        o.hits
            .iter()
            .filter(|hit| hit.label == "SETJETS")
            .map(|hit| hit.cycle)
            .collect()
    };
    let clean = run_timed(&toolchain, &compilation, &dir, name, script.clone()).unwrap_or_else(|e| panic!("{e}"));
    let [first, second, _] = setjets(&clean)[..] else {
        panic!("SETJETS ran {:?}", setjets(&clean))
    };
    let jets = |o: &Observation, from: u64| -> Vec<(u64, u16, u16)> {
        o.io.iter()
            .filter(|w| w.cycle >= from && (w.channel == 5 || w.channel == 6))
            .map(|w| (w.cycle, w.channel, w.value))
            .collect()
    };
    for i in 1..=4 {
        let at = first + 50 + (second - first - 100) * i / 5;
        let o = run_timed(
            &toolchain,
            &compilation,
            &dir,
            name,
            script.clone().at(When::Cycle(at), Action::Gojam),
        )
        .unwrap_or_else(|e| panic!("{e}"));
        assert!(o.exit.is_some(), "GOJAM at {at}: never reached EXIT:\n{}", o.transcript);
        let [restart] = o.restarts[..] else {
            panic!("GOJAM at {at}: restarts {:?}", o.restarts)
        };
        // GOJAM clears the channels as it comes, a cycle or two before yaAGC logs the restart.
        let after = jets(&o, at);
        let hits: Vec<u64> = setjets(&o).into_iter().filter(|&c| c > restart.cycle).collect();
        let [fired, _off] = hits[..] else {
            panic!("GOJAM at {at}: SETJETS after it {hits:?}")
        };
        let (cleared, rest): (Vec<_>, Vec<_>) = after.iter().partition(|(cycle, _, _)| *cycle < fired);
        let cleared: BTreeSet<(u16, u16)> = cleared.iter().map(|&(_, ch, v)| (ch, v)).collect();
        assert_eq!(
            cleared,
            BTreeSet::from([(5, 0), (6, 0)]),
            "GOJAM at {at}: before `last` fired: {after:?}"
        );
        let rest: Vec<(u16, u16)> = rest.iter().map(|&(_, ch, v)| (ch, v)).collect();
        assert_eq!(
            rest,
            [(5, 0o226), (6, 0o125), (5, 0), (6, 0)],
            "GOJAM at {at}: `last`'s fire: {after:?}"
        );
    }
}

/// `sin` and `cos` on yaAGC, at every 1/128 revolution and at the ends of `SPSIN`'s argument and
/// either side of a quarter turn, against `f64`'s: within [`TRIG_LSBS`] of the rounded value, in a
/// task as in a job. A failed angle fails the run with its index as the code.
#[test]
fn sin_and_cos_match_known_angles() {
    let lsb = 2f64.powi(-15);
    let tol = f64::from(TRIG_LSBS) / 16384.0;
    let mut angles: Vec<f64> = (-63..=63).map(|k| f64::from(k) / 128.0).collect();
    angles.extend([
        0.5 - lsb,
        -0.5 + lsb,
        0.25 - lsb,
        0.25 + lsb,
        -0.25 - lsb,
        -0.25 + lsb,
        lsb,
        -lsb,
    ]);
    let mut checks = String::new();
    let mut n = 0;
    // One state for every 8 angles: a state's code goes in one bank.
    let mut chunks = Vec::new();
    let mut check = |checks: &mut String, f: &str, rev: f64, exact: f64| {
        let want = (exact * 16384.0).round().clamp(-16383.0, 16383.0) / 16384.0;
        n += 1;
        checks.push_str(&format!(
            "        if abs({f}({rev}rev) - {want}) > {tol} {{ goto $tests::fail(code: {n}); }}\n"
        ));
    };
    for (i, &rev) in angles.iter().enumerate() {
        if i > 0 && i % 8 == 0 {
            chunks.push(std::mem::take(&mut checks));
        }
        let turn = rev * std::f64::consts::TAU;
        check(&mut checks, "sin", rev, turn.sin());
        check(&mut checks, "cos", rev, turn.cos());
    }
    chunks.push(checks);
    let mut states = String::new();
    for (i, chunk) in chunks.iter().enumerate() {
        let next = if i + 1 == chunks.len() {
            "$tests::pass".to_string()
        } else {
            format!("grid{}", i + 1)
        };
        states.push_str(&format!("state grid{i}() {{\n{chunk}        goto {next};\n}}\n"));
    }
    let source = format!(
        "// `sin` and `cos` at {} angles, generated by sin_and_cos_match_known_angles.\n\
         var tasks: sp<B0> = 0.0; // CHECK's\n\
         task CHECK {{\n    sub run() {{\n        tasks = cos(-0.375rev);\n    }}\n}}\n\
         state main() {{\n    $task::schedule_at(which: CHECK, time: $clock::now() + 1cs);\n    goto wait(for: 3cs) then goto in_a_task;\n}}\n\
         state in_a_task() {{\n        if abs(tasks + 0.70709228515625) > {tol} {{ goto $tests::fail(code: 999); }}\n        goto grid0;\n}}\n{states}",
        angles.len()
    );
    let relative = "tests/generated/trig.moon";
    if let Err(e) = common::check_program("trig", relative, &source) {
        panic!("{e}\n{source}");
    }
}

/// How far `SPSIN` and `SPCOS` may be from the rounded sine and cosine, in units of `sp<B0>`.
const TRIG_LSBS: u32 = 2;

/// `$att`'s three subs against hardware.md 5.3's formulas, at a grid of CDU angles: `gimbal_to_body`
/// in a job and a task, `to_body` on a small CDU difference, and `smnb`, whose rows are also unit
/// and perpendicular, and which is the identity at (0, 0, 0). Within 3 units of `sp<B0>`'s last bit of the exact
/// elements, 2 of an angle's for `to_body` and 8 for `smnb`'s, from the `sp` sines' 2 (TRIG_LSBS)
/// and the products' rounding.
#[test]
fn att_matches_the_formulas() {
    let rev = 2f64.powi(-15);
    // Outer, inner and middle gimbal angles, in units of 2^-15 rev: zero, the ends, the middle
    // gimbal near its lock at a quarter turn, and a spread between.
    let mut cdus: Vec<[i32; 3]> = vec![
        [0, 0, 0],
        [4096, 2048, -1024],
        [16383, -16383, 7000],
        [-16383, 16383, -7000],
        [-8192, 8192, 8000],
        [12288, -4096, -8000],
    ];
    let mut seed: u32 = 12345;
    for _ in 0..2 {
        let mut angle = || {
            seed = seed.wrapping_mul(1_103_515_245).wrapping_add(12345);
            i32::try_from((seed >> 8) % 32767).unwrap() - 16383
        };
        cdus.push([angle(), angle(), angle()]);
    }
    let gp_tol = 3.0 / 16384.0;
    let body_tol = 2.0 * rev;
    let nb_tol = 8.0 / 16384.0;
    let mut code = 0;
    // The wanted value at the type's own bits (B0: 14, a B-1 angle: 15, a `dp<B1>` 27 and a `dp<B2>`
    // 26), and the tolerance, which is a whole number of them.
    let mut fail = |checks: &mut String, got: &str, want: f64, tol: f64, bits: u32, max: i64| {
        code += 1;
        let unit = if bits == 15 { "rev" } else { "" };
        let (want, tol) = (exact(want, bits, max), exact(tol, bits, max));
        checks.push_str(&format!(
            "    if abs({got} - {want}{unit}) > {tol}{unit} {{ goto $tests::fail(code: {code}); }}\n"
        ));
    };
    let count = cdus.len();
    let mut states = String::new();
    let mut gp_in_task = String::new();
    for (i, &[x, y, z]) in cdus.iter().enumerate() {
        let turn = |k: i32| f64::from(k) * rev * std::f64::consts::TAU;
        let (sx, cx, sy, cy, sz, cz) = (
            turn(x).sin(),
            turn(x).cos(),
            turn(y).sin(),
            turn(y).cos(),
            turn(z).sin(),
            turn(z).cos(),
        );
        let gp = [("m11", sz), ("m21", cz * cx), ("m31", -cz * sx), ("m22", sx), ("m32", cx)];
        // A small difference, as a DAP cycle's error is.
        let d = [x / 64, y / 64, z / 64].map(|k| f64::from(k) * rev);
        let body = [
            ("p", d[0] + sz * d[1]),
            ("q", cz * cx * d[1] + sx * d[2]),
            ("r", -cz * sx * d[1] + cx * d[2]),
        ];
        let nb = [
            [cy * cz, sz, -sy * cz],
            [sx * sy - cx * sz * cy, cx * cz, cx * sz * sy + sx * cy],
            [sx * sz * cy + cx * sy, -sx * cz, cx * cy - sx * sz * sy],
        ];
        let cdus = format!(
            "Cdus {{ x: {}rev, y: {}rev, z: {}rev }}",
            f64::from(x) * rev,
            f64::from(y) * rev,
            f64::from(z) * rev
        );
        let mut checks = String::new();
        for (field, want) in gp {
            fail(&mut checks, &format!("g.{field}"), want, gp_tol, 14, 16383);
        }
        for (field, want) in body {
            fail(&mut checks, &format!("b.{field}"), want, body_tol, 15, 16383);
        }
        states.push_str(&format!(
            "state gp{i}() {{\n    let g = $att::gimbal_to_body(cdus: {cdus});\n    \
             let b = $att::to_body(m: g, d: Cdus {{ x: {}rev, y: {}rev, z: {}rev }});\n{checks}    goto nb{i};\n}}\n",
            d[0], d[1], d[2]
        ));
        let mut checks = String::new();
        for (r, row) in nb.iter().enumerate() {
            for (c, &want) in row.iter().enumerate() {
                fail(&mut checks, &format!("m[{r}][{c}]"), want, nb_tol, 27, (1 << 28) - 1);
            }
        }
        let rows = checks.len();
        for (a, b, want) in [(0, 0, 1.0), (1, 1, 1.0), (2, 2, 1.0), (0, 1, 0.0), (1, 2, 0.0), (0, 2, 0.0)] {
            fail(
                &mut checks,
                &format!("dot(m[{a}], m[{b}])"),
                want,
                2.0 * nb_tol,
                26,
                (1 << 28) - 1,
            );
        }
        let next = if i + 1 == count {
            "in_a_task".to_string()
        } else {
            format!("gp{}", i + 1)
        };
        // The elements in one state and the rows' dots in the next, each in a bank.
        let (elements, dots) = checks.split_at(rows);
        states.push_str(&format!(
            "state nb{i}() {{\n    let m = $att::smnb(cdus: {cdus});\n{elements}    goto rot{i};\n}}\n"
        ));
        states.push_str(&format!(
            "state rot{i}() {{\n    let m = $att::smnb(cdus: {cdus});\n{dots}    goto {next};\n}}\n"
        ));
        if i == 1 {
            gp_in_task = format!("        m21 = $att::gimbal_to_body(cdus: {cdus}).m21;\n");
        }
    }
    // cdus[1]'s m21, cos z cos x, in a task, which calls SPSIN without INHINT.
    let m21 = (f64::from(-1024) * rev * std::f64::consts::TAU).cos() * (f64::from(4096) * rev * std::f64::consts::TAU).cos();
    let (m21, gp_tol) = (exact(m21, 14, 16383), exact(gp_tol, 14, 16383));
    let source = format!(
        "// `$att` at {count} CDU angles, generated by att_matches_the_formulas.\n\
         type Cdus = $imu::Cdus;\n\
         var m21: sp<B0> = 0.0; // CHECK's\n\
         task CHECK {{\n    sub run() {{\n{gp_in_task}    }}\n}}\n\
         state main() {{\n    $task::schedule_at(which: CHECK, time: $clock::now() + 1cs);\n    goto gp0;\n}}\n\
         state in_a_task() {{\n    if abs(m21 - {m21}) > {gp_tol} {{ goto $tests::fail(code: 999); }}\n    goto $tests::pass;\n}}\n{states}"
    );
    if let Err(e) = common::check_program("att", "tests/generated/att.moon", &source) {
        panic!("{e}\n{source}");
    }
}

/// `value` rounded to a multiple of 2^-bits and clamped to `max` such multiples each way, written
/// out exactly, as a literal the compiler takes with no `~`.
fn exact(value: f64, bits: u32, max: i64) -> String {
    #[allow(clippy::cast_possible_truncation)]
    let k = ((value * 2f64.powi(i32::try_from(bits).unwrap())).round() as i64).clamp(-max, max);
    let digits = u128::from(k.unsigned_abs()) * 5u128.pow(bits);
    let text = format!("{digits:0>width$}", width = bits as usize + 1);
    let (whole, fraction) = text.split_at(text.len() - bits as usize);
    let fraction = fraction.trim_end_matches('0');
    let sign = if k < 0 { "-" } else { "" };
    if fraction.is_empty() {
        format!("{sign}{whole}.0")
    } else {
        format!("{sign}{whole}.{fraction}")
    }
}

/// Poison goes at each frame's entry (memory.md 5), so a sub that reads a local before writing it
/// reads poison, not what the call before it left in the words it shares. In
/// overlay_sibling_frames, `second`'s frame takes `first`'s words; under
/// [`ReadBeforeWrite`](compiler::lower::Mutation::ReadBeforeWrite) it reads `b` before writing it.
/// The overlay verifier refuses that; unpoisoned, `b` reads `first`'s `a`, the same 5, and the run
/// passes; poisoned, laid out as the flight build is, it reads poison and fails.
#[test]
fn a_frame_read_before_it_is_written_reads_poison() {
    let relative = "tests/programs/overlay_sibling_frames.moon";
    let path = Path::new(REPO_ROOT).join(relative);
    let source = std::fs::read_to_string(&path).unwrap();
    let build = |poison| {
        let options = moonshot::Options {
            lower_mutation: Some(compiler::lower::Mutation::ReadBeforeWrite("second")),
            poison,
            ..moonshot::Options::default()
        };
        moonshot::compile_source(relative, &source, options)
    };
    let (flight, poisoned) = (build(false), build(true));
    assert!(
        !flight.overlay_errors().is_empty(),
        "the overlay verifier let the read through"
    );
    assert_eq!(poisoned.frames(), flight.frames(), "poison laid the overlay out another way");
    let Some(toolchain) = locate_toolchain() else { return };
    let plan = TestPlan::parse(&path, &source).unwrap();
    let dir = WorkDir::new("read-before-write").unwrap();
    let run = |c: &moonshot::Compilation, name: &str| {
        run_timed(&toolchain, c, &dir, name, plan.script().unwrap()).and_then(|o| plan.check_run(&o))
    };
    run(&flight, "unpoisoned").unwrap_or_else(|e| panic!("unpoisoned, it should read `first`'s 5: {e}"));
    let failed = run(&poisoned, "poisoned").expect_err("poisoned, it read something other than poison");
    assert!(failed.contains("ASSRTVAL"), "it failed another way: {failed}");
}

/// A program's downlist block (semantics 8.4) puts its words in the LM descent list's slots:
/// tests/programs/downlist_words.moon's r in RN's three pairs, and t, which FLIP writes A then B
/// every 5 cs, in TTF8's one. Every pair TTF8 sends is a value t had, never half of one: a store
/// is a save's, under INHINT, so DOWNRUPT can't land between its two words. Each slot's address
/// is its pair's +1, in unswitched erasable, where downlink.agc's DNDATA reads it.
#[test]
fn the_downlist_sends_a_program_s_words() {
    let Some(oracle) = common::oracle() else { return };
    let relative = "tests/programs/downlist_words.moon";
    let path = Path::new(REPO_ROOT).join(relative);
    let source = std::fs::read_to_string(&path).unwrap();
    let plan = TestPlan::parse(&path, &source).unwrap();
    let compilation = moonshot::compile_source(relative, &source, moonshot::Options::default());
    let assembly = compilation.assembly().expect("downlist_words compiles");
    let dir = WorkDir::new("downlist-words").unwrap();
    let rope = oracle.toolchain.assemble(assembly, &dir, "downlist-words").unwrap();
    let address = |symbol: &str| rope.address(symbol).unwrap_or_else(|| panic!("no {symbol}"));
    let rn = address("DNS050");
    assert!(rn > 1 && rn < 0o1400, "RN's pair at {:o}", rn - 1);
    assert_eq!([address("DNS051"), address("DNS052")], [rn + 2, rn + 4]);
    assert_eq!(address("DNS053"), 0, "VN, which the program leaves empty");
    // The DAP's slots: 33 and 32 as pairs in erasable, 31 and 57 through stubs in bank 03.
    assert_eq!(address("DNS033"), address("GV0003") + 1, "CDUXD, CDUYD: cdus");
    assert!(address("DNS032") < 0o1400, "OMEGAR's pair");
    assert_eq!(address("DNS031"), address("DNW031") + 1, "OMEGAP, OMEGAQ: a stub");
    assert_eq!(address("DNS057"), address("DNW057") + 1, "OMEGAQD: a stub");
    assert_eq!(address("DNS034"), 0, "CDUZD, which the program leaves empty");
    let script = plan.script().unwrap().point("DODOWNTM").point("NOQRSM");
    let observation = oracle.run(&rope, &script).unwrap();
    let pairs = harness::downlist::pairs(&observation);
    let lists = harness::downlist::lists(&pairs);
    assert!(lists.len() >= 9, "{} lists", lists.len());
    // A stub's run is no longer than the channels': DOWNRUPT's cost holds, with the lead-in
    // and resume runtime.rs's downlist test allows.
    let longest = observation
        .hits
        .windows(2)
        .filter(|w| w[0].label == "DODOWNTM" && w[1].label == "NOQRSM")
        .map(|w| (w[1].cycle - w[0].cycle) - (w[1].timers - w[0].timers))
        .max()
        .unwrap();
    eprintln!("DODOWNTM to NOQRSM: at most {longest} MCT");
    let cost = compiler::interface::interface()
        .handler(compiler::interface::Rupt::Down)
        .cost
        .base
        .get();
    assert!(longest + 43 <= cost, "DOWNRUPT took {longest} MCT, more than {cost} less 43");
    // A, B and 1 m in dp<B24, m>: their words, ones' complement.
    let (a, b) = ([3, 5], [0o77770, 0o77766]);
    let mut seen = BTreeSet::new();
    for list in &lists[1..] {
        assert_eq!(list.len(), harness::downlist::SLOTS);
        assert_eq!([list[50].words, list[51].words, list[52].words], [a, b, [0, 16]], "RN");
        assert_eq!(list[53].words, [0, 0], "VN");
        assert_eq!(list[31].words, [3_101, 3_102], "OMEGAP, OMEGAQ");
        assert_eq!(list[32].words[0], 3_201, "OMEGAR");
        assert_eq!(list[33].words, [3_301, 3_302], "CDUXD, CDUYD");
        assert_eq!(list[34].words, [0, 0], "CDUZD");
        assert_eq!(list[57].words, [0, 5_702], "OMEGAQD");
        for slot in 31..=34 {
            assert_eq!(list[slot + 50].words, list[slot].words, "slot {} repeats {slot}", slot + 50);
        }
        let t = list[20].words;
        assert!(t == a || t == b, "TTF8 sent {t:?}, neither A nor B");
        seen.insert(t);
    }
    assert_eq!(seen.len(), 2, "TTF8 sent only {seen:?}");
}
