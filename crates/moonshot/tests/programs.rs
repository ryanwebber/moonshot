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

use std::{collections::BTreeSet, path::Path};

use common::{REPO_ROOT, locate_toolchain};
use harness::{Oracle, Script, TestPlan, WorkDir, YaAgc, plan::Expectation};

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

/// Checks `tests/programs/restart/<name>.moon`, a program about restarts: build.rs generates one
/// test per program there that calls this.
fn run_restart_program(name: &str) {
    check_program_in("tests/programs/restart", name, &format!("restart_{name}"));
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

/// Checks `examples/<name>.moon`, which build.rs generates one test per example to call. An
/// example is a program test with more asked of it: it must run to the result its header
/// expects, compile with no warnings, and if it quotes its build report (an indented comment
/// block that starts `//     Checks remaining:`), the quote must be what the compiler reports.
fn run_example(name: &str) {
    let relative = format!("examples/{name}.moon");
    let path = Path::new(REPO_ROOT).join(&relative);
    let source = std::fs::read_to_string(&path).unwrap_or_else(|e| panic!("{relative}: {e}"));
    let plan = TestPlan::parse(&path, &source).unwrap_or_else(|e| panic!("{relative}: {e}"));
    assert!(
        matches!(plan.expectation, Expectation::Values(_)),
        "{relative}: an example must run to a result its header gives with `// expect:` lines"
    );
    let options = moonshot::Options {
        on_error: plan.on_error,
        ..Default::default()
    };
    let compilation = moonshot::compile_source(&relative, &source, options);
    assert!(
        compilation.diagnostics().is_empty(),
        "{relative}: an example must compile with no errors or warnings:\n{}",
        compilation.render_diagnostics()
    );
    if let Some(quoted) = quoted_report(&source) {
        let report = compilation.report().expect("it compiled").text();
        assert_eq!(quoted, report, "{relative}: the build report it quotes is out of date");
    }
    match common::check_program(name, &relative, &source) {
        Ok(observation) => record_cycles(&format!("example_{name}"), observation.and_then(|o| o.exit)),
        Err(e) => panic!("{e}"),
    }
}

/// The build report an example quotes: the comment lines indented by four more spaces, from the
/// one that starts `Checks remaining:` on, with the comment marks taken off.
fn quoted_report(source: &str) -> Option<String> {
    const INDENT: &str = "//     ";
    let mut lines = source
        .lines()
        .skip_while(|line| !line.starts_with("//     Checks remaining:"))
        .peekable();
    lines.peek()?;
    Some(
        lines
            .map_while(|line| line.strip_prefix(INDENT))
            .map(|line| format!("{line}\n"))
            .collect(),
    )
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
/// After `EXIT` the AGC idles: it keeps tickling the night watchman, and nothing restarts it. The
/// run watches `SYSEXIT`, which goes to `EXIT` once; a breakpoint on `EXIT` would stop every time
/// round its loop.
#[test]
fn exit_idles_without_restarting() {
    let Some(toolchain) = locate_toolchain() else { return };
    let name = "exit_idles";
    let compilation = moonshot::compile_source(
        "exit_idles.moon",
        "state main () [] { done; }\n",
        moonshot::Options::default(),
    );
    let assembly = compilation.assembly().expect("it compiles");
    let dir = WorkDir::new(name).unwrap();
    let seconds = 0.2;
    let observation = toolchain
        .assemble(assembly, &dir, name)
        .and_then(|rope| YaAgc::new(toolchain.clone()).run(&rope, &Script::for_seconds(seconds).point(agc::runtime::SYSDONE)))
        .unwrap_or_else(|e| panic!("{e:#}"));
    assert!(
        observation.hits.iter().any(|hit| hit.label == agc::runtime::SYSDONE),
        "never reached SYSEXIT:\n{}",
        observation.transcript
    );
    assert_eq!(observation.restarts, [], "restarted after EXIT:\n{}", observation.transcript);
    assert!(observation.cycles >= harness::oracle::cycles(seconds));
}

/// For code with no branches or calls (so `wrap`, which has no check), the LIR's static cost
/// (each instruction once, as the `--dump=lir` header gives it) is exactly how long it runs. This checks the ISA table's costs
/// against yaAGC: from `SYSMAIN` to `SYSDONE` is the start code's `TC` into `main`, then `main`.
#[test]
fn straight_line_cost_matches_yaagc() {
    straight_line_cost(
        "straight_line_cost",
        "state main () [] {\n\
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
         state main () [] {\n\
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
        "state main () [] {\n\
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

fn straight_line_cost(name: &str, source: &str) {
    let Some(toolchain) = locate_toolchain() else { return };
    let compilation = moonshot::compile_source(&format!("{name}.moon"), source, moonshot::Options::default());
    let lir = compilation
        .lir()
        .unwrap_or_else(|| panic!("{name}:\n{}", compilation.render_diagnostics()));
    let expected = u64::from(agc::Op::Tcf.cost() + compiler::lir::cost(&lir.instances[lir.main].items));

    let assembly = compilation.assembly().expect("it compiles");
    let dir = WorkDir::new(name).unwrap();
    let script = Script::for_seconds(0.1)
        .point(agc::runtime::SYSMAIN)
        .point(agc::runtime::SYSDONE);
    let observation = toolchain
        .assemble(assembly, &dir, name)
        .and_then(|rope| YaAgc::new(toolchain.clone()).run(&rope, &script))
        .unwrap_or_else(|e| panic!("{e:#}"));
    let measured = observation
        .code_cycles_between(agc::runtime::SYSMAIN, agc::runtime::SYSDONE)
        .unwrap_or_else(|| panic!("didn't go from SYSMAIN to SYSDONE:\n{}", observation.transcript));
    eprintln!("{name}: {measured} MCT from SYSMAIN to SYSDONE");
    assert_eq!(measured, expected, "{}", compilation.dump(compiler::Stage::Lir).unwrap());
}

/// What each way of handling a failure costs, on the path that fits and the one that doesn't:
/// the table in docs/ir.md ("What checks cost"), measured on yaAGC. Each case is one statement, and
/// its cost is the run from `SYSMAIN` to `SYSDONE` less the same program without it. A failing
/// case runs under `continue`, so it includes `CHKFAIL` recording its first code.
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
        ("sp_wrap", "let r: int = wrap(a + b);", 8),
        ("sp_checked", "let r: int = a + b;", 7),
        ("sp_saturate", "let r: int = saturate(a + b);", 7),
        ("sp_checked_overflow", "let r: int = big + k;", 63),
        ("sp_saturate_overflow", "let r: int = saturate(big + k);", 18),
        ("dp_wrap", "let r: dp<B14> = wrap(x + x);", 39),
        ("dp_checked", "let r: dp<B14> = x + x;", 41),
        ("dp_checked_overflow", "let r: dp<B14> = y + y;", 99),
        ("dp_saturate_overflow", "let r: dp<B14> = saturate(y + y);", 54),
        // At `sp<B3>`, as `int`'s quotient of two `int`s always fits.
        ("div_checked", "let r: sp<B3> = (a / b) as sp<B3>;", 43),
        ("div_by_zero", "let r: int = (a / z) as int;", 65),
        ("div_saturate_by_zero", "let r: int = saturate((a / z) as int);", 20),
        ("div_quotient_too_large", "let r: sp<B1> = (big / b) as sp<B1>;", 114),
        ("narrow_checked", "let r: sp<B3> = a as sp<B3>;", 11),
        ("narrow_checked_lost", "let r: sp<B3> = big as sp<B3>;", 66),
        ("narrow_saturate_lost", "let r: sp<B3> = saturate(big as sp<B3>);", 21),
        ("clamp_inside", "let r: int = clamp(a, lo: z, hi: b);", 18),
        ("clamp_below", "let r: int = clamp(z, lo: a, hi: b);", 19),
        ("clamp_above", "let r: int = clamp(big, lo: a, hi: b);", 22),
        ("check_holds", "check(a < b, alarm: 0o4001);", 8),
        ("check_fails", "check(a > b, alarm: 0o4001);", 52),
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
    let options = moonshot::Options {
        on_error: moonshot::OnError::Continue,
        ..Default::default()
    };
    let run = |name: &str, prelude: &str, setup: &str, body: &str| {
        let source = format!("{prelude}state main () [] {{\n{setup}{body}    done;\n}}\n");
        let compilation = moonshot::compile_source(&format!("{name}.moon"), &source, options);
        let assembly = compilation
            .assembly()
            .unwrap_or_else(|| panic!("{name}:\n{}", compilation.render_diagnostics()));
        let dir = WorkDir::new(name).unwrap();
        let script = Script::for_seconds(0.1)
            .point(agc::runtime::SYSMAIN)
            .point(agc::runtime::SYSDONE);
        let observation = toolchain
            .assemble(assembly, &dir, name)
            .and_then(|rope| YaAgc::new(toolchain.clone()).run(&rope, &script))
            .unwrap_or_else(|e| panic!("{e:#}"));
        observation
            .code_cycles_between(agc::runtime::SYSMAIN, agc::runtime::SYSDONE)
            .unwrap_or_else(|| panic!("{name} didn't go from SYSMAIN to SYSDONE:\n{}", observation.transcript))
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
