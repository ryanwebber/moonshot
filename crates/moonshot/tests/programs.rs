//! Runs every program in `tests/programs` through the harness and checks it against the
//! expectations in its header. `harness::plan` documents the headers and the `.stderr`
//! snapshots.
//!
//! Programs that run need yaYUL and yaAGC (see `scripts/install-agc-tools.sh`). Without them the
//! test fails, unless `MOONSHOT_SKIP_AGC=1` is set, which skips only the programs that run.
//!
//! Every run records the cycle at which the program reached `EXIT` in
//! `target/tmp/cycles/<name>.txt`, and prints it.

mod common;

use std::path::Path;

use common::{REPO_ROOT, locate_toolchain};
use harness::{Oracle, Script, WorkDir, YaAgc};

fn record_cycles(name: &str, cycles: Option<u64>) {
    let Some(cycles) = cycles else { return };
    eprintln!("{name}: EXIT at cycle {cycles}");
    let dir = Path::new(env!("CARGO_TARGET_TMPDIR")).join("cycles");
    std::fs::create_dir_all(&dir).unwrap();
    std::fs::write(dir.join(format!("{name}.txt")), format!("{cycles}\n")).unwrap();
}

/// Checks `tests/programs/<name>.moon`. build.rs generates one test per program that calls this.
fn run_program(name: &str) {
    let relative = format!("tests/programs/{name}.moon");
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

/// Every example in the repo has to keep compiling.
#[test]
fn examples_compile() {
    let dir = Path::new(REPO_ROOT).join("examples");
    let mut count = 0;
    for entry in std::fs::read_dir(&dir).unwrap() {
        let path = entry.unwrap().path();
        if path.extension().is_some_and(|ext| ext == "moon") {
            moonshot::compile_file(&path, moonshot::Options::default())
                .and_then(moonshot::assembly)
                .unwrap_or_else(|e| panic!("{}: {e:#}", path.display()));
            count += 1;
        }
    }
    assert!(count > 0, "no examples in {}", dir.display());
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
        .and_then(|rope| YaAgc::new(toolchain.clone()).run(&rope, &Script::for_seconds(seconds).point(agc::runtime::SYSEXIT)))
        .unwrap_or_else(|e| panic!("{e:#}"));
    assert!(
        observation.hits.iter().any(|hit| hit.label == agc::runtime::SYSEXIT),
        "never reached SYSEXIT:\n{}",
        observation.transcript
    );
    assert_eq!(observation.restarts, [], "restarted after EXIT:\n{}", observation.transcript);
    assert!(observation.cycles >= harness::oracle::cycles(seconds));
}

/// For code with no branches or calls, the LIR's static cost (each instruction once, as the
/// `--dump=lir` header gives it) is exactly how long it runs. This checks the ISA table's costs
/// against yaAGC: from `SYSMAIN` to `SYSEXIT` is the start code's `TC` into `main`, then `main`.
#[test]
fn straight_line_cost_matches_yaagc() {
    let Some(toolchain) = locate_toolchain() else { return };
    let name = "straight_line_cost";
    let source = "state main () [] {\n\
                  \x20   var a: int = 5;\n\
                  \x20   var b: int = a + 7;\n\
                  \x20   b = b - a;\n\
                  \x20   a = -b;\n\
                  \x20   let c: int = a - 3;\n\
                  \x20   a = c + b;\n\
                  \x20   b = 0 - a;\n\
                  \x20   done;\n\
                  }\n";
    let compilation = moonshot::compile_source("straight_line_cost.moon", source, moonshot::Options::default());
    let lir = compilation.lir().expect("it compiles");
    let expected = u64::from(agc::Op::Tc.cost() + compiler::lir::cost(&lir.instances[lir.main].items));

    let assembly = compilation.assembly().expect("it compiles");
    let dir = WorkDir::new(name).unwrap();
    let script = Script::for_seconds(0.1)
        .point(agc::runtime::SYSMAIN)
        .point(agc::runtime::SYSEXIT);
    let observation = toolchain
        .assemble(assembly, &dir, name)
        .and_then(|rope| YaAgc::new(toolchain.clone()).run(&rope, &script))
        .unwrap_or_else(|e| panic!("{e:#}"));
    let measured = observation
        .cycles_between(agc::runtime::SYSMAIN, agc::runtime::SYSEXIT)
        .unwrap_or_else(|| panic!("didn't go from SYSMAIN to SYSEXIT:\n{}", observation.transcript));
    eprintln!("{name}: {measured} MCT from SYSMAIN to SYSEXIT");
    assert_eq!(measured, expected, "{}", compilation.dump(compiler::Stage::Lir).unwrap());
}
