//! Runs every program in `tests/programs` through the harness and checks it against the
//! expectations in its header. `harness::plan` documents the headers and the `.stderr`
//! snapshots.
//!
//! Programs that run need yaYUL and yaAGC (see `scripts/install-agc-tools.sh`). Without them the
//! test fails, unless `MOONSHOT_SKIP_AGC=1` is set, which skips only the programs that run.
//!
//! Every run records the cycle at which the program reached `EXIT` in
//! `target/tmp/cycles/<name>.txt`, and prints it.

use std::{path::Path, sync::OnceLock};

use harness::{CompileOutcome, Diagnostic, Oracle, Script, Severity, TestPlan, Toolchain, WorkDir, YaAgc};
use moonshot::Compilation;

const SKIP_AGC_ENV: &str = "MOONSHOT_SKIP_AGC";
const REPO_ROOT: &str = concat!(env!("CARGO_MANIFEST_DIR"), "/../..");

/// What the harness needs from a compilation. It only sees this, never the compiler.
fn outcome(compilation: &Compilation) -> CompileOutcome {
    if let (false, Some(assembly)) = (compilation.has_errors(), compilation.assembly()) {
        return CompileOutcome::Compiled {
            assembly: assembly.to_string(),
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

fn locate_toolchain() -> Option<Toolchain> {
    match Toolchain::locate() {
        Ok(toolchain) => Some(toolchain),
        Err(_) if std::env::var_os(SKIP_AGC_ENV).is_some_and(|v| v == "1") => None,
        Err(e) => panic!("{e:#}\n\nTo run only the compile-time tests, set {SKIP_AGC_ENV}=1."),
    }
}

fn record_cycles(name: &str, cycles: Option<u64>) {
    let Some(cycles) = cycles else { return };
    eprintln!("{name}: EXIT at cycle {cycles}");
    let dir = Path::new(env!("CARGO_TARGET_TMPDIR")).join("cycles");
    std::fs::create_dir_all(&dir).unwrap();
    std::fs::write(dir.join(format!("{name}.txt")), format!("{cycles}\n")).unwrap();
}

/// Checks `tests/programs/<name>.moon`. build.rs generates one test per program that calls this.
fn run_program(name: &str) {
    static ORACLE: OnceLock<Option<YaAgc>> = OnceLock::new();

    let relative = format!("tests/programs/{name}.moon");
    let path = Path::new(REPO_ROOT).join(&relative);
    let source = std::fs::read_to_string(&path).unwrap_or_else(|e| panic!("{relative}: {e}"));
    let plan = TestPlan::parse(&path, &source).unwrap_or_else(|e| panic!("{relative}: {e}"));

    // Compiled under its repo-relative name, so snapshots don't depend on the checkout's path.
    let options = moonshot::Options { on_error: plan.on_error };
    let compilation = moonshot::compile_source(&relative, &source, options);
    let again = moonshot::compile_source(&relative, &source, options);
    assert!(
        compilation.assembly() == again.assembly(),
        "compiled to different assembly on a second run"
    );

    let compiled = outcome(&compilation);
    let assembly = match plan.check_compile(&compiled) {
        Ok(Some(assembly)) => assembly,
        Ok(None) => return,
        Err(e) => panic!("{e}"),
    };

    let Some(oracle) = ORACLE.get_or_init(|| locate_toolchain().map(YaAgc::new)) else {
        eprintln!("skipped: {SKIP_AGC_ENV}=1 and this program runs on yaAGC");
        return;
    };

    let mut dir = WorkDir::new(name).unwrap();
    let script = plan.script().expect("a program that compiles has a script");
    let result = oracle
        .toolchain
        .assemble(assembly, &dir, name)
        .and_then(|rope| oracle.run(&rope, &script))
        .map_err(|e| format!("{e:#}"))
        .and_then(|observation| {
            record_cycles(name, observation.exit);
            plan.check_run(&observation)
                .map_err(|e| format!("{e}\n--- debugger\n{}", observation.transcript))
        });
    if let Err(e) = result {
        panic!("{e}\n  (files kept in {})", dir.keep().display());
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
