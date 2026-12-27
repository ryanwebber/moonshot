//! Assembly tests of the runtime (`runtime/`), one program each in `tests/runtime/`. They don't
//! depend on the compiler.

use std::path::Path;

use harness::{Observation, Oracle, Script, Toolchain, WorkDir, YaAgc, runtime_dir};

const SKIP_AGC_ENV: &str = "MOONSHOT_SKIP_AGC";

/// Assembles `tests/runtime/<name>.agc` with the runtime and runs it, or returns `None` when the
/// tools are missing and `MOONSHOT_SKIP_AGC=1` is set.
fn run(name: &str, script: &Script) -> Option<Observation> {
    let toolchain = match Toolchain::locate() {
        Ok(toolchain) => toolchain,
        Err(_) if std::env::var_os(SKIP_AGC_ENV).is_some_and(|v| v == "1") => return None,
        Err(e) => panic!("{e:#}\n\nTo skip the tests that need yaAGC, set {SKIP_AGC_ENV}=1."),
    };
    let path = Path::new(env!("CARGO_MANIFEST_DIR"))
        .join("../../tests/runtime")
        .join(format!("{name}.agc"));
    let source = std::fs::read_to_string(&path).unwrap();
    let mut dir = WorkDir::new(name).unwrap();
    let result = dir
        .link("runtime", &runtime_dir())
        .and_then(|()| toolchain.assemble(&source, &dir, name))
        .and_then(|rope| YaAgc::new(toolchain).run(&rope, script));
    match result {
        Ok(observation) => Some(observation),
        Err(e) => panic!("{e:#}\n(files kept in {})", dir.keep().display()),
    }
}

/// The fresh start runs the program's PROGSTRT, whose job runs once.
#[test]
fn boots_and_runs_the_first_job() {
    let script = Script::to_exit().read("RUNS").read("REDOCTR");
    let Some(observation) = run("boot", &script) else { return };
    assert!(observation.exit.is_some(), "never reached EXIT: {observation:#?}");
    assert_eq!(observation.value("RUNS").unwrap().bits(), 1);
    assert!(observation.restarts.is_empty(), "{:?}", observation.restarts);
}
