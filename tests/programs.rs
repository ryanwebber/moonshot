//! Runs every program in `tests/programs` and checks it against the expectations in its header.
//!
//! A program's leading `//` comments say what should happen:
//!
//! - `// expect: SYMBOL = N` — compile, assemble with yaYUL, run on yaAGC until `EXIT`, then
//!   read the erasable `SYMBOL` and compare it, as a signed single-precision word, with `N`.
//!   A program can have several of these.
//! - `// expect-error: TEXT` — compiling must fail, with an error that contains `TEXT`.
//! - `// expect-timeout: SECONDS` — the program must not reach `EXIT` within `SECONDS`.
//!
//! Programs that run need yaYUL and yaAGC (see `scripts/install-agc-tools.sh`). Without them the
//! test fails, unless `MOONSHOT_SKIP_AGC=1` is set, which skips only the programs that run.

use std::{
    path::{Path, PathBuf},
    sync::Arc,
    thread,
    time::Duration,
};

use moonshot::toolchain::{Toolchain, WorkDir};

const SKIP_AGC_ENV: &str = "MOONSHOT_SKIP_AGC";
const RUN_TIMEOUT: Duration = Duration::from_secs(10);

#[derive(Debug)]
enum Expectation {
    Values(Vec<(String, i16)>),
    Error(String),
    Timeout(Duration),
}

struct TestProgram {
    path: PathBuf,
    name: String,
    source: String,
    expectation: Expectation,
}

impl TestProgram {
    fn load(path: PathBuf) -> Result<Self, String> {
        let source = std::fs::read_to_string(&path).map_err(|e| format!("can't read it: {e}"))?;
        let name = path.file_stem().unwrap().to_string_lossy().into_owned();

        let mut values = Vec::new();
        let mut error = None;
        let mut timeout = None;
        for line in source.lines().map_while(|line| line.trim().strip_prefix("//")) {
            let line = line.trim();
            if let Some(rest) = line.strip_prefix("expect:") {
                let (symbol, value) = rest.split_once('=').ok_or_else(|| format!("bad `expect:` line: {line}"))?;
                let value = value.trim().parse().map_err(|e| format!("bad value in `{line}`: {e}"))?;
                values.push((symbol.trim().to_string(), value));
            } else if let Some(rest) = line.strip_prefix("expect-error:") {
                error = Some(rest.trim().to_string());
            } else if let Some(rest) = line.strip_prefix("expect-timeout:") {
                let seconds = rest.trim().parse().map_err(|e| format!("bad timeout in `{line}`: {e}"))?;
                timeout = Some(Duration::from_secs(seconds));
            }
        }

        let expectation = match (values.is_empty(), error, timeout) {
            (false, None, None) => Expectation::Values(values),
            (true, Some(error), None) => Expectation::Error(error),
            (true, None, Some(timeout)) => Expectation::Timeout(timeout),
            _ => {
                return Err(
                    "needs exactly one kind of expectation: `expect:` lines, `expect-error:` or `expect-timeout:`".into(),
                );
            }
        };

        Ok(Self {
            path,
            name,
            source,
            expectation,
        })
    }

    fn needs_agc(&self) -> bool {
        !matches!(self.expectation, Expectation::Error(_))
    }

    fn check(&self, toolchain: Option<&Toolchain>) -> Result<(), String> {
        let compiled = moonshot::compile_file(&self.path);

        let (expected, timeout) = match &self.expectation {
            Expectation::Error(expected) => {
                return match compiled {
                    Ok(_) => Err(format!("compiled, but should have failed with: {expected}")),
                    Err(e) if format!("{e:#}").contains(expected.as_str()) => Ok(()),
                    Err(e) => Err(format!("failed with the wrong error.\n  expected: {expected}\n  got: {e:#}")),
                };
            }
            Expectation::Values(expected) => (Some(expected), RUN_TIMEOUT),
            Expectation::Timeout(timeout) => (None, *timeout),
        };

        let assembly = compiled.map_err(|e| format!("failed to compile: {e:#}"))?;
        let toolchain = toolchain.expect("programs that run are skipped without a toolchain");

        let mut dir = WorkDir::new(&self.name).map_err(|e| format!("{e:#}"))?;
        let symbols: Vec<&str> = expected.map_or(Vec::new(), |values| {
            values.iter().map(|(symbol, _)| symbol.as_str()).collect()
        });
        let outcome = toolchain
            .assemble(&assembly, &dir, &self.name)
            .and_then(|rope| toolchain.run_to_exit(&rope, &symbols, timeout));

        let result = match (expected, outcome) {
            (None, Ok(_)) => Err(format!("reached EXIT, but shouldn't have within {}s", timeout.as_secs())),
            (None, Err(e)) if format!("{e:#}").contains("did not reach EXIT") => Ok(()),
            (_, Err(e)) => Err(format!("{e:#}")),
            (Some(expected), Ok(run)) => {
                let mismatches: Vec<String> = expected
                    .iter()
                    .filter_map(|(symbol, want)| match run.value(symbol) {
                        Some(got) if got.as_i16() == *want => None,
                        Some(got) => Some(format!("{symbol} = {got}, expected {want}")),
                        None => Some(format!("{symbol} wasn't printed")),
                    })
                    .collect();
                if mismatches.is_empty() {
                    Ok(())
                } else {
                    Err(mismatches.join("\n  "))
                }
            }
        };

        result.map_err(|e| format!("{e}\n  (files kept in {})", dir.keep().display()))
    }
}

fn load_programs(dir: &Path) -> Vec<Result<TestProgram, (PathBuf, String)>> {
    let mut paths: Vec<PathBuf> = std::fs::read_dir(dir)
        .unwrap_or_else(|e| panic!("can't read {}: {e}", dir.display()))
        .map(|entry| entry.unwrap().path())
        .filter(|path| path.extension().is_some_and(|ext| ext == "moon"))
        .collect();
    paths.sort();
    paths
        .into_iter()
        .map(|path| TestProgram::load(path.clone()).map_err(|e| (path, e)))
        .collect()
}

fn locate_toolchain() -> Option<Toolchain> {
    match Toolchain::locate() {
        Ok(toolchain) => Some(toolchain),
        Err(_) if std::env::var_os(SKIP_AGC_ENV).is_some_and(|v| v == "1") => {
            eprintln!("\n*** {SKIP_AGC_ENV}=1: SKIPPING EVERY PROGRAM THAT RUNS ON yaAGC ***\n");
            None
        }
        Err(e) => panic!("{e:#}\n\nTo run only the compile-time tests, set {SKIP_AGC_ENV}=1."),
    }
}

#[test]
fn programs() {
    let dir = Path::new(env!("CARGO_MANIFEST_DIR")).join("tests/programs");
    let programs = load_programs(&dir);
    assert!(!programs.is_empty(), "no programs in {}", dir.display());

    let toolchain = programs
        .iter()
        .any(|p| p.as_ref().is_ok_and(TestProgram::needs_agc))
        .then(locate_toolchain)
        .flatten()
        .map(Arc::new);

    let mut failures = Vec::new();
    let mut skipped = 0;
    let mut handles = Vec::new();
    for program in programs {
        match program {
            Err((path, e)) => failures.push(format!("{}: {e}", path.display())),
            Ok(program) if program.needs_agc() && toolchain.is_none() => skipped += 1,
            Ok(program) => {
                let toolchain = toolchain.clone();
                handles.push(thread::spawn(move || {
                    let result = program.check(toolchain.as_deref());
                    (program.name, result)
                }));
            }
        }
    }

    let total = handles.len();
    for handle in handles {
        let (name, result) = handle.join().expect("a test program panicked");
        match result {
            Ok(()) => eprintln!("ok      {name}"),
            Err(e) => {
                eprintln!("FAILED  {name}");
                failures.push(format!("{name}: {e}"));
            }
        }
    }

    eprintln!(
        "{} of {total} programs passed, {skipped} skipped",
        total - failures.len().min(total)
    );
    assert!(
        failures.is_empty(),
        "{} program(s) failed:\n\n{}",
        failures.len(),
        failures.join("\n\n")
    );
}

/// Every example in the repo has to keep compiling.
#[test]
fn examples_compile() {
    let dir = Path::new(env!("CARGO_MANIFEST_DIR")).join("examples");
    let mut count = 0;
    for entry in std::fs::read_dir(&dir).unwrap() {
        let path = entry.unwrap().path();
        if path.extension().is_some_and(|ext| ext == "moon") {
            moonshot::compile_file(&path).unwrap_or_else(|e| panic!("{}: {e:#}", path.display()));
            count += 1;
        }
    }
    assert!(count > 0, "no examples in {}", dir.display());
}

/// The same program must always compile to the same assembly.
#[test]
fn compilation_is_deterministic() {
    let dir = Path::new(env!("CARGO_MANIFEST_DIR")).join("tests/programs");
    for program in load_programs(&dir).into_iter().flatten() {
        if let Ok(first) = moonshot::compile_str(&program.name, &program.source) {
            for _ in 0..3 {
                let again = moonshot::compile_str(&program.name, &program.source).unwrap();
                assert!(
                    first == again,
                    "{} compiled to different assembly on another run",
                    program.name
                );
            }
        }
    }
}
