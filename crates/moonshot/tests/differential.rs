//! The differential test (architecture section 10): random typed arithmetic from
//! `harness::generate`, compiled and run on yaAGC, against what `agc::arith` says it gives.
//!
//! Each seed makes one program. It stores the results of its expressions in the test words, and
//! its `expect:` headers say what the model gives, so it's checked as a `tests/programs` program
//! is. `cargo test` runs a fixed set of seeds in a few seconds; `MOONSHOT_SEED=<n>` starts at
//! another seed and `MOONSHOT_PROGRAMS=<n>` runs more, so
//! `MOONSHOT_SEED=1000 MOONSHOT_PROGRAMS=5000 cargo test --test differential` is a longer sweep.
//!
//! A program that fails is saved as `tests/generated/seed_<n>.moon`, and `saved_programs` runs
//! every program there each time, so a failure found by a sweep stays found. A saved program
//! states the model's answer: if the model is what's wrong, fix it and save the program again.

mod common;

use std::{
    path::Path,
    sync::{
        Mutex,
        atomic::{AtomicU64, Ordering},
    },
};

use common::REPO_ROOT;
use harness::generate::{Program, Shape};

const SEED_ENV: &str = "MOONSHOT_SEED";
const PROGRAMS_ENV: &str = "MOONSHOT_PROGRAMS";
const PROGRAMS: u64 = 48;
const SAVED: &str = "tests/generated";

/// Checked, saturating and wrapping arithmetic, run under the `continue` policy so a failed
/// check gives its substitute and the program goes on.
const SHAPE: Shape = Shape {
    cases: 12,
    max_depth: 3,
    saturate_and_wrap: true,
};

fn env_u64(name: &str, default: u64) -> u64 {
    match std::env::var(name) {
        Ok(text) => text.parse().unwrap_or_else(|e| panic!("{name}={text}: {e}")),
        Err(_) => default,
    }
}

#[test]
fn generated_programs_match_the_model() {
    let first = env_u64(SEED_ENV, 0);
    let count = env_u64(PROGRAMS_ENV, PROGRAMS);
    let next = AtomicU64::new(first);
    let failures = Mutex::new(Vec::new());
    let threads = std::thread::available_parallelism().map_or(4, |n| n.get());
    std::thread::scope(|scope| {
        for _ in 0..threads {
            scope.spawn(|| {
                loop {
                    let seed = next.fetch_add(1, Ordering::Relaxed);
                    if seed >= first + count {
                        break;
                    }
                    if let Err(e) = check_seed(seed) {
                        failures.lock().unwrap().push((seed, e));
                    }
                }
            });
        }
    });

    let mut failures = failures.into_inner().unwrap();
    failures.sort_by_key(|(seed, _)| *seed);
    if let Some((seed, error)) = failures.first() {
        let seeds: Vec<String> = failures.iter().map(|(seed, _)| seed.to_string()).collect();
        panic!(
            "{} of {count} generated programs failed (seeds {}), saved in {SAVED}/.\n\
             The first, seed {seed}:\n{error}",
            failures.len(),
            seeds.join(", ")
        );
    }
}

/// The program from `seed`: with fewer cases, if that's what it takes to fit in fixed memory. Its
/// cases are one state, which goes in one bank, and a seed with many guarded divisions can be
/// bigger than that (E0819). It must fit as the largest build `common::check_program` makes of it,
/// poisoned and in verification mode.
fn program(seed: u64) -> String {
    let mut shape = SHAPE;
    loop {
        let source = Program::generate(seed, shape).test_program(|fault| compiler::alarm::Check::from(fault).code());
        let options = moonshot::Options {
            verify_analyses: true,
            spread_banks: true,
            spread_ebanks: true,
            poison: true,
            ..moonshot::Options::default()
        };
        let compilation = moonshot::compile_source("generated.moon", &source, options);
        let fits = !compilation.diagnostics().iter().any(|d| d.code == syntax::Code::FixedFull);
        if fits || shape.cases == 1 {
            return source;
        }
        shape.cases -= 1;
    }
}

/// Checks the program from `seed`, and saves it if it fails. A panic (in the compiler, say) is a
/// failure of this seed's, not of the test's.
fn check_seed(seed: u64) -> Result<(), String> {
    let name = format!("seed_{seed}");
    let relative = format!("{SAVED}/{name}.moon");
    let source = program(seed);
    std::panic::catch_unwind(|| common::check_program(&name, &relative, &source))
        .unwrap_or_else(|panic| {
            let message = (panic.downcast_ref::<String>().map(String::as_str))
                .or_else(|| panic.downcast_ref::<&str>().copied())
                .unwrap_or("");
            Err(format!("panicked: {message}"))
        })
        .map(drop)
        .inspect_err(|_| {
            let path = Path::new(REPO_ROOT).join(&relative);
            std::fs::create_dir_all(path.parent().unwrap()).unwrap();
            std::fs::write(&path, &source).unwrap();
        })
}

/// Every program a run of the differential test has saved.
#[test]
fn saved_programs() {
    let dir = Path::new(REPO_ROOT).join(SAVED);
    let Ok(entries) = std::fs::read_dir(&dir) else { return };
    let mut failures = Vec::new();
    for path in entries.map(|entry| entry.unwrap().path()) {
        if path.extension().is_none_or(|ext| ext != "moon") {
            continue;
        }
        let name = path.file_stem().unwrap().to_string_lossy().into_owned();
        let relative = format!("{SAVED}/{name}.moon");
        let source = std::fs::read_to_string(&path).unwrap();
        if let Err(e) = common::check_program(&name, &relative, &source) {
            failures.push(format!("{relative}: {e}"));
        }
    }
    assert!(failures.is_empty(), "{}", failures.join("\n\n"));
}
