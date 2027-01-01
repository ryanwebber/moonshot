use std::{fmt::Write, path::Path};

fn main() {
    generate_tests("tests/programs", "run_program", "program_tests.rs");
    generate_tests("tests/programs/restart", "run_restart_program", "restart_tests.rs");
    generate_tests("examples", "run_example", "example_tests.rs");
    // Emitting any rerun-if-changed replaces cargo's default of rerunning on every change.
    println!("cargo:rerun-if-changed=build.rs");
}

/// Writes one `#[test]` per `<dir>/*.moon` (at the repository root), calling `runner` with the
/// program's name, for `tests/programs.rs` to include: so each program shows up in `cargo test`
/// on its own and can be run by name.
fn generate_tests(dir: &str, runner: &str, file: &str) {
    let path = Path::new("../..").join(dir);
    println!("cargo:rerun-if-changed={}", path.display());

    let mut names: Vec<String> = std::fs::read_dir(&path)
        .unwrap_or_else(|e| panic!("can't read {dir}: {e}"))
        .map(|entry| entry.unwrap().path())
        .filter(|path| path.extension().is_some_and(|ext| ext == "moon"))
        .map(|path| path.file_stem().unwrap().to_string_lossy().into_owned())
        // `p66.test.moon` is `p66.moon`'s test side (docs/testing.md), which its test reads.
        .filter(|name| !name.ends_with(".test"))
        .collect();
    names.sort();

    let mut out = String::new();
    for name in names {
        assert!(
            name.chars().next().is_some_and(|c| c.is_ascii_lowercase())
                && name.chars().all(|c| c.is_ascii_lowercase() || c.is_ascii_digit() || c == '_'),
            "{dir}/{name}.moon: program names must be snake_case"
        );
        writeln!(out, "#[test]\nfn {name}() {{\n    crate::{runner}(\"{name}\");\n}}\n").unwrap();
    }
    std::fs::write(Path::new(&std::env::var("OUT_DIR").unwrap()).join(file), out).unwrap();
}
