use std::{fmt::Write, path::Path};

fn main() {
    lalrpop::process_root().unwrap();
    generate_program_tests();

    // Emitting any rerun-if-changed replaces cargo's default of rerunning on every change.
    println!("cargo:rerun-if-changed=build.rs");
    println!("cargo:rerun-if-changed=src");
}

/// Writes one `#[test]` per `tests/programs/*.moon` for `tests/programs.rs` to include, so each
/// program shows up in `cargo test` on its own and can be run by name.
fn generate_program_tests() {
    let dir = Path::new("tests/programs");
    println!("cargo:rerun-if-changed={}", dir.display());

    let mut names: Vec<String> = std::fs::read_dir(dir)
        .expect("can't read tests/programs")
        .map(|entry| entry.unwrap().path())
        .filter(|path| path.extension().is_some_and(|ext| ext == "moon"))
        .map(|path| path.file_stem().unwrap().to_string_lossy().into_owned())
        .collect();
    names.sort();

    let mut out = String::new();
    for name in names {
        assert!(
            name.chars().next().is_some_and(|c| c.is_ascii_lowercase())
                && name.chars().all(|c| c.is_ascii_lowercase() || c.is_ascii_digit() || c == '_'),
            "tests/programs/{name}.moon: test program names must be snake_case"
        );
        writeln!(out, "#[test]\nfn {name}() {{\n    crate::run_program(\"{name}\");\n}}\n").unwrap();
    }
    std::fs::write(Path::new(&std::env::var("OUT_DIR").unwrap()).join("program_tests.rs"), out).unwrap();
}
