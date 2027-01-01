//! `moonshot build --rope` writes the rope NASSP loads: the same bytes the harness runs, with the
//! listing beside it.

use std::{path::Path, process::Command};

use harness::{Toolchain, WorkDir};
use moonshot::{Options, compile_file};

const REPO_ROOT: &str = concat!(env!("CARGO_MANIFEST_DIR"), "/../..");

#[test]
fn build_rope_is_the_harness_rope() {
    let toolchain = match Toolchain::locate() {
        Ok(toolchain) => toolchain,
        Err(_) if std::env::var_os("MOONSHOT_SKIP_AGC").is_some_and(|v| v == "1") => return,
        Err(e) => panic!("{e:#}"),
    };
    let source = Path::new(REPO_ROOT).join("examples/p66.moon");
    let out = Path::new(env!("CARGO_TARGET_TMPDIR")).join("rope-test");
    std::fs::create_dir_all(&out).unwrap();
    let bin = out.join("Moonshot.bin");
    let _ = std::fs::remove_file(&bin);
    let _ = std::fs::remove_file(out.join("Moonshot.lst"));

    let built = Command::new(env!("CARGO_BIN_EXE_moonshot"))
        .arg("build")
        .arg(&source)
        .arg("--rope")
        .arg(&bin)
        .output()
        .unwrap();
    assert!(built.status.success(), "{}", String::from_utf8_lossy(&built.stderr));
    assert!(built.stdout.is_empty(), "--rope without -o prints no assembly");

    let compilation = compile_file(&source, None, Options::default()).unwrap();
    let assembly = moonshot::assembly(&compilation).unwrap();
    let dir = WorkDir::new("p66").unwrap();
    let rope = toolchain.assemble(&assembly, &dir, "p66").unwrap();

    let expected = std::fs::read(&rope.path).unwrap();
    let written = std::fs::read(&bin).unwrap();
    // A full rope: 36 banks of 02000 words, two bytes a word.
    assert_eq!(expected.len(), 36 * 0o2000 * 2);
    assert!(
        written == expected,
        "the --rope file differs from the rope the harness assembled"
    );
    let listing = std::fs::read_to_string(out.join("Moonshot.lst")).unwrap();
    assert_eq!(listing, rope.listing);
    assert!(rope.defines("EXIT"));
}
