//! What the runtime's assembly tests share: assembling a program from `tests/runtime/` and
//! running it on yaAGC.

#![allow(dead_code)]

use std::path::Path;

use harness::{Observation, Oracle, Rope, Script, Toolchain, WorkDir, YaAgc, oracle::cycles};

const SKIP_AGC_ENV: &str = "MOONSHOT_SKIP_AGC";

/// An assembled test program, with the directory that holds it.
pub struct Program {
    oracle: YaAgc,
    dir: WorkDir,
    rope: Rope,
}

impl Program {
    /// Assembles `tests/runtime/<name>.agc` with the runtime, or returns `None` when the tools are
    /// missing and `MOONSHOT_SKIP_AGC=1` is set.
    pub fn assemble(name: &str) -> Option<Self> {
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
        let rope = toolchain.assemble(&source, &dir, name);
        match rope {
            Ok(rope) => Some(Self {
                oracle: YaAgc::new(toolchain),
                dir,
                rope,
            }),
            Err(e) => panic!("{e:#}\n(files kept in {})", dir.keep().display()),
        }
    }

    pub fn run(&self, script: &Script) -> anyhow::Result<Observation> {
        self.oracle.run(&self.rope, script)
    }

    /// Runs the program, keeping its files and panicking if yaAGC fails.
    pub fn observe(&mut self, script: &Script) -> Observation {
        match self.run(script) {
            Ok(observation) => observation,
            Err(e) => panic!("{e:#}\n(files kept in {})", self.dir.keep().display()),
        }
    }
}

/// Assembles `tests/runtime/<name>.agc` with the runtime and runs it, or returns `None` when the
/// tools are missing and `MOONSHOT_SKIP_AGC=1` is set.
pub fn run(name: &str, script: &Script) -> Option<Observation> {
    Some(Program::assemble(name)?.observe(script))
}

/// MCTs in one T3 tick (10 ms), the resolution of a delay.
pub fn tick() -> u64 {
    cycles(0.01)
}
