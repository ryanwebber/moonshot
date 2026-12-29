//! Assembly tests of the runtime (`runtime/`), one program each in `tests/runtime/`. They don't
//! depend on the compiler.

use std::path::Path;

use agc::runtime::{Symbol, SymbolKind};
use harness::{Action, Observation, Oracle, Rope, Script, Toolchain, When, WorkDir, YaAgc, oracle::cycles, runtime_dir};

const SKIP_AGC_ENV: &str = "MOONSHOT_SKIP_AGC";

/// An assembled test program, with the directory that holds it.
struct Program {
    oracle: YaAgc,
    dir: WorkDir,
    rope: Rope,
}

impl Program {
    /// Assembles `tests/runtime/<name>.agc` with the runtime, or returns `None` when the tools are
    /// missing and `MOONSHOT_SKIP_AGC=1` is set.
    fn assemble(name: &str) -> Option<Self> {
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

    fn run(&self, script: &Script) -> anyhow::Result<Observation> {
        self.oracle.run(&self.rope, script)
    }
}

/// Assembles `tests/runtime/<name>.agc` with the runtime and runs it, or returns `None` when the
/// tools are missing and `MOONSHOT_SKIP_AGC=1` is set.
fn run(name: &str, script: &Script) -> Option<Observation> {
    let mut program = Program::assemble(name)?;
    match program.run(script) {
        Ok(observation) => Some(observation),
        Err(e) => panic!("{e:#}\n(files kept in {})", program.dir.keep().display()),
    }
}

/// T5 dispatch (adapted/t5disp.agc): the program's T5RUPT task runs every period, and on after a
/// restart. Luminary's restart hands T5RUPT back to DAPIDLER, which only idles.
#[test]
fn the_t5rupt_task_runs_on_after_a_restart() {
    let gojam = cycles(0.2);
    let script = Script::for_seconds(0.5).point("T5TASK").at(When::Cycle(gojam), Action::Gojam);
    let Some(observation) = run("t5", &script) else { return };
    assert_eq!(observation.restarts.len(), 1, "{:?}", observation.restarts);
    let runs: Vec<u64> = observation
        .hits
        .iter()
        .filter(|hit| hit.label == "T5TASK")
        .map(|hit| hit.cycle)
        .collect();
    let (before, after) = runs.iter().partition::<Vec<u64>, _>(|cycle| **cycle < gojam);
    // Every 20 ms: about 10 runs before the GOJAM, and about 15 in the 0.3 s after it.
    assert!(before.len() >= 9, "{} runs before the GOJAM", before.len());
    assert!(after.len() >= 13, "{} runs after the GOJAM", after.len());
}

/// yaYUL takes a program label that the runtime already has (here Luminary's LOW2) without a fatal
/// error, but then writes no line table, so the harness refuses it at assembly.
#[test]
fn a_label_the_runtime_has_fails_to_assemble() {
    let Ok(toolchain) = Toolchain::locate() else { return };
    let source = std::fs::read_to_string(Path::new(env!("CARGO_MANIFEST_DIR")).join("../../tests/runtime/jobs-boot.agc"))
        .unwrap()
        + "\n\t\tBANK\t05\nLOW2\t\tOCT\t0\n";
    let dir = WorkDir::new("duplicated").unwrap();
    let error = toolchain.assemble(&source, &dir, "duplicated").unwrap_err();
    assert!(
        format!("{error:#}").contains(r#"Symbol "LOW2" (0) is duplicated."#),
        "{error:#}"
    );
}

/// What an output channel holds at the end of a run: its last write, or 0 if a GOJAM (which zeroes
/// the output channels) came after it.
fn channel_at_end(observation: &Observation, channel: u16) -> u16 {
    let last = observation.writes_to(channel).last();
    let gojam = observation.restarts.last().map(|restart| restart.cycle);
    match (last, gojam) {
        (Some(write), Some(gojam)) if gojam > write.cycle => 0,
        (Some(write), _) => write.value,
        (None, _) => 0,
    }
}

/// The latch (adapted/latch.agc): a software restart (a 1202 through BAILOUT) re-issues the
/// engine-on discrete and THRUST DRIVE. Luminary's software restart skips SETINFL and clears
/// THRUST DRIVE.
#[test]
fn a_software_restart_keeps_the_engine_latched() {
    let script = Script::to_exit().read("BOOTS").read("BAILS");
    let Some(observation) = run("latch", &script) else { return };
    assert!(observation.exit.is_some(), "never reached EXIT: {observation:#?}");
    assert_eq!(observation.value("BOOTS").unwrap().bits(), 1);
    assert_eq!(observation.value("BAILS").unwrap().bits(), 1);
    assert!(observation.restarts.is_empty(), "{:?}", observation.restarts);
    let engine = channel_at_end(&observation, 0o11);
    let drive = channel_at_end(&observation, 0o14);
    assert_eq!(engine & 0o30000, 0o10000, "channel 11 is {engine:05o}");
    let writes: Vec<_> = observation.writes_to(0o14).collect();
    assert_eq!(drive & 0o10, 0o10, "channel 14 is {drive:05o}, after {writes:?}");
}

/// Under `on_error` Continue, a failed check returns past its code, and FAILREG keeps the first two
/// codes and the most recent, marked as one of more than three.
#[test]
fn failed_checks_go_on_and_fill_failreg() {
    let script = ["PASSED", "FAILREG", "FAILREG1", "FAILREG2"]
        .iter()
        .fold(Script::to_exit(), |script, symbol| script.read(*symbol));
    let Some(observation) = run("chkfail", &script) else { return };
    assert!(observation.exit.is_some(), "never reached EXIT: {observation:#?}");
    assert!(observation.restarts.is_empty(), "{:?}", observation.restarts);
    let value = |symbol| observation.value(symbol).unwrap().bits();
    assert_eq!(value("PASSED"), 1);
    assert_eq!(["FAILREG", "FAILREG1", "FAILREG2"].map(value), [0o3001, 0o3002, 0o43004]);
}

/// Under `on_error` Abort, a failed check aborts: it records its code and ends the failing job,
/// selects nothing (P00 is the abort program), and the idle loop ends the run at EXIT.
#[test]
fn a_failed_check_aborts_to_exit() {
    let script = Script::to_exit().read("PASSED").read("FAILREG").read("SELPROG");
    let Some(observation) = run("chkabort", &script) else { return };
    assert!(observation.exit.is_some(), "never reached EXIT: {observation:#?}");
    assert!(observation.restarts.is_empty(), "{:?}", observation.restarts);
    assert_eq!(observation.value("PASSED").unwrap().bits(), 0, "the code after the check ran");
    assert_eq!(observation.value("FAILREG").unwrap().bits(), 0o3005);
    assert_eq!(observation.value("SELPROG").unwrap().bits(), 0);
}

/// One `extern` declaration in `runtime/interface.moon`: its label, and its cost if it declares one.
#[derive(Debug)]
struct Extern {
    label: String,
    cost: Option<u64>,
}

/// The declarations in `runtime/interface.moon`, read just far enough to check them. The compiler
/// has the real parser.
fn interface() -> Vec<Extern> {
    let path = runtime_dir().join("interface.moon");
    let text = std::fs::read_to_string(&path).unwrap();
    let field = |body: &str, name: &str| -> Option<String> {
        let start = body.find(&format!("{name}: "))? + name.len() + 2;
        let value = &body[start..];
        Some(value[..value.find([',', '\n', '}']).unwrap_or(value.len())].trim().to_owned())
    };
    text.split("\nextern ")
        .skip(1)
        .map(|declaration| {
            let body = &declaration[declaration.find('{').unwrap()..];
            let label = field(body, "label").expect("every extern has a label");
            Extern {
                label: label.trim_matches('"').to_owned(),
                cost: field(body, "cost").map(|cost| cost.strip_suffix("mct").unwrap().parse().unwrap()),
            }
        })
        .collect()
}

/// The names in a yaYUL listing's symbol table, whose entries read `12,F:   NAME   05,2000`, each
/// with its kind: `E` erasable, `F` fixed, `C` a constant.
fn symbols(listing: &str) -> Vec<(char, &str)> {
    let table = &listing[listing.find("\nSymbol Table\n").unwrap()..];
    let tokens: Vec<&str> = table.split_whitespace().collect();
    tokens
        .windows(2)
        .filter_map(|pair| {
            let (_, kind) = pair[0].strip_suffix(':')?.split_once(',')?;
            Some((kind.chars().next()?, pair[1]))
        })
        .collect()
}

/// Every label `runtime/interface.moon` names is in the runtime, and every cost it declares is the
/// one yaAGC measures, from the calling TC to the instruction after the calling sequence.
#[test]
fn the_interface_matches_the_runtime() {
    // The points in tests/runtime/costs.agc around each call.
    let measured = [
        ("CLOCKNOW", "NOWCALL", "NOWBACK"),
        ("ENGINEON", "NOWBACK", "ONBACK"),
        ("ENGINOFF", "ONBACK", "OFFBACK"),
        ("T5START", "T5ONCALL", "T5ONBACK"),
        ("T5STOP", "T5ONBACK", "T5OFBACK"),
    ];
    let externs = interface();
    assert!(!externs.is_empty(), "no extern declarations read");

    let Some(program) = Program::assemble("costs") else { return };
    let symbols = symbols(&program.rope.listing);
    let missing: Vec<&str> = externs
        .iter()
        .map(|e| e.label.as_str())
        .filter(|label| !symbols.iter().any(|(kind, name)| *kind == 'F' && name == label))
        .collect();
    assert!(
        missing.is_empty(),
        "labels interface.moon names that the runtime doesn't have in fixed memory: {missing:?}"
    );

    // The compiler's symbols: every label the interface names is one, as code, and every one the
    // runtime (not the program) defines is in the listing with the kind the compiler gives it.
    for e in &externs {
        let symbol = Symbol::from_name(&e.label)
            .unwrap_or_else(|| panic!("{} is in interface.moon but not agc::runtime::Symbol", e.label));
        assert_eq!(symbol.kind(), SymbolKind::Code, "{}", e.label);
    }
    for symbol in Symbol::ALL.into_iter().filter(|s| !s.is_the_programs()) {
        let kind = match symbol.kind() {
            SymbolKind::Code => 'F',
            SymbolKind::Erasable => 'E',
        };
        // A register, `FBANK`, is a constant in yaYUL's table, an address it `EQUALS`.
        let register = kind == 'E' && symbols.contains(&('C', symbol.name()));
        assert!(
            symbols.contains(&(kind, symbol.name())) || register,
            "the runtime has no {kind} symbol {}",
            symbol.name()
        );
    }

    let script = measured
        .iter()
        .fold(Script::to_exit(), |script, (_, from, to)| script.point(*from).point(*to));
    let observation = program.run(&script).unwrap();
    assert!(observation.restarts.is_empty(), "{:?}", observation.restarts);
    for e in &externs {
        let Some(cost) = e.cost else { continue };
        let (_, from, to) = measured
            .iter()
            .find(|(label, ..)| *label == e.label)
            .unwrap_or_else(|| panic!("{} declares a cost that costs.agc doesn't measure", e.label));
        let actual = observation
            .code_cycles_between(from, to)
            .unwrap_or_else(|| panic!("{from} to {to} never ran"));
        assert_eq!(actual, cost, "{} costs {actual} mct, interface.moon says {cost}", e.label);
    }
}

/// The program's erasable the compiler counts, `agc::runtime::PROGRAM_ERASABLE`, is what the
/// runtime leaves it: from `END-UE` up to `LST1`, the first word of E3.
#[test]
fn the_programs_erasable_is_what_the_runtime_leaves() {
    let Some(program) = Program::assemble("costs") else { return };
    let listing = &program.rope.listing;
    let table = &listing[listing.find("\nSymbol Table\n").unwrap()..];
    let tokens: Vec<&str> = table.split_whitespace().collect();
    let value = |name: &str| {
        tokens
            .windows(2)
            .find(|pair| pair[0] == name)
            .map(|pair| pair[1])
            .unwrap_or_else(|| panic!("no {name} in the symbol table"))
    };
    let end_ue = u16::from_str_radix(value("END-UE"), 8).unwrap();
    assert_eq!(end_ue, agc::runtime::PROGRAM_ERASABLE.start, "END-UE is {end_ue:o}");
    assert_eq!(value("LST1"), format!("E3,{:o}", agc::runtime::PROGRAM_ERASABLE.end));
}
