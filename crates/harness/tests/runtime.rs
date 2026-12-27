//! Assembly tests of the runtime (`runtime/`), one program each in `tests/runtime/`. They don't
//! depend on the compiler.

use std::ops::RangeInclusive;
use std::path::Path;

use agc::runtime::{Symbol, SymbolKind};
use harness::{Action, Observation, Oracle, Rope, Script, Toolchain, When, WorkDir, YaAgc, oracle::cycles, runtime_dir, sweep};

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

/// The fresh start runs the program's PROGSTRT, whose job runs once. Power-up is a fresh start but
/// not a failure, so FAILREG stays empty: Luminary records alarm 1107 for it.
#[test]
fn boots_and_runs_the_first_job() {
    let script = Script::to_exit().read("RUNS").read("REDOCTR").read("FAILREG");
    let Some(observation) = run("boot", &script) else { return };
    assert!(observation.exit.is_some(), "never reached EXIT: {observation:#?}");
    assert_eq!(observation.value("RUNS").unwrap().bits(), 1);
    assert_eq!(observation.value("FAILREG").unwrap().bits(), 0, "FAILREG");
    assert!(observation.restarts.is_empty(), "{:?}", observation.restarts);
}

/// MCTs in one Waitlist tick (10 ms), the resolution of a delay.
fn tick() -> u64 {
    cycles(0.01)
}

/// A task put on the Waitlist for 0.5 s runs 0.5 s later.
#[test]
fn waitlist_runs_a_task_after_its_delay() {
    let script = Script::to_exit().point("SCHEDULD").point("TASK1");
    let Some(observation) = run("waitlist", &script) else { return };
    let delay = observation.cycles_between("SCHEDULD", "TASK1").expect("TASK1 never ran");
    assert!(delay.abs_diff(cycles(0.5)) <= tick(), "delay {delay} MCTs");
}

/// DELAYJOB puts a job to sleep and the Waitlist wakes it 0.3 s later.
#[test]
fn delayjob_sleeps_and_wakes() {
    let script = Script::to_exit().point("ASLEEP").point("AWAKE");
    let Some(observation) = run("sleep", &script) else { return };
    let delay = observation.cycles_between("ASLEEP", "AWAKE").expect("the job never woke");
    assert!(delay.abs_diff(cycles(0.3)) <= tick(), "delay {delay} MCTs");
}

/// The Executive runs the highest priority first, and changes to a higher one at CCS NEWJOB.
#[test]
fn executive_runs_jobs_by_priority() {
    let labels = ["HIJOB", "LOJOB", "MIDJOB", "LOJOB2"];
    let script = labels.iter().fold(Script::to_exit(), |script, label| script.point(*label));
    let Some(observation) = run("priorities", &script) else {
        return;
    };
    let order: Vec<&str> = observation.hits.iter().map(|hit| hit.label.as_str()).collect();
    assert_eq!(order, [&labels[..], &["EXIT"]].concat());
}

/// A GOJAM restarts every active group from its phase, by each of PHASCHNG's forms, without
/// falling back to a fresh start.
#[test]
fn restart_resumes_every_group() {
    let counters = ["BOOTS", "R1", "R2", "R3", "R4", "R4T", "R5", "R6"];
    let script = counters
        .iter()
        .fold(Script::to_exit().max_seconds(1.0), |script, counter| script.read(*counter))
        .at(
            When::Point {
                label: "READY".into(),
                hit: 1,
            },
            Action::Gojam,
        );
    let Some(observation) = run("groups", &script) else { return };
    assert_eq!(observation.restarts.len(), 1, "{:?}", observation.restarts);
    let values: Vec<(&str, u16)> = counters
        .iter()
        .map(|counter| (*counter, observation.value(counter).unwrap().bits()))
        .collect();
    // R6 counts SETUP's first pass too.
    let expected = [
        ("BOOTS", 1),
        ("R1", 1),
        ("R2", 1),
        ("R3", 1),
        ("R4", 1),
        ("R4T", 1),
        ("R5", 1),
        ("R6", 2),
    ];
    assert_eq!(values, expected);
}

/// Adaptation 1: PHSCHNGX changes phase without releasing interrupts, so a commit can do its
/// copy and its phase change under one INHINT. Luminary's PHASCHNG always ends with RELINT.
#[test]
fn phschngx_leaves_interrupts_inhibited() {
    let script = Script::to_exit().read("SEEN").read("PHASE1").read("-PHASE1");
    let Some(observation) = run("phschngx", &script) else { return };
    assert!(observation.restarts.is_empty(), "{:?}", observation.restarts);
    assert_eq!(observation.value("SEEN").unwrap().bits(), 1, "the task ran inside the INHINT");
    let phase = observation.value("PHASE1").unwrap().bits();
    assert_eq!((phase, observation.value("-PHASE1").unwrap().bits()), (1, !phase & 0o77777));
}

/// Adaptation 2: a GOJAM between the PHASE and -PHASE writes of a commit's phase change redoes
/// the commit, so the job restarts in its new state. Luminary sees the pair disagree, raises
/// alarm 1107 and makes a fresh start.
#[test]
fn gojam_in_a_commit_redoes_it() {
    let script = ["BOOTS", "OUT", "ENTERED", "COMMIT1"]
        .iter()
        .fold(Script::to_exit(), |script, symbol| script.read(*symbol))
        .at(
            // Hit 1 is JOB1's own PHASCHNG to 1.1; hit 2 is CMT1's PHSCHNGX.
            When::Point {
                label: "BELOW1".into(),
                hit: 2,
            },
            Action::Gojam,
        );
    let Some(observation) = run("commit", &script) else { return };
    assert_eq!(observation.restarts.len(), 1, "{:?}", observation.restarts);
    let value = |symbol| observation.value(symbol).unwrap().bits();
    assert_eq!(value("BOOTS"), 1, "a fresh start");
    assert_eq!((value("OUT"), value("ENTERED"), value("COMMIT1")), (5, 1, 0));
}

/// A task's commit doesn't disturb a job it interrupts in the middle of a BANKCALL: COMMIT keeps
/// the job's BUF2 across the SWCALL to the commit routine. Without that the job returns into
/// COMMIT and the run goes astray.
#[test]
fn a_task_commit_keeps_the_jobs_bankcall() {
    let script = Script::to_exit().max_seconds(1.0).read("TICKS").read("CALLS");
    let Some(observation) = run("taskcmt", &script) else { return };
    assert!(observation.exit.is_some(), "never reached EXIT: {:?}", observation.restarts);
    assert!(observation.restarts.is_empty(), "{:?}", observation.restarts);
    assert_eq!(observation.value("TICKS").unwrap().bits(), 10);
    assert!(observation.value("CALLS").unwrap().bits() > 10);
}

/// Adaptation 3: a group that keeps restarting with no commit in between escalates to an abort
/// on the restart after RSTLIMIT (3): the program's PROGSAFE, then POODOO with alarm 1110.
/// Luminary restarts it for ever.
#[test]
fn a_restart_loop_escalates_to_an_abort() {
    let script = ["BOOTS", "RUNS", "SAFES", "FAILREG", "FAILREG1", "FAILREG2"]
        .iter()
        .fold(Script::to_exit().max_seconds(0.5), |script, symbol| script.read(*symbol));
    let Some(observation) = run("escalate", &script) else { return };
    let value = |symbol| observation.value(symbol).unwrap().bits();
    assert_eq!(observation.restarts.len(), 4, "{:?}", observation.restarts);
    assert_eq!((value("BOOTS"), value("RUNS"), value("SAFES")), (1, 4, 1));
    let alarms = ["FAILREG", "FAILREG1", "FAILREG2"].map(value);
    assert_eq!(alarms, [0o1110, 0, 0]);
}

/// Restarts with a commit in between never escalate, however many there are: the 1202 case.
#[test]
fn restarts_with_progress_never_escalate() {
    let script = ["BOOTS", "SAFES", "VALUE"]
        .iter()
        .fold(Script::to_exit(), |script, symbol| script.read(*symbol));
    let Some(observation) = run("progress", &script) else { return };
    let value = |symbol| observation.value(symbol).unwrap().bits();
    assert_eq!(observation.restarts.len(), 29, "{:?}", observation.restarts);
    assert_eq!((value("BOOTS"), value("SAFES"), value("VALUE")), (1, 0, 30));
}

/// Adaptation 3, for a fresh start: a restart in the middle of PROGSTRT starts it again, and a
/// fresh start that never finishes aborts after RSTLIMIT (3) more tries, with alarm 1110, rather
/// than restarting for ever. Luminary restarts whatever groups PROGSTRT had set up so far, here
/// none, and idles.
#[test]
fn a_fresh_start_that_never_finishes_aborts() {
    let script = ["BOOTS", "FAILREG", "FAILREG1", "FAILREG2"]
        .iter()
        .fold(Script::to_exit().max_seconds(0.5), |script, symbol| script.read(*symbol));
    let Some(observation) = run("fsloop", &script) else { return };
    let value = |symbol| observation.value(symbol).unwrap().bits();
    assert_eq!(value("BOOTS"), 4, "the fresh start and 3 more");
    assert_eq!(observation.restarts.len(), 4, "{:?}", observation.restarts);
    assert!(observation.restarts.iter().all(|restart| restart.alarm == Some(0o4)));
    assert_eq!(["FAILREG", "FAILREG1", "FAILREG2"].map(value), [0o1110, 0, 0]);
}

/// Adaptation 4: the program's T5RUPT task runs every period, and on after a restart. Luminary's
/// restart hands T5RUPT back to DAPIDLER, which only idles.
#[test]
fn the_t5rupt_task_runs_on_after_a_restart() {
    let gojam = cycles(0.2);
    let script = Script::to_exit()
        .max_seconds(0.5)
        .point("T5TASK")
        .at(When::Cycle(gojam), Action::Gojam);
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
    let source = std::fs::read_to_string(Path::new(env!("CARGO_MANIFEST_DIR")).join("../../tests/runtime/boot.agc")).unwrap()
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

/// Adaptation 5: a software restart (a 1202 through BAILOUT) re-issues the engine-on discrete and
/// THRUST DRIVE. Luminary's software restart skips SETINFL and clears THRUST DRIVE.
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

/// With CHKPOL 1, a failed check returns past its code, and FAILREG keeps the first two codes and
/// the most recent, marked as one of more than three.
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

/// With CHKPOL 0, a failed check records its code and ends the program at EXIT.
#[test]
fn a_failed_check_aborts_to_exit() {
    let script = Script::to_exit().read("PASSED").read("FAILREG");
    let Some(observation) = run("chkabort", &script) else { return };
    assert!(observation.exit.is_some(), "never reached EXIT: {observation:#?}");
    assert!(observation.restarts.is_empty(), "{:?}", observation.restarts);
    assert_eq!(observation.value("PASSED").unwrap().bits(), 0, "the code after the check ran");
    assert_eq!(observation.value("FAILREG").unwrap().bits(), 0o3005);
}

const SWEEP_COUNTERS: [&str; 4] = ["BOOTS", "COUNTA", "COUNTB", "TDONE"];

fn sweep_script() -> Script {
    SWEEP_COUNTERS
        .iter()
        .fold(Script::to_exit().max_seconds(1.0).point("ENDRSTRT"), |script, counter| {
            script.read(*counter)
        })
}

/// What the Checkpoint C program must end with, disturbed or not: both jobs' counts and the
/// task's flag, at EXIT after exactly the restarts forced, with `boots` runs of PROGSTRT.
fn check_sweep(observation: &Observation, gojams: usize, boots: RangeInclusive<u16>) -> Result<(), String> {
    if observation.exit.is_none() {
        return Err(format!("never reached EXIT; restarts {:?}", observation.restarts));
    }
    if observation.restarts.len() != gojams {
        return Err(format!("restarts {:?}", observation.restarts));
    }
    let values: Vec<u16> = SWEEP_COUNTERS
        .iter()
        .map(|counter| observation.value(counter).map_or(u16::MAX, |word| word.bits()))
        .collect();
    if !boots.contains(&values[0]) || values[1..] != [5, 5, 1] {
        return Err(format!("{SWEEP_COUNTERS:?} are {values:?}"));
    }
    Ok(())
}

/// Where restarts are decided: a sampled sweep takes the cycles either side of each hit of these.
const SWEEP_NEAR: [&str; 5] = ["ENDRSTRT", "COMMIT", "PHSCHNGX", "TASKOVER", "ENDOFJOB"];

/// Checkpoint C: two jobs and a task, restarted through Luminary's restart tables, survive a GOJAM
/// at every cycle from power-up to EXIT, one GOJAM a run, and end as an undisturbed run does. A
/// GOJAM before the fresh start is done (the first ENDRSTRT) may run PROGSTRT a second time.
/// Every cycle with `MOONSHOT_SWEEP=full`; otherwise a sample that takes the cycles either side
/// of each label in [`SWEEP_NEAR`].
#[test]
fn two_jobs_and_a_task_survive_a_gojam_at_every_cycle() {
    let Some(program) = Program::assemble("sweep") else { return };
    let clean = program
        .run(&SWEEP_NEAR.iter().fold(sweep_script(), |script, label| script.point(*label)))
        .unwrap();
    check_sweep(&clean, 0, 1..=1).unwrap();
    let fresh_start_done = clean.hits.iter().find(|hit| hit.label == "ENDRSTRT").unwrap().cycle;
    let end = clean.exit.unwrap();

    let hits: Vec<u64> = clean.hits.iter().map(|hit| hit.cycle).collect();
    let cycles = sweep::cycles(1..end, &hits);
    eprintln!("sweeping {} of the {} cycles in 1..{end}", cycles.len(), end - 1);
    let failures: Vec<String> = sweep::each(&cycles, |cycle| {
        let script = sweep_script().at(When::Cycle(cycle), Action::Gojam);
        let boots = if cycle < fresh_start_done { 1..=2 } else { 1..=1 };
        program
            .run(&script)
            .map_err(|e| format!("{e:#}"))
            .and_then(|observation| check_sweep(&observation, 1, boots))
    })
    .into_iter()
    .filter_map(|(cycle, result)| result.err().map(|e| format!("GOJAM at cycle {cycle}: {e}")))
    .collect();
    let shown: Vec<&str> = failures.iter().take(10).map(String::as_str).collect();
    assert!(
        failures.is_empty(),
        "{} of {} GOJAMs in 1..{end} failed, first:\n{}",
        failures.len(),
        cycles.len(),
        shown.join("\n")
    );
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
        assert!(
            symbols.contains(&(kind, symbol.name())),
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
            .cycles_between(from, to)
            .unwrap_or_else(|| panic!("{from} to {to} never ran"));
        assert_eq!(actual, cost, "{} costs {actual} mct, interface.moon says {cost}", e.label);
    }
}
