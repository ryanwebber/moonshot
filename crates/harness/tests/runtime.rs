//! Assembly tests of the runtime (`runtime/`), one program each in `tests/runtime/`. They use the
//! compiler only for its reading of runtime/interface.moon.

use std::path::Path;

use agc::runtime::{Symbol, SymbolKind};
use compiler::interface::{Rupt, interface};
use harness::{
    Action, Observation, Oracle, Rope, Script, Toolchain, When, WorkDir, YaAgc, downlist,
    dsky::{Display, Field, parse_keys},
    oracle::cycles,
    world::Radar,
};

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

/// T5 dispatch (adapted/t5disp.agc): the T5 task, T5ROW, runs every T5SET, and on after a restart,
/// which leaves its entry armed. Luminary's restart hands T5RUPT back to DAPIDLER, which only idles.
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
    // Every 20 ms, after the restart window of the start and of the GOJAM: about 9 runs before
    // the GOJAM, and about 14 in the 0.3 s after it. Each 20 ms apart, give or take the round
    // T5RUPT lands in, and the first after the GOJAM within 50 ms of it.
    for pair in runs.windows(2).filter(|p| !(p[0] < gojam && p[1] > gojam)) {
        assert!(
            pair[1] - pair[0] <= cycles(0.022),
            "runs at {pair:?}, over 22 ms apart: {runs:?}"
        );
    }
    assert!(
        after[0] - gojam <= cycles(0.05),
        "first run {} after the GOJAM",
        after[0] - gojam
    );
    assert!(before.len() >= 8, "{} runs before the GOJAM", before.len());
    assert!(after.len() >= 13, "{} runs after the GOJAM", after.len());
}

/// The T5 task in bank 30 runs, and the job it came in on goes on, when the job was in bank 42
/// with the superbank set (tests/runtime/t5-superbank.agc): T5DISP clears it, T3TASK
/// sets the task's and T5DONE puts the job's back.
#[test]
fn a_t5rupt_task_runs_in_its_bank_over_a_job_in_a_superbank() {
    let script = Script::for_seconds(0.3).point("T5TASK").point("MAIN").point("BACK40");
    let Some(observation) = run("t5-superbank", &script) else {
        return;
    };
    assert!(observation.restarts.is_empty(), "{:?}", observation.restarts);
    let at = |label: &str| -> Vec<u64> {
        observation
            .hits
            .iter()
            .filter(|hit| hit.label == label)
            .map(|hit| hit.cycle)
            .collect()
    };
    let (tasks, spins, backs) = (at("T5TASK"), at("MAIN"), at("BACK40"));
    // Every 20 ms for 0.3 s, and a spin of about 19 ms each time round, with the start-up.
    assert!(tasks.len() >= 13, "{} task runs", tasks.len());
    assert!(backs.len() >= 8, "{} spins ended", backs.len());
    let in_spin = tasks
        .iter()
        .filter(|&&task| {
            spins.iter().rev().find(|&&start| start < task).is_some_and(|&start| {
                backs.iter().any(|&back| back > task && back > start) && !backs.iter().any(|&back| back > start && back < task)
            })
        })
        .count();
    assert!(
        in_spin * 2 >= tasks.len(),
        "{in_spin} of {} task runs came in the spin",
        tasks.len()
    );
}

/// SUPCALL runs a routine in bank 43 with the superbank set and L passed on, and SUPRTN brings
/// back its A and L with the caller's bank and superbank (tests/runtime/supcall.agc).
#[test]
fn supcall_runs_a_superbank_routine_and_puts_the_banks_back() {
    let script = ["SUPBEF", "SUPIN", "SUMIN", "RETA", "RETL", "SUPAFT", "MARKAFT"]
        .iter()
        .fold(Script::to_exit().point("ADD43"), |script, symbol| script.read(*symbol));
    let Some(observation) = run("supcall", &script) else { return };
    // A breakpoint in bank 43 hits (yaAGC patch 0035).
    assert_eq!(
        observation.hits.iter().filter(|hit| hit.label == "ADD43").count(),
        1,
        "ADD43 hits"
    );
    assert!(observation.exit.is_some(), "never reached EXIT: {observation:#?}");
    assert!(observation.restarts.is_empty(), "{:?}", observation.restarts);
    let value = |symbol| observation.value(symbol).unwrap().bits();
    assert_eq!(value("SUPIN"), 0o100, "channel 7 in the routine");
    assert_eq!(value("SUMIN"), 0o43000 + 0o1234, "bank 43's mark plus L");
    assert_eq!([value("RETA"), value("RETL")], [0o44234, 0o7070], "A and L back");
    assert_eq!(
        value("SUPBEF"),
        0o60,
        "channel 7 before: superbank 3, banks 30 to 37 as they are"
    );
    assert_eq!(value("SUPAFT"), 0o60, "channel 7 back");
    assert_eq!(value("MARKAFT"), 0o12345, "bank 30's mark, read back in bank 30");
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

/// Code that fills bank 02 runs on into bank 03's first words, which the runtime's constants hold,
/// and yaYUL says only which addresses it wrote twice: the harness refuses it at assembly.
#[test]
fn a_full_bank_fails_to_assemble() {
    let Ok(toolchain) = Toolchain::locate() else { return };
    let source = std::fs::read_to_string(Path::new(env!("CARGO_MANIFEST_DIR")).join("../../tests/runtime/jobs-boot.agc"))
        .unwrap()
        + "\n\t\tBLOCK\t02\n\t\tSETLOC\tFFTAG4\n\t\tBANK\n"
        + &"\t\tOCT\t0\n".repeat(200);
    let dir = WorkDir::new("overflowed").unwrap();
    let error = toolchain.assemble(&source, &dir, "overflowed").unwrap_err();
    assert!(format!("{error:#}").contains("yaYUL put two words at 6000"), "{error:#}");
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

/// The display (luminary/T4RUPT_PROGRAM.agc, DSPOUT): what a job writes in DSPTAB reaches the DSKY
/// on channel 10, one entry every 20 ms or more; the keys reach channel 15. dsky.agc polls the keys
/// itself, beside pinball: on 35E (digits pinball refuses before a verb key, then an ENTER it
/// answers with OPR ERR) it shows VERB 35 and fixed digits in the other fields.
#[test]
fn dspout_sends_dsptab_and_the_keys_come_in() {
    let keys = parse_keys("35E").unwrap();
    let Some(program) = Program::assemble("dsky") else { return };
    let observation = program
        .run(&Script::to_exit().keys(&keys, harness::dsky::KEY_INTERVAL).read("SHOWN"))
        .unwrap();
    assert!(observation.exit.is_some(), "never reached EXIT: {observation:#?}");
    assert!(observation.restarts.is_empty(), "{:?}", observation.restarts);
    assert_eq!(observation.value("SHOWN").unwrap().bits(), 1);
    assert_eq!(
        observation.display().to_string(),
        "PROG 63 VERB 35 NOUN 16 R1 +12345 R2 -00099 R3 ______ lamps 0040"
    );
    // Each row went out 20 ms or more after the last: the fresh start's blanks, then MAIN's.
    let rows: Vec<_> = observation
        .writes_to(0o10)
        .filter(|write| (1..=11).contains(&(write.value >> 11)))
        .collect();
    for pair in rows.windows(2) {
        assert!(pair[1].cycle - pair[0].cycle >= cycles(0.02) - 2, "{pair:?}");
    }

    // A restart blanks the digits and keeps the GIMBAL LOCK lamp. CLR after the ENTER keeps MAIN
    // from showing them again: it starts again, and polls for ever.
    let observation = program
        .run(
            &Script::for_seconds(2.0)
                .keys(&parse_keys("35EC").unwrap(), harness::dsky::KEY_INTERVAL)
                .at(When::Cycle(cycles(1.0)), Action::Gojam),
        )
        .unwrap();
    assert_eq!(observation.restarts.len(), 1, "{:?}", observation.restarts);
    let gojam = observation.restarts[0].cycle;
    let before = Display::from_writes(observation.io.iter().filter(|write| write.cycle < gojam));
    assert_eq!(before.field(Field::Verb), "35");
    assert_eq!(
        observation.display().to_string(),
        "PROG __ VERB __ NOUN __ R1 ______ R2 ______ R3 ______ lamps 0040"
    );
}

/// A T4RUPT run that comes late by more than SYNCT4's steps (T4RUPT_PROGRAM.agc) still leaves the
/// display going out: dsky-late.agc holds interrupts off for 12 cs over the 20 ms run that finds no
/// word after a send, then shows PROG 66. Before SYNCLATE that wrapped TIME4 to 163 s away, and the
/// display froze: descent.moon's verified build lost PROG 64 and 66 so.
#[test]
fn a_late_t4rupt_keeps_the_display_going() {
    let Some(observation) = run("dsky-late", &Script::to_exit()) else {
        return;
    };
    assert!(observation.exit.is_some(), "never reached EXIT: {observation:#?}");
    assert!(observation.restarts.is_empty(), "{:?}", observation.restarts);
    assert_eq!(observation.display().field(Field::Prog), "66", "{}", observation.display());
}

/// Pinball's words (runtime/pinball/pinball.agc, at the top of E7), which a restart clears as
/// Luminary's STARTSB2 does: mid-load (V21N09E, then two digits) they are set, and after a GOJAM
/// they are clear but DSPCOUNT, which blocks digits until a verb or noun key.
#[test]
fn a_restart_clears_pinballs_words() {
    const WORDS: [&str; 9] = [
        "VERBREG", "NOUNREG", "XREG", "DECBRNCH", "REQRET", "CLPASS", "DSPLOCK", "MONSAVE", "LOADSTAT",
    ];
    let keys = parse_keys("V21N09E12").unwrap();
    let script = |gojam: bool| {
        let script = WORDS.iter().chain(&["DSPCOUNT"]).fold(
            Script::for_seconds(2.5).keys(&keys, harness::dsky::KEY_INTERVAL),
            |script, word| script.read(*word),
        );
        if gojam {
            script.at(When::Cycle(cycles(2.0)), Action::Gojam)
        } else {
            script
        }
    };
    let Some(program) = Program::assemble("pinball") else { return };
    let set = program.run(&script(false)).unwrap();
    let word = |observation: &Observation, name: &str| observation.value(name).unwrap().bits();
    assert_eq!(word(&set, "VERBREG"), 21);
    assert_eq!(word(&set, "NOUNREG"), 9);
    assert_eq!(word(&set, "XREG"), 0o12);
    assert_ne!(word(&set, "REQRET"), 0);
    assert_eq!(channel_at_end(&set, 0o11) & 0o40, 0o40, "the load flashes VERB and NOUN");

    let cleared = program.run(&script(true)).unwrap();
    assert_eq!(cleared.restarts.len(), 1, "{:?}", cleared.restarts);
    for name in WORDS {
        assert_eq!(word(&cleared, name), 0, "{name} after the restart");
    }
    assert_eq!(word(&cleared, "DSPCOUNT"), !0o23 & 0o77777, "DSPCOUNT is -VD1");
}

/// Pinball's cost in the interrupts and in the DSKY job, measured with the keys that cost most: a
/// V35, a decimal display of three registers (V06 N36's ENTER), five-digit loads and their ENTERs,
/// and a monitor's tick (V16 N36), which also redisplays the verb and noun. In an interrupt a key
/// only queues (KEYRUPT1 to RESUME) and a tick only counts (PINT4 to RESUME); the work is the job's,
/// PINCALL (PINJKEY) to PINRTN, and PINSHOW to PINRTN once the noun hook has said yes, whose bound is their
/// runtime/interface.moon entries (2800 mct: an interrupt the job takes in a call counts here too). docs/runtime.md section 6 quotes the worst; a change that
/// makes one more must change the doc.
#[test]
fn pinballs_worst_key_and_tick() {
    const KEY_MCT: u64 = 85;
    const TICK_MCT: u64 = 89;
    const JOB_MCT: u64 = 2800;
    let Some(program) = Program::assemble("pinball") else { return };
    let worst = |keys: &str, from: &str, to: &str| {
        // A call that answers nothing ends the job (PJMORE), where the next start calls again.
        let ends = |label: &str| label == to || (to == "PINRTN" && label == "ENDOFJOB");
        let script = Script::for_seconds(6.0)
            .keys(&parse_keys(keys).unwrap(), harness::dsky::KEY_INTERVAL)
            .point(from)
            .point(to)
            .point("ENDOFJOB");
        let observation = program.run(&script).unwrap();
        assert!(observation.restarts.is_empty(), "{:?}", observation.restarts);
        let hits = &observation.hits;
        let spans: Vec<u64> = hits
            .windows(2)
            .filter(|w| w[0].label == from && ends(&w[1].label))
            .map(|w| (w[1].cycle - w[0].cycle) - (w[1].timers - w[0].timers))
            .collect();
        assert!(!spans.is_empty(), "no {from} reached {to}: {hits:?}");
        spans.into_iter().max().unwrap()
    };
    let keys = ["V35E", "V06N36E", "V21N09E12345E", "V25N09E11111E22222E33333E"];
    let worst_of = |from: &str, to: &str| keys.map(|keys| worst(keys, from, to)).into_iter().max().unwrap();
    let key = worst_of("KEYRUPT1", "RESUME");
    let show = ["V06N36E", "V16N36E", "V21N09E12345E"].map(|keys| worst(keys, "PINSHOW", "PINRTN"));
    let job = worst_of("PINCALL", "PINRTN")
        .max(worst("V16N36E", "PINCALL", "PINRTN"))
        .max(show.into_iter().max().unwrap());
    let tick = worst("V16N36E", "PINT4", "RESUME");
    eprintln!("pinball: worst key {key} MCT and tick {tick} MCT in the interrupts, {job} MCT in the job");
    assert!(key <= KEY_MCT, "a key took {key} MCT in KEYRUPT1, more than {KEY_MCT}");
    assert!(tick <= TICK_MCT, "a tick took {tick} MCT in PINT4, more than {TICK_MCT}");
    assert!(job <= JOB_MCT, "a call took {job} MCT in the DSKY job, more than {JOB_MCT}");
}

/// A burst of ENTERs at the crew's least gap (20 cs) gets one display round per 96 cs: a key's
/// answer takes the display slot (PJTAKE) only when no round has run in the last 96 cs, and else
/// waits in ENTDUE for the slot's start (PJGIVE). The load check charges the DSKY job one round
/// each slot on that (load.md 15). A round is the job's noun hook, DSKYNOUN here: pinball's own
/// labels are in bank 40, where yaAGC's breakpoints don't stop.
#[test]
fn a_burst_of_enters_gets_one_display_round_each_slot() {
    const SLOT_CS: f64 = 96.0;
    const ENTERS: usize = 6;
    let Some(program) = Program::assemble("pinball") else { return };
    let keys = parse_keys("V06N36EEEEEE").unwrap();
    let script = Script::for_seconds(7.5)
        .point("DSKYNOUN")
        .keys(&keys, harness::dsky::KEY_INTERVAL);
    let observation = program.run(&script).unwrap();
    assert!(observation.restarts.is_empty(), "{:?}", observation.restarts);
    let at: Vec<u64> = observation.hits.iter().map(|h| h.cycle).collect();
    let gaps: Vec<u64> = at.windows(2).map(|w| w[1] - w[0]).collect();
    eprintln!("burst: rounds at {at:?} MCT, {gaps:?} apart");
    // Each ENTER is answered with its round, the first at once.
    assert_eq!(at.len(), ENTERS, "{:?}", observation.hits);
    #[allow(clippy::cast_precision_loss)]
    let last_key = cycles(harness::dsky::FIRST_KEY + harness::dsky::KEY_INTERVAL * (keys.len() - 1) as f64);
    let first_enter = cycles(harness::dsky::FIRST_KEY + harness::dsky::KEY_INTERVAL * (keys.len() - ENTERS) as f64);
    assert!(at[0] - first_enter < cycles(0.05), "the first ENTER waited: {at:?}");
    // The rest come faster than the slot, so they wait for it, one round each slot.
    assert!(at[ENTERS - 1] > last_key, "{at:?}");
    for gap in gaps {
        assert!(
            gap >= cycles(SLOT_CS / 100.0),
            "two rounds {gap} MCT apart, under {SLOT_CS} cs: {at:?}"
        );
        // At most two ticks (24 cs) late, and the job's start after it: the count runs out on one
        // tick and the next starts the job (PT4SLOT).
        assert!(
            gap <= cycles((SLOT_CS + 26.0) / 100.0),
            "a round waited {gap} MCT, over a slot and two ticks: {at:?}"
        );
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

/// Every label `runtime/interface.moon` names is in the runtime, and every code symbol has an entry.
/// The routines the program template defines (`AGREE`, `LIMIT`, `EXIT`) are the compiler's, and
/// every compiled program assembles them. tests/costs.rs checks the costs.
#[test]
fn the_interface_matches_the_runtime() {
    let interface = interface();
    let Some(program) = Program::assemble("latch") else { return };
    let symbols = symbols(&program.rope.listing);
    // Every symbol the runtime (not the program) defines is in the listing with the kind the
    // compiler gives it, which for each label of the interface is code.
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
        assert_eq!(interface.call(symbol).is_some(), kind == 'F', "{symbol}");
    }
}

/// Each constant the compiler names in the runtime's fixed-fixed pool instead of copying it into
/// a bank (`compiler::banks::runtime_constants`, proposal memory 3.5) is a word in fixed-fixed
/// (04000 to 07777, which every bank reaches) holding that value.
#[test]
fn the_runtime_constants_the_compiler_names_are_in_fixed_fixed() {
    let Some(program) = Program::assemble("latch") else { return };
    let mut defined = std::collections::HashMap::new();
    // A listing line that assembles a word: `001286,000034:    4457           00011        R2D1 …`.
    for line in program.rope.listing.lines() {
        let Some((_, rest)) = line.split_once(':') else { continue };
        let tokens: Vec<&str> = rest.split_whitespace().collect();
        if let [address, word, label, ..] = tokens.as_slice()
            && let (Ok(address), Ok(word)) = (u16::from_str_radix(address, 8), u16::from_str_radix(word, 8))
        {
            defined.insert(*label, (address, word));
        }
    }
    let constants = compiler::banks::runtime_constants();
    assert!(constants.len() > 50, "only {} constants", constants.len());
    for (&value, &label) in constants {
        let Some(&(address, word)) = defined.get(label) else {
            panic!("the runtime's listing assembles no word labelled {label}")
        };
        assert!(
            (0o4000..0o10000).contains(&address),
            "{label} is at {address:o}, not in fixed-fixed"
        );
        assert_eq!(word, value, "{label} holds {word:o}, not {value:o}");
    }
}

/// The program's erasable the compiler counts, `agc::runtime::PROGRAM_ERASABLE`, is what the
/// runtime leaves it: from `END-UE` up to `LST1`, the first word of E3; and of switched erasable,
/// what `agc::runtime::SWITCHED_ERASABLE` says.
#[test]
fn the_programs_erasable_is_what_the_runtime_leaves() {
    let Some(program) = Program::assemble("latch") else { return };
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
    // And nothing of the switched erasable the program has (agc::runtime::SWITCHED_ERASABLE): in
    // the table, bank n's words are En,1400 to En,1777.
    let switched: Vec<&&str> = tokens
        .iter()
        .filter(|t| {
            let Some((bank, at)) = t.strip_prefix('E').and_then(|t| t.split_once(',')) else {
                return false;
            };
            let (Ok(bank), Ok(at)) = (bank.parse::<u8>(), u16::from_str_radix(at, 8)) else {
                return false;
            };
            agc::runtime::SWITCHED_ERASABLE.iter().any(|&(b, first, words)| {
                let first = first - 0o400 * u16::from(b) + 0o1400;
                b == bank && (first..first + u16::try_from(words).unwrap()).contains(&at)
            })
        })
        .collect();
    assert!(
        switched.is_empty(),
        "the runtime takes switched erasable the program has: {switched:?}"
    );
    // Pinball's words are the rest of E7.
    assert_eq!(value("VERBREG"), "E7,1661");
}

/// yaAGC's alarm bits in channel 077.
const RUPT_LOCK: u16 = 0o10;
const NIGHT_WATCHMAN: u16 = 0o20;

/// The margin `m` of the load check's alarm windows (docs/proposals/load.md 9.1): what the probes'
/// sync to the scaler and their poll of channel 016 may add.
const MARGIN_MS: f64 = 1.0;

/// Runs `name` (rupt-lock or watchman), doing `action` `ms` past the first arrival at `sync`,
/// and returns its restarts' alarms: `None` for a GOJAM, the channel 077 bits for an alarm.
fn probe(name: &str, sync: &str, ms: f64, action: Action) -> Option<Vec<Option<u16>>> {
    let when = When::Reached {
        labels: vec![sync.to_string()],
        hit: 1,
        after: cycles(ms / 1000.0),
    };
    let script = Script::to_exit().max_seconds(3.0).at(when, action);
    let observation = run(name, &script)?;
    assert!(observation.exit.is_some(), "{observation:#?}");
    Some(observation.restarts.iter().map(|restart| restart.alarm).collect())
}

const RELEASE: Action = Action::Inject { channel: 0o16, value: 1 };

/// The Rupt Lock's window (load.md 9.1): from its set at phase 0400, 140 ms with no interrupt
/// instruction trips it. A stretch released `m` short of that doesn't.
#[test]
fn the_rupt_lock_trips_on_140_ms_without_an_interrupt() {
    let Some(under) = probe("rupt-lock", "RLSYNC", 140.0 - MARGIN_MS, RELEASE) else {
        return;
    };
    assert_eq!(under, []);
    let Some(over) = probe("rupt-lock", "RLSYNC", 140.0, RELEASE) else {
        return;
    };
    assert_eq!(over, [Some(RUPT_LOCK)]);
}

/// A GOJAM in a stretch (load.md 9.1, check 1): it clears the pending interrupt, and interrupts
/// come next at the restart's window, `restart.to_window` and at most 1 cs later. A stretch the
/// check allows, `G = 100 ms` from the set and 2464 mct, cut at its end, doesn't trip the alarm.
/// One cut 136 ms from the set does: the window's T3RUPT, which comes at a fixed scaler phase
/// in this probe, is then past the check at 140 ms. (Here it flips between 134.5 and 135 ms.)
#[test]
fn a_gojam_in_a_stretch_leaves_the_rupt_lock_to_the_restart_window() {
    let bound = 100.0 + 2464.0 * 1000.0 / harness::oracle::CYCLES_PER_SECOND;
    let Some(cut) = probe("rupt-lock", "RLSYNC", bound, Action::Gojam) else {
        return;
    };
    assert_eq!(cut, [None]);
    let Some(late) = probe("rupt-lock", "RLSYNC", 136.0, Action::Gojam) else {
        return;
    };
    assert_eq!(late, [None, Some(RUPT_LOCK)]);
}

/// The Night Watchman's window (load.md 9.2): from its set at phase 04000, 640 ms with no access
/// to NEWJOB trips it, with interrupts running. A run released `m` short of that doesn't, with
/// 1 ms more for the interrupts that may hold off the poll's access once released: T4RUPT's
/// display pass and DOWNRUPT, both every 20 ms, can come together there. (The load check counts
/// that preemption in a watch run's time.)
#[test]
fn the_night_watchman_trips_on_640_ms_without_newjob() {
    const POLL_MS: f64 = 1.0;
    let Some(under) = probe("watchman", "WMSYNC", 640.0 - MARGIN_MS - POLL_MS, RELEASE) else {
        return;
    };
    assert_eq!(under, []);
    let Some(over) = probe("watchman", "WMSYNC", 640.0, RELEASE) else {
        return;
    };
    assert_eq!(over, [Some(NIGHT_WATCHMAN)]);
}

/// The landing radar (hardware.agc): LRREQ asks and refuses a second request while the first is in
/// flight, RADARUPT's handler RADAREAD keeps the reading, and its run, RADAREAD to NOQRSM (where
/// KEYRUPT1's RESUME goes on), fits the 70 mct that runtime/interface.moon's stub interrupt allows
/// past the lead-in.
#[test]
fn radaread_keeps_the_reading_a_request_asked_for() {
    const RADAREAD_MCT: u64 = 70;
    let radar = Radar {
        velocity: [None; 3],
        range: Some(476),
        discretes: Some(0o40),
    };
    let script = ["ASKED", "AGAIN", "LRSTAT", "LRCOUNT", "LRSEL", "LR33", "LRPOSJ"]
        .iter()
        .fold(Script::to_exit().with_radar(radar), |script, symbol| script.read(*symbol))
        .point("RADAREAD")
        .point("NOQRSM");
    let Some(observation) = run("lr", &script) else { return };
    assert!(observation.exit.is_some(), "never reached EXIT: {observation:#?}");
    assert!(observation.restarts.is_empty(), "{:?}", observation.restarts);
    let value = |symbol| observation.value(symbol).unwrap().bits();
    assert_ne!(value("ASKED"), 0, "the first request was refused");
    assert_eq!(value("AGAIN"), 0, "a second request went out while the first was in flight");
    // A reading is in: select 7, the range, with channel 33 as the radar gave it (RADAREAD judges
    // nothing), and the antenna commanded to position 2.
    assert_eq!(["LRSTAT", "LRCOUNT", "LRSEL", "LRPOSJ"].map(value), [1, 476, 7, 0o10000]);
    assert_eq!(value("LR33") & 0o760, 0o40, "channel 33's radar bits");
    let hits = &observation.hits;
    let spans: Vec<u64> = hits
        .windows(2)
        .filter(|w| w[0].label == "RADAREAD" && w[1].label == "NOQRSM")
        .map(|w| (w[1].cycle - w[0].cycle) - (w[1].timers - w[0].timers))
        .collect();
    assert_eq!(spans.len(), 1, "{hits:?}");
    eprintln!("RADAREAD to NOQRSM: {} MCT", spans[0]);
    assert!(
        spans[0] <= RADAREAD_MCT,
        "RADAREAD took {} MCT, more than {RADAREAD_MCT}",
        spans[0]
    );
}

/// A restart clears channel 12: RSTHW2 sets the antenna's bit 13 again from LRPOSJ before any job
/// runs, so a GOJAM while MAIN waits for its reading leaves the antenna commanded to position 2.
#[test]
fn a_restart_keeps_the_antenna_commanded() {
    let radar = Radar {
        velocity: [None; 3],
        range: Some(476),
        discretes: Some(0o40),
    };
    let gojam = cycles(0.05);
    let script = Script::for_seconds(0.3)
        .with_radar(radar)
        .point("LRWAIT")
        .point("MAIN")
        .at(When::Cycle(gojam), Action::Gojam);
    let Some(observation) = run("lr", &script) else { return };
    assert_eq!(observation.restarts.len(), 1, "{:?}", observation.restarts);
    let restart = observation.restarts[0].cycle;
    let waited = observation
        .hits
        .iter()
        .any(|hit| hit.label == "LRWAIT" && hit.cycle < restart);
    assert!(waited, "MAIN wasn't waiting when the GOJAM came: {:?}", observation.hits);
    let rerun = observation
        .hits
        .iter()
        .find(|hit| hit.label == "MAIN" && hit.cycle > restart)
        .map_or(u64::MAX, |hit| hit.cycle);
    let relatched = observation
        .writes_to(0o12)
        .any(|write| write.cycle > restart && write.cycle < rerun && write.value & 0o10000 != 0);
    let writes: Vec<_> = observation.writes_to(0o12).collect();
    assert!(
        relatched,
        "no channel 12 write with bit 13 between the GOJAM and MAIN: {writes:?}"
    );
}

/// The downlist (downlink.agc): a word pair every 20 ms, 99 pairs a list from the ID, the word
/// order code 0 for the ID and TIME2/TIME1 alone, the runtime's words in their LMDSASDL slots, and
/// the list again from its ID after a restart, with DOWNRUPT on through the GOJAM. Its run,
/// DODOWNTM to NOQRSM, fits DOWNRUPT's cost in runtime/interface.moon with the lead-in and resume
/// the stub's allows (43 mct: 113 less RADAREAD's 70).
#[test]
fn the_downlist_sends_the_runtime_s_words_every_20_ms() {
    const LEAD_IN_AND_RESUME_MCT: u64 = 43;
    let gojam = cycles(2.5);
    let symbols = ["REDOCTR", "FAILREG", "STATE", "DSPTAB"];
    let script = symbols
        .iter()
        .fold(Script::for_seconds(5.0), |script, symbol| script.read(*symbol))
        .point("DODOWNTM")
        .point("NOQRSM")
        .at(When::Cycle(gojam), Action::Gojam);
    let Some(observation) = run("t5", &script) else { return };
    assert_eq!(observation.restarts.len(), 1, "{:?}", observation.restarts);
    let value = |symbol| observation.value(symbol).unwrap().bits();
    let pairs = downlist::pairs(&observation);
    // Every 20 ms from the start (patch 0034), each a little after its request: later when
    // T4RUPT and T5RUPT, on the same 20 ms, run first. The first waits for the fresh start.
    let period = cycles(1.0) / 50;
    for pair in &pairs[1..] {
        let late = (pair.cycle + 100) % period;
        assert!(late < 600, "a pair {late} cycles late at {}", pair.cycle);
    }
    assert!(
        pairs.len() as u64 >= observation.cycles / period,
        "a DOWNRUPT lost: {} pairs",
        pairs.len()
    );
    let lists = downlist::lists(&pairs);
    // The list before the restart, the one it cut, and the one after it.
    assert_eq!(lists.len(), 3, "{pairs:?}");
    assert!(lists[1].len() < downlist::SLOTS);
    for list in [lists[0], lists[2]] {
        assert_eq!(list.len(), downlist::SLOTS);
        for (slot, pair) in list.iter().enumerate() {
            assert_eq!(pair.order, !matches!(slot, 0 | 49), "slot {slot}'s word order: {pair:?}");
        }
        // TIME2/TIME1, in centiseconds from the start.
        let time = list[49];
        let cs = u64::from(time.words[0]) << 14 | u64::from(time.words[1]);
        assert!(
            cs.abs_diff(time.cycle / cycles(0.01)) <= 1,
            "TIME2/TIME1 {cs} cs at {}",
            time.cycle
        );
        // Channels 32 and 33 as yaAGC starts them, nothing pressed or held; 13 with the order bit.
        assert_eq!(list[92].words[0], 0o77777, "channel 32");
        assert_ne!(list[90].words[0] & 0o100, 0, "channel 13");
        for slot in (1..=98).filter(|s| {
            ![
                28, 35, 36, 37, 38, 39, 43, 44, 45, 46, 47, 48, 49, 60, 61, 85, 86, 89, 90, 91, 92,
            ]
            .contains(s)
        }) {
            assert_eq!(list[slot].words, [0, 0], "slot {slot}");
        }
    }
    // The list after the restart, from its ID at the first DOWNRUPT after the GOJAM.
    let restart = observation.restarts[0].cycle;
    let first = pairs.iter().position(|p| p.cycle > restart).unwrap();
    assert_eq!(pairs[first].words, downlist::ID, "the first pair after the restart");
    let after = lists[2];
    assert!(after[0].cycle > restart);
    assert_eq!(after[28].words, [value("REDOCTR"), value("FAILREG")]);
    assert_eq!(after[60].words, [value("REDOCTR"), value("FAILREG")]);
    assert_eq!(after[37].words[0], value("STATE"));
    assert_eq!(after[43].words[0], value("DSPTAB"));
    // Each run, DODOWNTM to NOQRSM, the counters' increments aside.
    let hits = &observation.hits;
    let spans: Vec<u64> = hits
        .windows(2)
        .filter(|w| w[0].label == "DODOWNTM" && w[1].label == "NOQRSM")
        .filter(|w| !(w[0].cycle..w[1].cycle).contains(&restart))
        .map(|w| (w[1].cycle - w[0].cycle) - (w[1].timers - w[0].timers))
        .collect();
    // All but one the GOJAM may cut before its NOQRSM, which then pairs with the next run's.
    assert!(spans.len() + 1 >= pairs.len(), "{} runs, {} pairs", spans.len(), pairs.len());
    let longest = spans.iter().copied().max().unwrap();
    let cost = interface().handler(Rupt::Down).cost.base.get();
    eprintln!("DODOWNTM to NOQRSM: at most {longest} MCT");
    assert!(
        longest + LEAD_IN_AND_RESUME_MCT <= cost,
        "DOWNRUPT took {longest} MCT, more than {cost} less {LEAD_IN_AND_RESUME_MCT}"
    );
}
