//! One test per yaAGC patch (`scripts/yaagc-patches/`), each of which fails without its patch.
//! The programs are hand-written assembly in `tests/agc/`, so they don't depend on the compiler.

use std::{
    path::Path,
    time::{Duration, Instant},
};

use harness::{Action, Observation, Oracle, Rope, Script, Toolchain, When, WorkDir, YaAgc, debugger::Debugger, oracle::cycles};

const SKIP_AGC_ENV: &str = "MOONSHOT_SKIP_AGC";

/// Assembles `tests/agc/<name>.agc` and runs it, or returns `None` when the tools are missing and
/// `MOONSHOT_SKIP_AGC=1` is set.
fn run(name: &str, script: &Script) -> Option<Observation> {
    let (toolchain, rope, mut dir) = assemble(name)?;
    match YaAgc::new(toolchain).run(&rope, script) {
        Ok(observation) => Some(observation),
        Err(e) => panic!("{e:#}\n(files kept in {})", dir.keep().display()),
    }
}

/// Assembles `tests/agc/<name>.agc`, or returns `None` when the tools are missing and
/// `MOONSHOT_SKIP_AGC=1` is set.
fn assemble(name: &str) -> Option<(Toolchain, Rope, WorkDir)> {
    let toolchain = match Toolchain::locate() {
        Ok(toolchain) => toolchain,
        Err(_) if std::env::var_os(SKIP_AGC_ENV).is_some_and(|v| v == "1") => return None,
        Err(e) => panic!("{e:#}\n\nTo skip the tests that need yaAGC, set {SKIP_AGC_ENV}=1."),
    };
    let path = Path::new(env!("CARGO_MANIFEST_DIR"))
        .join("tests/agc")
        .join(format!("{name}.agc"));
    let source = std::fs::read_to_string(&path).unwrap();
    let mut dir = WorkDir::new(name).unwrap();
    match toolchain.assemble(&source, &dir, name) {
        Ok(rope) => Some((toolchain, rope, dir)),
        Err(e) => panic!("{e:#}\n(files kept in {})", dir.keep().display()),
    }
}

/// Patch 1, `info cycles`: three 2-MCT instructions take exactly 6 MCTs.
#[test]
fn info_cycles_counts_mcts() {
    let script = Script::to_exit().point("FROM").point("TO");
    let Some(observation) = run("timing", &script) else { return };
    assert_eq!(observation.cycles_between("FROM", "TO"), Some(6), "{observation:#?}");
    assert_eq!(observation.exit, Some(observation.cycles));
}

/// Patch 1, `until-cycle`: a run that never reaches EXIT stops at the requested AGC time.
#[test]
fn until_cycle_stops_at_the_cycle() {
    let script = Script::to_exit();
    let script = Script {
        max_cycles: 1000,
        ..script
    };
    let Some(observation) = run("spin", &script) else { return };
    assert_eq!(observation.exit, None);
    assert!(
        (1000..1003).contains(&observation.cycles),
        "stopped at {}",
        observation.cycles
    );
}

/// Patch 2, `--fast`: 30 s of AGC time passes in well under 30 s, and the AGC's own clock
/// (TIME1, counting 10 ms ticks) still says 30 s.
#[test]
fn fast_runs_ahead_of_real_time_without_changing_agc_time() {
    let script = Script::to_exit().max_seconds(30.0).read("TIME1");
    let start = Instant::now();
    let Some(observation) = run("spin", &script) else { return };
    let elapsed = start.elapsed();
    assert!(elapsed < Duration::from_secs(10), "30 AGC seconds took {elapsed:?}");
    assert_eq!(observation.cycles, cycles(30.0));
    let ticks = observation.value("TIME1").unwrap().bits();
    assert!(ticks.abs_diff(3000) <= 2, "TIME1 = {ticks}, expected about 3000");
}

/// Patch 3, `gojam`: a forced restart at READY boots the program a second time.
#[test]
fn gojam_restarts_at_the_instruction() {
    let script = Script::to_exit().read("BOOTS").at(
        When::Point {
            label: "READY".into(),
            hit: 1,
        },
        Action::Gojam,
    );
    let Some(observation) = run("restart", &script) else { return };
    assert_eq!(observation.value("BOOTS").unwrap().as_i16(), 2);
    assert_eq!(observation.restarts.len(), 1, "{observation:#?}");
    assert_eq!(observation.restarts[0].alarm, None);
    let first_ready = observation.hits[0].cycle;
    assert!(observation.restarts[0].cycle - first_ready <= 3);
}

/// Patch 3 (the GOJAM sequence as a function) and patch 4 (the alarm in the I/O log): a rupt
/// lock alarm restarts the program, and the observation says why.
#[test]
fn hardware_alarm_restarts_with_its_cause() {
    let script = Script::to_exit().read("BOOTS");
    let Some(observation) = run("hang", &script) else { return };
    assert_eq!(observation.value("BOOTS").unwrap().as_i16(), 2);
    assert_eq!(observation.restarts.len(), 1, "{observation:#?}");
    let alarm = observation.restarts[0].alarm.expect("the alarm's channel 077 bits");
    assert_eq!(alarm, 0o10, "channel 077 = {alarm:o}, expected only RUPT LOCK");
}

/// Patch 4, `inject`: a key code on channel 015 raises KEYRUPT1, whose handler stores it.
#[test]
fn inject_raises_keyrupt() {
    let script = Script::to_exit().read("KEYVAL").at(
        When::Point {
            label: "WAIT".into(),
            hit: 1,
        },
        Action::Inject {
            channel: 0o15,
            value: 0o21,
        },
    );
    let Some(observation) = run("keys", &script) else { return };
    assert_eq!(observation.value("KEYVAL").unwrap().bits(), 0o21);
}

/// Inject at a cycle count rather than at a point.
#[test]
fn inject_at_a_cycle() {
    let script = Script::to_exit().read("KEYVAL").at(
        When::Cycle(5000),
        Action::Inject {
            channel: 0o15,
            value: 0o7,
        },
    );
    let Some(observation) = run("keys", &script) else { return };
    assert_eq!(observation.value("KEYVAL").unwrap().bits(), 0o7, "{}", observation.transcript);
    assert!(observation.exit.unwrap() > 5000);
}

/// Patch 4, `--io-log`: the program's write of 012345 to channel 010 is logged at its cycle.
#[test]
fn io_log_records_output_writes() {
    let script = Script::to_exit()
        .point("WROTE")
        .at(When::Cycle(2000), Action::Inject { channel: 0o15, value: 1 });
    let Some(observation) = run("keys", &script) else { return };
    let writes: Vec<_> = observation.writes_to(0o10).collect();
    assert_eq!(writes.len(), 1, "{:?}", observation.io);
    assert_eq!(writes[0].value, 0o12345);
    assert!(
        observation.transcript.contains(" bytes.\nReset."),
        "the transcript keeps only the log's length"
    );
    let wrote = observation.hits.iter().find(|hit| hit.label == "WROTE").unwrap().cycle;
    assert!(
        writes[0].cycle <= wrote && wrote - writes[0].cycle <= 2,
        "write at {}, WROTE at {wrote}",
        writes[0].cycle
    );
}

/// Patch 6: a GOJAM just after an INDEX doesn't index the first instruction of the restart.
#[test]
fn gojam_drops_a_pending_index() {
    let script = Script::to_exit().read("BOOTS").read("OTHER").at(
        When::Point {
            label: "READY".into(),
            hit: 1,
        },
        Action::Gojam,
    );
    let Some(observation) = run("indexed", &script) else { return };
    assert_eq!(
        observation.value("OTHER").unwrap().as_i16(),
        0,
        "the INDEX outlived the GOJAM"
    );
    assert_eq!(observation.value("BOOTS").unwrap().as_i16(), 2);
}

/// Patch 7: a breakpoint is reported once an arrival, even when a timer ticks just as its
/// instruction is about to run.
#[test]
fn a_timer_tick_does_not_repeat_a_breakpoint() {
    let chain: Vec<String> = (1..=16).map(|link| format!("C{link}")).collect();
    let script = chain
        .iter()
        .fold(Script::to_exit(), |script, link| script.point(link.clone()));
    let Some(observation) = run("ticks", &script) else { return };
    let stops: Vec<_> = observation.hits.iter().map(|hit| &hit.label[..]).collect();
    let expected: Vec<_> = chain.iter().map(String::as_str).chain(["EXIT"]).collect();
    assert_eq!(stops, expected);
}

/// Patch 8: `info cycles` reports the timers' MCTs, so code is timed without the tick that fell
/// in it. The chain C1 to C16 is fifteen one-MCT `TCF`s, and TIME5 ticks part of the way down.
#[test]
fn timing_code_leaves_out_the_timers() {
    let script = Script::to_exit().point("C1").point("C16");
    let Some(observation) = run("ticks", &script) else { return };
    assert_eq!(observation.cycles_between("C1", "C16"), Some(16), "{observation:#?}");
    assert_eq!(observation.code_cycles_between("C1", "C16"), Some(15), "{observation:#?}");
}

/// Patch 9: the debugger answers a command as soon as it reads it. yaAGC slept 10 ms each time it
/// found no line waiting, and its stdin reader as long again, so 500 commands took over 5 s. They
/// take about 50 ms now; the limit leaves room for a slow CI runner.
#[test]
fn the_debugger_answers_at_once() {
    let Some((toolchain, rope, _dir)) = assemble("spin") else {
        return;
    };
    let mut debugger = Debugger::start(&toolchain.yaagc, &rope.path, None, Duration::from_secs(30)).unwrap();
    let start = Instant::now();
    for _ in 0..500 {
        debugger.command("info cycles").unwrap();
    }
    let elapsed = start.elapsed();
    debugger.quit().unwrap();
    assert!(elapsed < Duration::from_millis(2500), "500 commands took {elapsed:?}");
}

/// A batch bigger than both pipes hold: yaAGC answers its first lines while the harness is still
/// writing the last, so the harness must read as it writes, or each waits on the other for good.
#[test]
fn a_batch_larger_than_the_pipes_is_answered() {
    let Some((toolchain, rope, _dir)) = assemble("spin") else {
        return;
    };
    let mut debugger = Debugger::start(&toolchain.yaagc, &rope.path, None, Duration::from_secs(30)).unwrap();
    let commands = vec!["info cycles"; 20_000];
    let answers = debugger.commands(&commands).unwrap();
    debugger.quit().unwrap();
    assert_eq!(answers.len(), commands.len());
    assert!(
        answers.iter().all(|answer| answer.starts_with("cycles = ")),
        "{:?}",
        &answers[..3]
    );
}

/// Patch 12, `trace`: a traced run lists each instruction as it is about to run, with its cycle
/// and address, and a run told to stop at a cycle inside an instruction stops at the next one
/// listed: the sweep's GOJAMs come at the instructions the trace lists.
#[test]
fn trace_lists_each_instruction() {
    let script = Script::to_exit().point("FROM").point("TO").traced();
    let Some(observation) = run("timing", &script) else { return };
    let from = observation.hits.iter().find(|hit| hit.label == "FROM").unwrap().cycle;
    let at = observation
        .trace
        .iter()
        .position(|step| step.cycle == from)
        .expect("FROM is traced");
    // CA ONE, AD ONE, TS X, then TO: one instruction every 2 MCTs, at consecutive addresses.
    let steps = &observation.trace[at..at + 4];
    assert!(
        steps
            .iter()
            .zip(0..)
            .all(|(step, i)| step.cycle == from + 2 * i && step.place.z == steps[0].place.z + i as u16 && step.place.bank == 0),
        "{steps:?}"
    );

    let inside = Script {
        max_cycles: from + 1,
        ..Script::to_exit()
    };
    let Some(stopped) = run("timing", &inside) else { return };
    assert_eq!(stopped.cycles, from + 2, "a stop inside an instruction comes at the next one");
}

/// What the debugger can show of the AGC: all of erasable (every bank, so the timers and
/// counters), the I/O channels, the interrupt requests, the registers and the cycle counts.
fn agc_state(debugger: &mut Debugger) -> Vec<String> {
    debugger
        .commands(&[
            "x/2048xh 0",
            "info channels",
            "info interrupts",
            "info all-registers",
            "info cycles",
        ])
        .unwrap()
}

/// Runs that leave behind what a reset must clear, each with trace on: (what it ends in, the
/// program, its debugger commands).
const DIRTY: &[(&str, &str, &[&str])] = &[
    ("a pad load", "restart", &["poke 260 12345", "poke 3777 77777"]),
    ("an alarm", "hang", &["trace", "until-cycle 30000", "run"]),
    (
        "a GOJAM",
        "restart",
        &["trace", "break READY", "run", "gojam", "delete", "until-cycle 3000", "cont"],
    ),
    (
        "a key press",
        "keys",
        &[
            "trace",
            "break WAIT",
            "run",
            "inject 15 21",
            "delete",
            "until-cycle 3000",
            "cont",
        ],
    ),
    (
        "an interrupt pending",
        "keys",
        &["trace", "break WAIT", "run", "inject 15 21"],
    ),
    (
        "a stop inside an interrupt",
        "keys",
        &[
            "trace",
            "break WAIT",
            "run",
            "inject 15 21",
            "delete",
            "break KEYRUPT",
            "cont",
        ],
    ),
    (
        "a stop partway with an interrupt requested",
        "hang",
        &["trace", "until-cycle 5000", "run"],
    ),
    (
        "a stop inside an interrupt with marks on",
        "marks",
        &[
            "trace",
            "mark-file marks.txt",
            "mark-word CURWORD",
            "marks on",
            "break TOP",
            "run",
            "inject 15 21",
            "delete",
            "break KEYRUPT",
            "cont",
        ],
    ),
];

/// The marks each rope's runs log, in `marks.txt` beside it: where it starts, its `EXIT` and
/// its `KEYRUPT` if it has one, and, in `marks.agc`, its loop's.
fn mark_file(name: &str, dir: &Path) {
    let mut labels = vec!["GOJAM", "EXIT"];
    if matches!(name, "keys" | "marks") {
        labels.push("KEYRUPT");
    }
    if name == "marks" {
        labels.extend(["TOP", "M4", "M5", "M6"]);
    }
    let text: String = labels.iter().enumerate().map(|(i, label)| format!("{label} {i}\n")).collect();
    std::fs::write(dir.join("marks.txt"), text).unwrap();
}

/// The run each yaAGC makes after the dirty one: traced and marked, with a GOJAM at its first stop
/// (15000 MCTs, or a restart or EXIT before), and on to the next (a restart, EXIT or 30000 MCTs).
/// The GOJAM is the debugger's: DOWNRUPT comes every 20 ms (patch 32), so a program idling with
/// interrupts on never trips the Rupt Lock.
const CLEAN: &[&str] = &[
    "trace",
    "mark-file marks.txt",
    "marks on",
    "break GOJAM",
    "break EXIT",
    "until-cycle 15000",
    "run",
    "gojam",
    "until-cycle 30000",
    "cont",
    "delete",
];

fn lines(answers: &[String]) -> Vec<String> {
    answers.iter().flat_map(|a| a.lines()).map(str::to_owned).collect()
}

fn assert_same(what: &str, reused: &[String], fresh: &[String]) {
    let (reused, fresh) = (lines(reused), lines(fresh));
    for (reused, fresh) in reused.iter().zip(&fresh) {
        assert_eq!(reused, fresh, "{what}");
    }
    assert_eq!(reused.len(), fresh.len(), "{what}");
}

/// Patch 15, `reset`: after a run that ended in an alarm, a GOJAM, a key press, an interrupt
/// pending, a stop inside an interrupt or a stop partway, with trace on, or inside an interrupt
/// with marks on, `reset` puts erasable, the channels, the interrupts, the registers, the cycle
/// counts and patch 19's marks and counts back exactly as a fresh yaAGC has them; and the traced,
/// marked run after it is the fresh yaAGC's: the same answers, the same state at its end and the
/// same I/O log, instruction for instruction and mark for mark.
#[test]
fn reset_matches_a_fresh_yaagc() {
    for (dirt, name, commands) in DIRTY {
        let Some((toolchain, rope, _dir)) = assemble(name) else {
            return;
        };
        let what = |when: &str| format!("{name}, reset after {dirt}: {when}");
        let dir = rope.path.parent().unwrap();
        let log = |file: &str| std::fs::read_to_string(dir.join(file)).unwrap();
        mark_file(name, dir);
        let start = |io_log: &str| {
            Debugger::start(&toolchain.yaagc, &rope.path, Some(&dir.join(io_log)), Duration::from_secs(30)).unwrap()
        };

        let mut fresh = start("fresh.log");
        let fresh_start = agc_state(&mut fresh);
        let fresh_run = fresh.commands(CLEAN).unwrap();
        let fresh_end = agc_state(&mut fresh);
        fresh.command("reset fresh-after.log").unwrap();

        let mut reused = start("dirty.log");
        reused.commands(commands).unwrap();
        assert_ne!(agc_state(&mut reused), fresh_start, "{}", what("the run changed the AGC"));
        assert!(reused.command("reset reused.log").unwrap().contains("Reset."));
        assert_same(&what("at cycle 0"), &agc_state(&mut reused), &fresh_start);
        assert_same(&what("the run"), &reused.commands(CLEAN).unwrap(), &fresh_run);
        assert_same(&what("at the end of the run"), &agc_state(&mut reused), &fresh_end);
        reused.command("reset reused-after.log").unwrap();
        let (reused_log, fresh_log) = (log("reused.log"), log("fresh.log"));
        assert!(reused_log.contains(" @ "), "{}", what("the run is traced"));
        assert!(
            reused_log.lines().any(|l| l.starts_with("M ")),
            "{}",
            what("the run is marked")
        );
        assert_same(&what("the I/O log"), &[reused_log], &[fresh_log]);
    }
}

/// Patch 15, `reset`, through the harness: a rope's runs after the first reuse its yaAGC, and a
/// traced run after a traced one that ended in an alarm, a GOJAM, a key press, a stop inside an
/// interrupt or a stop partway is the run a fresh yaAGC makes, with the same I/O, steps,
/// restarts, breakpoint hits and timer cycles.
#[test]
fn reset_starts_the_run_again() {
    let at = |label: &str, action| {
        Script::to_exit().traced().at(
            When::Point {
                label: label.into(),
                hit: 1,
            },
            action,
        )
    };
    let key = Action::Inject {
        channel: 0o15,
        value: 0o21,
    };
    let dirty = [
        (
            "hang",
            Script {
                stop: None,
                max_cycles: 30000,
                ..Script::to_exit().traced()
            },
        ),
        ("restart", at("READY", Action::Gojam)),
        ("keys", at("WAIT", key)),
        (
            "keys",
            Script {
                stop: Some("KEYRUPT".into()),
                ..at("WAIT", key)
            },
        ),
        (
            "hang",
            Script {
                stop: None,
                max_cycles: 5000,
                ..Script::to_exit().traced()
            },
        ),
    ];
    for (name, dirty) in dirty {
        let Some((toolchain, rope, _dir)) = assemble(name) else {
            return;
        };
        let (_, fresh_rope, _fresh_dir) = assemble(name).unwrap();
        let yaagc = YaAgc::new(toolchain);
        let clean = Script {
            max_cycles: 30000,
            ..Script::to_exit().point("EXIT").traced()
        };
        let seen = |mut observation: Observation| {
            observation.transcript.clear();
            format!("{observation:#?}")
        };
        let dirtied = seen(yaagc.run(&rope, &dirty).unwrap());
        let reused = seen(yaagc.run(&rope, &clean).unwrap());
        assert_eq!(
            format!("{rope:?}").matches("1 idle yaAGCs").count(),
            1,
            "{name}: the runs share one yaAGC"
        );
        let fresh = seen(yaagc.run(&fresh_rope, &clean).unwrap());
        assert_ne!(dirtied, fresh, "{name} after {dirty:?}: the first run differs");
        let (reused, fresh) = ([reused], [fresh]);
        assert_same(&format!("{name} after {dirty:?}"), &reused, &fresh);
    }
}

/// A rope keeps its idle yaAGCs with their binary, and a run reuses only one of the binary it
/// asks for.
#[test]
fn a_run_reuses_only_its_own_yaagc() {
    let Some((toolchain, rope, dir)) = assemble("restart") else {
        return;
    };
    let copy = dir.path().join("yaAGC");
    std::fs::copy(&toolchain.yaagc, &copy).unwrap();
    let other = Toolchain {
        yaagc: copy,
        ..toolchain.clone()
    };
    let idle = || format!("{rope:?}");
    YaAgc::new(toolchain.clone()).run(&rope, &Script::to_exit()).unwrap();
    YaAgc::new(other.clone()).run(&rope, &Script::to_exit()).unwrap();
    assert!(idle().contains("2 idle yaAGCs"), "{}", idle());
    YaAgc::new(other).run(&rope, &Script::to_exit()).unwrap();
    YaAgc::new(toolchain).run(&rope, &Script::to_exit()).unwrap();
    assert!(idle().contains("2 idle yaAGCs"), "{}", idle());
}

/// Patch 18: a `BZF` or `BZMF` that jumps takes 1 MCT, and one that falls through 2. With its
/// `EXTEND`, 2 and 3.
#[test]
fn a_branch_that_falls_through_takes_one_more() {
    let labels = ["BZFJ", "BZFJT", "BZFF", "BZFFT", "BZMFJ", "BZMFJT", "BZMFF", "BZMFFT"];
    let script = labels.iter().fold(Script::to_exit(), |script, label| script.point(*label));
    let Some(observation) = run("branches", &script) else { return };
    for (from, to, mct) in [
        ("BZFJ", "BZFJT", 2),
        ("BZFF", "BZFFT", 3),
        ("BZMFJ", "BZMFJT", 2),
        ("BZMFF", "BZMFFT", 3),
    ] {
        assert_eq!(
            observation.cycles_between(from, to),
            Some(mct),
            "{from} to {to}: {observation:#?}"
        );
    }
    assert!(observation.exit.is_some(), "{observation:#?}");
}

/// The marks in `marks.agc`: M0 to M6 in its loop, and M7 in KEYRUPT1, T3V and T5V in the timer
/// vectors.
const MARKS: [&str; 10] = ["TOP", "M1", "M2", "M3", "M4", "M5", "M6", "KEYRUPT", "T3V", "T5V"];

/// MCTs from each loop mark to the next, counted by hand from `marks.agc`.
const LOOP: [(u32, u32, u64); 7] = [(0, 1, 7), (1, 2, 6), (2, 3, 7), (3, 4, 9), (4, 5, 7), (5, 6, 1), (6, 0, 1)];

/// Runs `marks.agc` with its marks and `script`.
fn run_marked(script: Script) -> Option<Observation> {
    let (toolchain, rope, mut dir) = assemble("marks")?;
    let file = rope.path.with_file_name("marks.txt");
    let text: String = MARKS.iter().enumerate().map(|(i, label)| format!("{label} {i}\n")).collect();
    std::fs::write(&file, text).unwrap();
    let script = script.marked(harness::Marks {
        file,
        word: Some("CURWORD".to_string()),
    });
    match YaAgc::new(toolchain).run(&rope, &script) {
        Ok(observation) => Some(observation),
        Err(e) => panic!("{e:#}\n(files kept in {})", dir.keep().display()),
    }
}

/// Each step from one loop mark to the next, outside interrupts: its marks and its MCTs less
/// those counter increments and interrupts took.
fn loop_steps(marks: &[harness::Mark]) -> Vec<(u32, u32, u64)> {
    let marks: Vec<_> = marks.iter().filter(|mark| mark.rupt.is_none()).collect();
    marks
        .windows(2)
        .map(|w| {
            let (a, b) = (w[0], w[1]);
            (
                a.index,
                b.index,
                (b.cycle - a.cycle) - (b.stolen - a.stolen) - (b.isr - a.isr),
            )
        })
        .collect()
}

/// The loop's steps, 40 times, then M0 once more, where its CCS leaves.
fn expected_steps() -> Vec<(u32, u32, u64)> {
    let mut steps: Vec<_> = (0..40).flat_map(|_| LOOP).collect();
    steps.pop();
    steps.push((6, 0, 1));
    steps
}

/// Patch 19: each arrival at a mark logs once, with the word, and with the time counter
/// increments and interrupts took; less those, each step costs what it does by hand, even across
/// the T3RUPT and T5RUPT the program asks for.
#[test]
fn marks_log_each_arrival_with_the_time_taken_from_it() {
    let Some(observation) = run_marked(Script::to_exit()) else {
        return;
    };
    let marks = &observation.marks;
    assert_eq!(loop_steps(marks), expected_steps(), "{marks:#?}");
    let words: Vec<_> = marks.iter().filter(|mark| mark.index == 1).map(|mark| mark.word).collect();
    assert_eq!(words, (0..40).rev().collect::<Vec<u16>>());
    for (index, rupt) in [(8, 3), (9, 2)] {
        let at: Vec<_> = marks.iter().filter(|mark| mark.index == index).collect();
        assert_eq!(at.len(), 1, "{marks:#?}");
        assert_eq!(at[0].rupt, Some(rupt));
    }
    let last = marks.last().unwrap();
    assert!(last.stolen > 0 && last.isr > 0, "{last:?}");
    assert!(
        marks
            .iter()
            .filter(|mark| mark.index == 5)
            .all(|mark| !mark.interrupts_allowed)
    );
    assert!(
        marks
            .iter()
            .filter(|mark| mark.index == 6)
            .all(|mark| mark.interrupts_allowed)
    );
}

/// Patch 19: KEYRUPT1 at each instruction boundary of one pass of the loop leaves every step the
/// same, once its time is taken out. Raised in the INHINT stretch, it waits for the RELINT, so
/// M4 to M5 sees none of it.
#[test]
fn an_interrupt_anywhere_leaves_every_step_the_same() {
    let Some(observation) = run_marked(Script::to_exit()) else {
        return;
    };
    let passes: Vec<_> = observation
        .marks
        .iter()
        .filter(|mark| mark.index == 0)
        .map(|mark| mark.cycle)
        .collect();
    for cycle in passes[20]..passes[21] {
        let script = Script::to_exit()
            .read("KEYVAL")
            .at(When::Cycle(cycle), Action::Inject { channel: 0o15, value: 1 });
        let Some(observation) = run_marked(script) else { return };
        let marks = &observation.marks;
        assert_eq!(observation.value("KEYVAL").unwrap().bits(), 1, "at {cycle}");
        assert_eq!(loop_steps(marks), expected_steps(), "KEYRUPT1 at {cycle}");
        let keyrupt = marks.iter().position(|mark| mark.index == 7).expect("KEYRUPT1 ran");
        assert_eq!(marks[keyrupt].rupt, Some(5));
        assert_ne!(marks[keyrupt - 1].index, 4, "at {cycle}: KEYRUPT1 came inside the INHINT");
        let isr = |index| {
            marks
                .iter()
                .filter(|mark| mark.index == index)
                .map(|mark| mark.isr)
                .collect::<Vec<_>>()
        };
        assert_eq!(isr(4), isr(5), "at {cycle}");
    }
}

/// Patch 19: a breakpoint at a mark stops there, and its `cont` doesn't log the mark again; a
/// reset forgets the marks.
#[test]
fn a_breakpoint_at_a_mark_logs_it_once() {
    let Some((toolchain, rope, mut dir)) = assemble("marks") else {
        return;
    };
    let file = rope.path.with_file_name("marks.txt");
    std::fs::write(&file, "TOP 0\n").unwrap();
    let yaagc = YaAgc::new(toolchain);
    let script = Script::to_exit().point("TOP").marked(harness::Marks { file, word: None });
    let observation = yaagc
        .run(&rope, &script)
        .unwrap_or_else(|e| panic!("{e:#}\n({})", dir.keep().display()));
    let hits: Vec<_> = observation
        .hits
        .iter()
        .filter(|hit| hit.label == "TOP")
        .map(|hit| hit.cycle)
        .collect();
    let marks: Vec<_> = observation.marks.iter().map(|mark| mark.cycle).collect();
    assert_eq!(hits.len(), 41);
    assert_eq!(marks, hits);
    // The same yaAGC, reset, runs the next.
    let observation = yaagc.run(&rope, &Script::to_exit()).unwrap();
    assert!(observation.marks.is_empty(), "{:?}", observation.marks);
}

/// Patch 21: a yaAGC whose stdin ends, with no `quit`, exits. A test process that dies leaves
/// its yaAGCs no one to quit them; without the patch they poll the closed stdin for good.
#[test]
fn a_yaagc_exits_once_its_stdin_ends() {
    let Some((toolchain, rope, _dir)) = assemble("spin") else {
        return;
    };
    let mut child = std::process::Command::new(&toolchain.yaagc)
        .current_dir(rope.path.parent().unwrap())
        .arg("--fast")
        .arg("--quiet")
        .arg("--port=0")
        .arg(&rope.path)
        .stdin(std::process::Stdio::piped())
        .stdout(std::process::Stdio::null())
        .stderr(std::process::Stdio::null())
        .spawn()
        .unwrap();
    drop(child.stdin.take());
    let start = Instant::now();
    while child.try_wait().unwrap().is_none() {
        if start.elapsed() > Duration::from_secs(10) {
            _ = child.kill();
            _ = child.wait();
            panic!("yaAGC still ran 10 s after its stdin ended");
        }
        std::thread::sleep(Duration::from_millis(20));
    }
}

/// Patch 22: KEYRUPT1 at each instruction of `resume_elsewhere.agc`'s loop sends its RESUME to
/// AWAY. TOP logs no mark after it, even when the interrupt came at TOP: the RESUME runs TC AWAY
/// there, not TOP's instruction.
#[test]
fn a_resume_that_runs_a_replaced_brupt_logs_no_mark_at_z() {
    let Some((toolchain, rope, mut dir)) = assemble("resume_elsewhere") else {
        return;
    };
    let file = rope.path.with_file_name("marks.txt");
    std::fs::write(&file, "TOP 0\nKEYRUPT 1\nAWAY 2\n").unwrap();
    let yaagc = YaAgc::new(toolchain);
    let mut seen = std::collections::BTreeSet::new();
    for cycle in 40..46 {
        let script = Script::to_exit()
            .at(When::Cycle(cycle), Action::Inject { channel: 0o15, value: 1 })
            .marked(harness::Marks {
                file: file.clone(),
                word: Some("SEEN".to_string()),
            });
        let observation = yaagc
            .run(&rope, &script)
            .unwrap_or_else(|e| panic!("{e:#}\n({})", dir.keep().display()));
        let marks: Vec<_> = observation.marks.iter().map(|mark| mark.index).collect();
        let keyrupt = marks.iter().position(|&index| index == 1).expect("KEYRUPT1 ran");
        assert_eq!(&marks[keyrupt..], [1, 2], "KEYRUPT1 at {cycle}: {marks:?}");
        seen.insert(observation.marks.last().unwrap().word);
    }
    // The interrupt came at both of the loop's instructions, TOP among them.
    assert_eq!(seen.len(), 2, "{seen:?}");
}

/// Patch 25 off: without `drain on`, THRUST keeps what `thrust.agc` wrote and ALTM too, and
/// nothing goes out on channels 0142 or 0143.
#[test]
fn thrust_keeps_its_count_without_the_drain() {
    let script = Script::for_seconds(2.0).read("THRUST").read("ALTM");
    let Some(observation) = run("thrust", &script) else { return };
    assert_eq!(
        observation.value("THRUST").unwrap().bits(),
        0o77157,
        "{}",
        observation.transcript
    );
    assert_eq!(observation.value("ALTM").unwrap().bits(), 7);
    assert_eq!(observation.writes_to(0o142).count(), 0, "{:?}", observation.io);
    assert_eq!(observation.writes_to(0o143).count(), 0, "{:?}", observation.io);
}

/// Patch 25 and `harness::world`: THRUST drains to channel 0142 only once THRUST DRIVE is on, the
/// DECA turns it into thrust from the next frame, and the PIPAs count what the model says, in one
/// lump a frame. Disarming the engine (channel 30 bit 3 set) drops the DECA to 0 V.
#[test]
fn the_world_drains_thrust_and_counts_the_pipas() {
    use harness::world::{Lm, VOLTS_PER_PULSE};
    let disarm = cycles(2.5);
    let script = Script::for_seconds(3.0)
        .with_world(Lm::default())
        .read("THRUST")
        .read("ALTM")
        .read("PIPAX")
        .read("PIPAY")
        .read("PIPAZ")
        .at(
            When::Cycle(disarm),
            Action::Inject {
                channel: 0o30,
                value: 0o37777,
            },
        );
    let Some(observation) = run("thrust", &script) else { return };
    let transcript = &observation.transcript;

    // THRUST went out when THRUST DRIVE came on at 0.5 s, and again at 1.5 s (TIME1 ticks its
    // first 10 ms a little early); ALTM with it.
    let thrust: Vec<_> = observation.writes_to(0o142).collect();
    assert_eq!(
        thrust.iter().map(|w| w.value).collect::<Vec<_>>(),
        [0o1750, 0o77157],
        "{transcript}"
    );
    assert!((cycles(0.49)..cycles(0.51)).contains(&thrust[0].cycle), "{thrust:?}");
    assert!((cycles(1.49)..cycles(1.51)).contains(&thrust[1].cycle), "{thrust:?}");
    let altm: Vec<_> = observation.writes_to(0o143).map(|w| w.value).collect();
    assert_eq!(altm, [7]);
    assert_eq!(observation.value("THRUST").unwrap().bits(), 0);
    assert_eq!(observation.value("ALTM").unwrap().bits(), 0);

    // Frames every 1422 MCT, each at the first instruction boundary past its due cycle; the drains
    // land in the frames that hold them.
    let frames = &observation.world;
    assert!(frames.len() >= 60 * 3 - 1, "{} frames", frames.len());
    for (n, frame) in frames.iter().enumerate() {
        let due = (n as u64 + 1) * harness::world::FRAME;
        assert!((due..due + 8).contains(&frame.cycle), "frame {n}: {frame:?}");
    }
    let drains: Vec<_> = frames.iter().filter(|f| f.drained != 0).map(|f| f.drained).collect();
    assert_eq!(drains, [1000, -400]);

    // The DECA's volts act from the frame after: no thrust before the first drain's next frame.
    let first = frames.iter().position(|f| f.drained == 1000).unwrap();
    assert!(frames[..=first].iter().all(|f| f.thrust == 0.0 && f.pulses == [0; 3]));
    assert!((frames[first].volts - 1000.0 * VOLTS_PER_PULSE).abs() < 1e-9);
    let second = frames.iter().position(|f| f.drained == -400).unwrap();
    assert!((frames[second].volts - 600.0 * VOLTS_PER_PULSE).abs() < 1e-9);
    for frame in &frames[first + 1..=second] {
        assert!(frame.thrust > 0.0 && frame.thrust == frames[first + 1].thrust, "{frame:?}");
    }
    assert!(frames[second + 1].thrust < frames[second].thrust);

    // The PIPAs hold every frame's pulses: X only, as the thrust axis is up.
    let sum: i32 = frames.iter().map(|f| f.pulses[0]).sum();
    let pipax = i32::from(observation.value("PIPAX").unwrap().bits());
    assert_eq!(pipax, sum, "{transcript}");
    assert_eq!(observation.value("PIPAY").unwrap().bits(), 0);
    assert_eq!(observation.value("PIPAZ").unwrap().bits(), 0);

    // And they count the rocket equation's velocity, to the pulse: Isp g0 ln(m0 / m).
    let lm = Lm::default();
    let mass = frames.last().unwrap().mass;
    let dv = lm.isp * 9.806_65 * (lm.mass / mass).ln();
    assert!((f64::from(pipax) * 0.01 - dv).abs() <= 0.01, "PIPAX {pipax}, dv {dv}");
    assert!(pipax > 100, "PIPAX {pipax}");

    // Disarmed at 2.5 s: the DECA drops to 0 V and the thrust stops a frame later.
    let after: Vec<_> = frames.iter().filter(|f| f.cycle > disarm + harness::world::FRAME).collect();
    assert!(!after.is_empty());
    assert!(
        after.iter().all(|f| f.volts == 0.0 && f.thrust == 0.0 && f.pulses == [0; 3]),
        "{after:?}"
    );
}

/// Patch 29 and `harness::world`: `jets.agc` fires B3A and A1F, a couple about body X, for its
/// first second. The world sees them on channel 6 from the first frame, fires them as NASSP's
/// ATCA does (thrust from 19 ms after the frame that saw them to 15 ms after the one that saw
/// them stop), and turns the LM at torque over inertia; CDUX counts the yaw it turned, worked out
/// here from the jets' thrust, arm and the LM's inertia, and CDUY and CDUZ stay at 0.
#[test]
fn fired_jets_turn_the_cdus_as_the_model_says() {
    use harness::{
        oracle::CYCLES_PER_SECOND,
        world::{JET_OFF_DELAY, JET_ON_DELAY, JETS, Lm, jet_bit},
    };
    let lm = Lm::default();
    let script = Script::for_seconds(2.0)
        .with_world(lm.clone())
        .read("CDUX")
        .read("CDUY")
        .read("CDUZ");
    let Some(observation) = run("jets", &script) else { return };
    let transcript = &observation.transcript;
    let frames = &observation.world;
    let fired = jet_bit("B3A").unwrap() | jet_bit("A1F").unwrap();
    assert_eq!(fired, 0o2400, "channel 6 bits 1 and 3");

    // Channel 6 held the jets from the start until TIME1 reached 100, about 1 s.
    let on: Vec<_> = frames
        .iter()
        .enumerate()
        .filter(|(_, f)| f.jets != 0)
        .map(|(n, _)| n)
        .collect();
    assert!(frames.iter().all(|f| f.jets == 0 || f.jets == fired), "{frames:?}");
    assert_eq!(on[0], 0, "the first frame saw the jets");
    let last = *on.last().unwrap();
    assert_eq!(on.len(), last + 1, "one firing");
    assert!((58..=61).contains(&on.len()), "{} frames", on.len());

    // The couple pushes nothing and turns about X only.
    let torque: [f64; 3] = {
        let jets = JETS.iter().enumerate().filter(|(bit, _)| fired & 1 << bit != 0);
        jets.fold([0.0; 3], |sum, (_, jet)| {
            let t = lm.jet_torque(jet);
            std::array::from_fn(|i| sum[i] + t[i])
        })
    };
    assert!(
        torque[0] > 0.0 && torque[1].abs() < 1e-9 && torque[2].abs() < 1e-9,
        "{torque:?}"
    );

    // Thrust from 19 ms after frame 0 to 15 ms after the first frame without the jets; then the
    // LM coasts at the rate it reached.
    let seconds = |cycle: u64| cycle as f64 / CYCLES_PER_SECOND;
    let start = seconds(frames[0].cycle) + JET_ON_DELAY;
    let stop = seconds(frames[last + 1].cycle) + JET_OFF_DELAY;
    let end = seconds(frames.last().unwrap().cycle);
    let alpha = torque[0] / (lm.pmi[0] * lm.mass);
    let rate = alpha * (stop - start);
    let yaw = rate * (stop - start) / 2.0 + rate * (end - stop);
    let model = frames.last().unwrap();
    assert!((model.rate[0] - rate).abs() <= rate * 1e-6, "{:?} against {rate}", model.rate);

    // CDUX holds the yaw (a CDU count is 2π / 2^15), CDUY and CDUZ nothing.
    let angle = |symbol: &str| {
        let word = i32::from(observation.value(symbol).unwrap().bits());
        f64::from(if word >= 0o40000 { word - 0o100000 } else { word }) * std::f64::consts::TAU / 32768.0
    };
    let count = std::f64::consts::TAU / 32768.0;
    assert!(
        (angle("CDUX") - yaw).abs() <= count,
        "CDUX {} against {yaw}\n{transcript}",
        angle("CDUX")
    );
    assert!(yaw > 20.0 * count, "a yaw CDUX can see: {yaw}");
    assert_eq!(observation.value("CDUY").unwrap().bits(), 0);
    assert_eq!(observation.value("CDUZ").unwrap().bits(), 0);
}

/// Patch 24, `poke`: a word of erasable, at its flat address, holds what the harness pokes, as a
/// pad load would leave it; an address outside erasable or a value wider than a word is refused.
/// `reset_matches_a_fresh_yaagc` shows a reset undoes a poke, which is why each run pokes again.
#[test]
fn poke_writes_a_word_of_erasable() {
    let Some((toolchain, rope, _dir)) = assemble("spin") else {
        return;
    };
    let mut debugger = Debugger::start(&toolchain.yaagc, &rope.path, None, Duration::from_secs(30)).unwrap();
    let read = |debugger: &mut Debugger| debugger.command("x/2048xh 0").unwrap();
    let before = read(&mut debugger);
    assert!(debugger.command("poke 3777 54321").unwrap().contains("Poked 3777 = 54321"));
    assert_ne!(read(&mut debugger), before, "the poke changed erasable");
    assert!(debugger.command("poke 3777 0").unwrap().contains("Poked 3777 = 00000"));
    assert_eq!(read(&mut debugger), before, "a word pokes back");
    for wrong in ["poke 4000 1", "poke 260 100000", "poke 260"] {
        assert!(debugger.command(wrong).unwrap().contains("Usage: poke"), "{wrong}");
    }
    debugger.quit().unwrap();
}

/// Patch 26, `at-cycle`: a run that queues its keys and GOJAMs is the run that stops at each
/// one's cycle to send it, instruction for instruction, mark for mark and to the last word of
/// erasable. The GOJAMs come at sampled instructions, inside multi-MCT ones, at the cycle of a
/// key and at a breakpoint's instruction, where the queued action comes after the stop.
#[test]
fn queued_actions_are_the_stepped_ones() {
    let Some((toolchain, rope, mut dir)) = assemble("marks") else {
        return;
    };
    let work = rope.path.parent().unwrap().to_owned();
    mark_file("marks", &work);
    let yaagc = YaAgc::new(toolchain.clone());
    let traced = yaagc.run(&rope, &Script::to_exit().point("TOP").traced()).unwrap();
    let top = traced.hits[3].cycle;
    let key = traced.trace[500].cycle;
    let mut gojams: Vec<u64> = traced
        .trace
        .iter()
        .step_by(traced.trace.len() / 12)
        .map(|step| step.cycle + 1)
        .collect();
    gojams.extend(traced.trace.iter().step_by(traced.trace.len() / 12).map(|step| step.cycle));
    gojams.extend([key, top, key + 1]);
    let press = |value| Action::Inject { channel: 0o15, value };

    let mut run = 0;
    let mut observe = |events: &[(u64, Action)], queued: bool| {
        run += 1;
        let log = work.join(format!("run-{run}.log"));
        let mut debugger = Debugger::start(&toolchain.yaagc, &rope.path, Some(&log), Duration::from_secs(30)).unwrap();
        let act = |action: Action| match action {
            Action::Gojam => "gojam".to_string(),
            Action::Inject { channel, value } => format!("inject {channel:o} {value:o}"),
        };
        let setup = [
            "trace",
            "mark-file marks.txt",
            "mark-word CURWORD",
            "marks on",
            "break GOJAM",
            "break TOP",
            "break EXIT",
        ];
        debugger.commands(&setup).unwrap();
        let mut go = "run";
        if queued {
            for &(cycle, action) in events {
                assert!(
                    debugger
                        .command(&format!("at-cycle {cycle} {}", act(action)))
                        .unwrap()
                        .contains("Queued")
                );
            }
        } else {
            // At one cycle a GOJAM first, then the rest in order; all those due at a stop there.
            let mut events = events.to_vec();
            events.sort_by_key(|&(cycle, action)| (cycle, action != Action::Gojam));
            let mut events = events.into_iter().peekable();
            while let Some(&(cycle, _)) = events.peek() {
                debugger.command(&format!("until-cycle {cycle}")).unwrap();
                let stopped = loop {
                    let answer = debugger.command(go).unwrap();
                    go = "cont";
                    if let Some((_, rest)) = answer.split_once("Stopped at cycle ") {
                        break rest.trim_end_matches(|c: char| !c.is_ascii_digit()).parse::<u64>().unwrap();
                    }
                    assert!(!answer.contains("EXIT"), "the run ended before {cycle}");
                };
                while let Some((_, action)) = events.next_if(|&(at, _)| at <= stopped) {
                    debugger.command(&act(action)).unwrap();
                }
            }
        }
        while !debugger.command(go).unwrap().contains("EXIT") {
            go = "cont";
        }
        let end = agc_state(&mut debugger);
        debugger.quit().unwrap();
        (end, std::fs::read_to_string(&log).unwrap())
    };
    for gojam in gojams {
        let events = [(key, press(1)), (gojam, Action::Gojam), (key + 100, press(2))];
        let (queued, queued_log) = observe(&events, true);
        let (stepped, stepped_log) = observe(&events, false);
        assert!(
            stepped_log.lines().filter(|l| l.starts_with("M ")).count() > 10,
            "a GOJAM at {gojam}: marked"
        );
        if queued_log != stepped_log || queued != stepped {
            let what = format!("a GOJAM at {gojam} ({})", dir.keep().display());
            assert_same(&format!("{what}: the I/O log"), &[queued_log], &[stepped_log]);
            assert_same(&format!("{what}: the end"), &queued, &stepped);
        }
    }
}

/// Patch 27: a run rewound to a checkpoint goes on as the run that took it did, to the same end
/// and the same I/O log after the checkpoint's length, with the actions queued then still to
/// come, though `reset` came between.
#[test]
fn a_rewound_run_goes_on_as_the_checkpointed_one() {
    let Some((toolchain, rope, _dir)) = assemble("marks") else {
        return;
    };
    let work = rope.path.parent().unwrap().to_owned();
    mark_file("marks", &work);
    let yaagc = YaAgc::new(toolchain.clone());
    let traced = yaagc.run(&rope, &Script::to_exit().traced()).unwrap();
    let key = traced.trace[traced.trace.len() / 2].cycle;
    let end = traced.exit.unwrap();
    let setup = ["trace", "mark-file marks.txt", "mark-word CURWORD", "marks on", "break EXIT"];
    let queue = [format!("at-cycle {key} inject 15 1"), format!("at-cycle {} gojam", key + 50)];

    let log = work.join("base.log");
    let mut debugger = Debugger::start(&toolchain.yaagc, &rope.path, Some(&log), Duration::from_secs(30)).unwrap();
    debugger.commands(&setup).unwrap();
    let every = end / 10;
    assert!(
        debugger
            .command(&format!("checkpoint-every {every}"))
            .unwrap()
            .contains("Checkpoints every")
    );
    for command in &queue {
        debugger.command(command).unwrap();
    }
    assert!(debugger.command("run").unwrap().contains("EXIT"));
    let base = agc_state(&mut debugger);
    let listed = debugger.command("checkpoints").unwrap();
    let checkpoints: Vec<(u64, usize)> = listed
        .lines()
        .filter_map(|line| {
            let (_, rest) = line.strip_prefix("Checkpoint ")?.split_once(" at cycle ")?;
            let (cycle, length) = rest.split_once(" log ")?;
            Some((cycle.parse().unwrap(), length.parse().unwrap()))
        })
        .collect();
    assert!(listed.contains(&format!("Checkpoints: {}.", checkpoints.len())), "{listed}");
    assert!(checkpoints.len() >= 10, "{listed}");
    for (k, &(cycle, _)) in checkpoints.iter().enumerate() {
        assert!(
            cycle >= every * (k as u64 + 1) && cycle < every * (k as u64 + 1) + 100,
            "{listed}"
        );
    }
    for (k, &(cycle, _)) in checkpoints.iter().enumerate() {
        assert!(
            debugger
                .command(&format!("reset rewound-{k}.log"))
                .unwrap()
                .contains("Reset.")
        );
        debugger.commands(&setup).unwrap();
        let answer = debugger.command(&format!("rewind {k}")).unwrap();
        assert!(answer.contains(&format!("Rewound to cycle {cycle}.")), "{answer}");
        assert!(debugger.command("cont").unwrap().contains("EXIT"), "rewound to {cycle}");
        assert_eq!(agc_state(&mut debugger), base, "rewound to {cycle}: the end");
    }
    debugger.quit().unwrap();
    let base_log = std::fs::read_to_string(&log).unwrap();
    assert!(base_log.lines().filter(|l| l.starts_with("M ")).count() > 10, "marked");
    for (k, &(cycle, length)) in checkpoints.iter().enumerate() {
        let rewound = std::fs::read_to_string(work.join(format!("rewound-{k}.log"))).unwrap();
        assert_same(
            &format!("rewound to {cycle}: the I/O log"),
            &[rewound],
            &[base_log[length..].to_string()],
        );
    }
}

/// Patch 30: an I/O log named `-` stays in memory and `reset` prints it, and `mark-file` reads a
/// file again once it changes, though it keeps the table of one that hasn't.
#[test]
fn a_log_in_memory_comes_back_with_reset() {
    let Some((toolchain, rope, _dir)) = assemble("marks") else {
        return;
    };
    let marks = rope.path.with_file_name("marks.txt");
    let mut debugger = Debugger::start(&toolchain.yaagc, &rope.path, Some(Path::new("-")), Duration::from_secs(30)).unwrap();
    // The indices the M lines of a run logging `TOP` as `index` show.
    let mut run = |index: u32| -> Vec<String> {
        let answers = debugger
            .commands(&["mark-file marks.txt", "marks on", "until-cycle 3000", "run", "reset -"])
            .unwrap();
        let reset = answers.last().unwrap();
        let (length, rest) = reset
            .split_once("Log of ")
            .and_then(|(_, rest)| rest.split_once(" bytes.\n"))
            .unwrap_or_else(|| panic!("no log: {reset}"));
        let (log, after) = rest.split_at(length.parse().unwrap());
        assert!(after.contains("Reset."), "{reset}");
        let marks: Vec<String> = log
            .lines()
            .filter_map(|line| line.strip_prefix("M "))
            .map(|m| m.split(' ').next().unwrap().to_string())
            .collect();
        assert!(!marks.is_empty(), "no marks logged for TOP {index}:\n{log}");
        marks
    };
    std::fs::write(&marks, "TOP 1\n").unwrap();
    assert!(run(1).iter().all(|m| m == "1"));
    assert!(run(1).iter().all(|m| m == "1"), "the unchanged file's table");
    // The same size, so only the mtime tells it changed; Linux stamps it a tick at a time.
    std::thread::sleep(Duration::from_millis(50));
    std::fs::write(&marks, "TOP 2\n").unwrap();
    assert!(run(2).iter().all(|m| m == "2"), "the rewritten file's table");
}

/// The RADARUPT handler's words in radar.agc, per reading: RNRAD, channel 13 and channel 33.
fn radar_readings(observation: &Observation) -> Vec<[u16; 3]> {
    let word = |name: String| observation.value(&name).unwrap().bits();
    let n = word("N".into());
    (1..=n)
        .map(|i| {
            [
                word(format!("GOT{i}")),
                word(format!("GOTCHA{i}")),
                word(format!("GOTCHB{i}")),
            ]
        })
        .collect()
}

fn radar_script(seconds: f64) -> Script {
    let mut script = Script::for_seconds(seconds).point("RADAR").read("N");
    for i in 1..=3 {
        script = script
            .read(format!("GOT{i}"))
            .read(format!("GOTCHA{i}"))
            .read(format!("GOTCHB{i}"));
    }
    script
}

/// Patch 28: about 90 ms after the rope sets channel 13 bit 4 (9 TIME5 ticks and part of a
/// tenth, 80 to 100 ms), RADARUPT comes with bit 4 clear and RNRAD loaded with the reading for
/// the select in bits 1-3; a select with no reading leaves RNRAD as it was. `radar` sets
/// channel 33's LR discretes, all six words of it.
#[test]
fn radarupt_loads_rnrad_90_ms_after_the_request() {
    use harness::world::Radar;
    let radar = Radar {
        velocity: [Some(12288), Some(12300), None],
        range: Some(476),
        discretes: Some(0o40),
    };
    let Some(observation) = run("radar", &radar_script(1.2).with_radar(radar)) else {
        return;
    };
    let transcript = &observation.transcript;
    let readings = radar_readings(&observation);
    assert_eq!(readings.len(), 3, "{transcript}");
    assert_eq!(readings.iter().map(|r| r[0]).collect::<Vec<_>>(), [476, 12300, 12300]);
    for (reading, select) in readings.iter().zip([7, 5, 6]) {
        assert_eq!(reading[1] & 0o17, select, "bit 4 clear, the select kept: {reading:?}");
        assert_eq!(reading[2] & 0o760, 0o40, "{reading:?}\n{transcript}");
    }

    // Each RADARUPT 80 to 100 ms after its request's write of bit 4.
    let requests: Vec<_> = observation
        .writes_to(0o13)
        .filter(|w| w.value & 0o10 != 0)
        .map(|w| w.cycle)
        .collect();
    let rupts: Vec<_> = observation
        .hits
        .iter()
        .filter(|hit| hit.label == "RADAR")
        .map(|hit| hit.cycle)
        .collect();
    assert_eq!(requests.len(), 3, "{:?}", observation.io);
    assert_eq!(rupts.len(), 3, "{:?}", observation.hits);
    for (request, rupt) in requests.iter().zip(&rupts) {
        let after = rupt - request;
        assert!((cycles(0.08)..cycles(0.1)).contains(&after), "{after} MCT after the request");
    }
}

/// Patch 28 with the world: RNRAD gets the world's range count as of the last frame.
#[test]
fn radarupt_reads_the_world() {
    use harness::world::Lm;
    let Some(observation) = run("radar", &radar_script(0.7).with_world(Lm::default())) else {
        return;
    };
    let readings = radar_readings(&observation);
    assert!(!readings.is_empty(), "{}", observation.transcript);
    let rupt = observation.hits.iter().find(|hit| hit.label == "RADAR").unwrap().cycle;
    let frame = observation.world.iter().rev().find(|f| f.cycle < rupt).unwrap();
    assert_eq!(Some(readings[0][0]), frame.radar.range, "{frame:?}");
    assert!((400..480).contains(&readings[0][0]), "low scale, about 150 m: {readings:?}");
    assert_eq!(readings[0][2] & 0o760, 0o40, "good, low scale, position 2");
}

/// Patch 32, the ring of lines read ahead: a batch longer than the ring (64 lines) gets every
/// answer, in order, and the ring's wait for room loses none.
#[test]
fn a_batch_longer_than_the_ring_answers_every_command() {
    let Some((toolchain, rope, _dir)) = assemble("spin") else {
        return;
    };
    let mut debugger = Debugger::start(&toolchain.yaagc, &rope.path, None, Duration::from_secs(30)).unwrap();
    let go = |i: u64| if i == 1 { "run" } else { "cont" };
    let commands: Vec<String> = (1..=200)
        .flat_map(|i| [format!("until-cycle {}", i * 100), go(i).into(), "info cycles".into()])
        .collect();
    let answers = debugger.commands(&commands).unwrap();
    debugger.quit().unwrap();
    assert_eq!(answers.len(), commands.len());
    let cycles: Vec<u64> = answers
        .iter()
        .skip(2)
        .step_by(3)
        .map(|answer| {
            answer
                .split_whitespace()
                .find_map(|word| word.parse().ok())
                .unwrap_or_else(|| panic!("no count: {answer}"))
        })
        .collect();
    for (i, &cycle) in cycles.iter().enumerate() {
        let at = (i as u64 + 1) * 100;
        assert!((at..at + 3).contains(&cycle), "info cycles {} answered {cycle}", i + 1);
    }
}
