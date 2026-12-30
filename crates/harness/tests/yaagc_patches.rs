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
];

/// The run each yaAGC makes after the dirty one: traced, stopping at the first instruction and
/// at every restart, to EXIT or 30000 MCTs.
const CLEAN: &[&str] = &[
    "trace",
    "break GOJAM",
    "break EXIT",
    "until-cycle 30000",
    "run",
    "cont",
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
/// pending, a stop inside an interrupt or a stop partway, with trace on, `reset` puts erasable,
/// the channels, the interrupts, the registers and the cycle counts back exactly as a fresh yaAGC
/// has them; and the traced run after it is the fresh yaAGC's: the same answers, the same state
/// at its end and the same I/O log, instruction for instruction.
#[test]
fn reset_matches_a_fresh_yaagc() {
    for (dirt, name, commands) in DIRTY {
        let Some((toolchain, rope, _dir)) = assemble(name) else {
            return;
        };
        let what = |when: &str| format!("{name}, reset after {dirt}: {when}");
        let dir = rope.path.parent().unwrap();
        let log = |file: &str| std::fs::read_to_string(dir.join(file)).unwrap();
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
