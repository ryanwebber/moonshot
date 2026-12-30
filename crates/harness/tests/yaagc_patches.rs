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

/// Runs that dirty what a reset must clear: one ends past a rupt lock alarm, one past a forced
/// GOJAM, one past a key press. Each is (program, its debugger commands, the script that does
/// the same through the harness).
fn dirty_runs() -> Vec<(&'static str, Vec<&'static str>, Script)> {
    let at = |label: &str, action| {
        Script::to_exit().at(
            When::Point {
                label: label.into(),
                hit: 1,
            },
            action,
        )
    };
    vec![
        ("hang", vec!["until-cycle 30000", "run"], Script::to_exit()),
        (
            "restart",
            vec!["break READY", "run", "gojam", "delete", "until-cycle 3000", "cont"],
            at("READY", Action::Gojam),
        ),
        (
            "keys",
            vec!["break WAIT", "run", "inject 15 21", "delete", "until-cycle 3000", "cont"],
            at(
                "WAIT",
                Action::Inject {
                    channel: 0o15,
                    value: 0o21,
                },
            ),
        ),
    ]
}

/// Patch 15, `reset`: after a run that ended in an alarm, a GOJAM or a key press, `reset` puts
/// erasable, the channels, the interrupts, the registers and the cycle counts back exactly as a
/// fresh yaAGC has them.
#[test]
fn reset_restores_the_power_on_state() {
    for (name, commands, _) in dirty_runs() {
        let Some((toolchain, rope, _dir)) = assemble(name) else {
            return;
        };
        let start = || Debugger::start(&toolchain.yaagc, &rope.path, None, Duration::from_secs(30)).unwrap();
        let fresh = agc_state(&mut start());
        let mut debugger = start();
        debugger.commands(&commands).unwrap();
        let dirty = agc_state(&mut debugger);
        assert_ne!(dirty, fresh, "{name}: the run changed the AGC");
        assert!(debugger.command("reset").unwrap().contains("Reset."));
        let reset = agc_state(&mut debugger);
        let lines = |answers: &[String]| answers.iter().flat_map(|a| a.lines()).map(str::to_owned).collect::<Vec<_>>();
        let (reset, fresh) = (lines(&reset), lines(&fresh));
        assert_eq!(reset.len(), fresh.len(), "{name}: after reset");
        for (reset, fresh) in reset.iter().zip(&fresh) {
            assert_eq!(reset, fresh, "{name}: after reset");
        }
    }
}

/// Patch 15, `reset`: a rope's runs after the first reuse its yaAGC, and a traced run after one
/// that ended in an alarm, a GOJAM or a key press is the run a fresh yaAGC makes, instruction for
/// instruction, with the same I/O, restarts, breakpoint hits and timer cycles.
#[test]
fn reset_starts_the_run_again() {
    for (name, _, dirty) in dirty_runs() {
        let Some((toolchain, rope, _dir)) = assemble(name) else {
            return;
        };
        let (_, fresh_rope, _fresh_dir) = assemble(name).unwrap();
        let yaagc = YaAgc::new(toolchain);
        let clean = Script::to_exit().point("EXIT").traced();
        let seen = |mut observation: Observation| {
            observation.transcript.clear();
            format!("{observation:?}")
        };
        let dirtied = seen(yaagc.run(&rope, &dirty).unwrap());
        let reused = seen(yaagc.run(&rope, &clean).unwrap());
        assert_eq!(
            format!("{rope:?}").matches("1 idle yaAGCs").count(),
            1,
            "{name}: the runs share one yaAGC"
        );
        let fresh = seen(yaagc.run(&fresh_rope, &clean).unwrap());
        assert_ne!(dirtied, fresh, "{name}: the first run differs");
        assert_eq!(reused, fresh, "{name}: after reset");
    }
}
