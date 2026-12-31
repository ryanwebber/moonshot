//! Assembly tests of the scheduler (`runtime/sched/`, through `runtime/runtime.agc`), one
//! program each in `tests/runtime/jobs-*.agc`. They don't depend on the compiler.

mod common;

use std::ops::RangeInclusive;

use common::{Program, run, tick};
use harness::{Action, Observation, Script, When, oracle::cycles, sweep};

/// The fresh start runs PROGINIT and starts MAIN; MAIN's save starts JOB2, which sleeps while the
/// task PROGINIT armed runs; with every job ended and nothing armed, the run ends at EXIT.
#[test]
fn boots_runs_jobs_and_a_task_then_exits() {
    let counters = ["BOOTS", "MAINRUN", "J2RUN", "J2WOKE", "TSKRUN", "FAILREG"];
    let script = counters
        .iter()
        .fold(
            Script::to_exit()
                .max_seconds(1.0)
                .point("PROGINIT")
                .point("TSK1")
                .point("JOB2"),
            |script, counter| script.read(*counter),
        )
        .point("J2WOKEN");
    let Some(observation) = run("jobs-boot", &script) else {
        return;
    };
    assert!(observation.exit.is_some(), "never reached EXIT: {observation:#?}");
    assert!(observation.restarts.is_empty(), "{:?}", observation.restarts);
    let values = counters.map(|counter| observation.value(counter).unwrap().bits());
    assert_eq!(values, [1, 1, 1, 1, 1, 0], "{counters:?}");
    let task = observation.cycles_between("PROGINIT", "TSK1").unwrap();
    assert!(
        task.abs_diff(cycles(0.1)) <= tick(),
        "the task ran {task} MCTs after PROGINIT"
    );
}

/// CHANJOB runs the ready job of highest priority, the earlier row on a tie; CCS NEWJOB / TC
/// CHANG1 yields to one that outranks the running job; JOBSLEEP parks a job until a JOBWAKE.
#[test]
fn dispatches_by_priority_with_yields_and_wakes() {
    let labels = ["MAINA", "HIJOB", "MIDJOB", "MAINB", "MIDJOB2", "MAINC", "LOJOB"];
    let script = labels.iter().fold(Script::to_exit(), |script, label| script.point(*label));
    let Some(observation) = run("jobs-prio", &script) else {
        return;
    };
    let order: Vec<&str> = observation.hits.iter().map(|hit| hit.label.as_str()).collect();
    assert_eq!(order, [&labels[..], &["EXIT"]].concat());
}

/// The cycles after the first hit of `from` at which each hit of `label` came.
fn hits_after(observation: &Observation, from: &str, label: &str) -> Vec<u64> {
    let start = observation.hits.iter().find(|hit| hit.label == from).expect(from).cycle;
    observation
        .hits
        .iter()
        .filter(|hit| hit.label == label)
        .map(|hit| hit.cycle - start)
        .collect()
}

/// Tasks run in order of due time, those due together in row order, whatever order they were
/// armed in, each at its time; a periodic task's end save moves its entry on from its nominal
/// time, so it doesn't drift; a task disarmed by one before it in the same T3RUPT doesn't run.
#[test]
fn the_timer_list_runs_tasks_in_order_at_their_times() {
    check_timers(Script::to_exit(), 0);
}

/// A GOJAM in the middle of an insert into the timer list, the end saves' among them, leaves the
/// list as if it had none, even with the entry half linked (TMRLINK4: its own link written, not
/// yet the previous word's): the restart empties it, redoes the pending save and links every
/// armed entry again. PROGINIT makes the first 7 inserts, and TASK5's 3 end saves that move it
/// on the 8th to the 10th.
#[test]
fn the_timer_list_survives_a_gojam_mid_insert() {
    for hit in 8..=10 {
        check_timers(
            Script::to_exit().at(
                When::Point {
                    label: "TMRLINK4".into(),
                    hit,
                },
                Action::Gojam,
            ),
            1,
        );
    }
}

/// Runs `jobs-timers` with `script`, and checks the order and times its tasks ran at.
fn check_timers(script: Script, gojams: usize) {
    let tasks = ["TASK1", "TASK2", "TASK3", "TASK4", "TASK5", "TASK6", "TASK7"];
    let script = tasks
        .iter()
        .fold(script.max_seconds(1.0).point("PROGINIT"), |script, label| {
            script.point(*label)
        })
        .point("GOPROG")
        .point("RSTGO");
    let Some(observation) = run("jobs-timers", &script) else {
        return;
    };
    // A task due while the restart runs, with interrupts inhibited, runs when it ends.
    let late = observation.cycles_between("GOPROG", "RSTGO").unwrap_or(0);
    assert!(observation.exit.is_some(), "never reached EXIT: {observation:#?}");
    assert_eq!(observation.restarts.len(), gojams, "{:?}", observation.restarts);
    let order: Vec<&str> = observation
        .hits
        .iter()
        .map(|hit| hit.label.as_str())
        .filter(|label| !["PROGINIT", "TMRLINK4", "GOPROG", "RSTGO"].contains(label))
        .collect();
    let expected = [
        "TASK5", "TASK2", "TASK4", "TASK5", "TASK5", "TASK3", "TASK5", "TASK1", "TASK6", "EXIT",
    ];
    assert_eq!(order, expected);
    let times = [("TASK1", 30), ("TASK2", 10), ("TASK3", 20), ("TASK4", 10), ("TASK6", 40)];
    for (task, cs) in times {
        let at = hits_after(&observation, "PROGINIT", task);
        assert!(
            at[0].abs_diff(cycles(f64::from(cs) / 100.0)) <= tick() + late,
            "{task} at {at:?} MCTs"
        );
    }
    let periodic = hits_after(&observation, "PROGINIT", "TASK5");
    for (run, at) in periodic.iter().enumerate() {
        let nominal = cycles(f64::from(5 + 7 * u32::try_from(run).unwrap()) / 100.0);
        assert!(at.abs_diff(nominal) <= tick() + late, "TASK5 at {periodic:?} MCTs");
    }
}

/// A job whose word is 0 ends, and one whose word is JSNEW goes back to its start, wherever it
/// finds out: OWNWORD before or after its save, SLEEPJOB, or the exit of an interrupt whose save
/// stopped or restarted it.
#[test]
fn a_job_meets_its_own_word_at_every_test() {
    let labels = [
        "J2", "J3", "J4", "J4AGAIN", "J5", "J6", "TASK1", "J7", "TASK2", "J7DONE", "MAIN", "BAD2", "BAD3", "BAD4", "BAD5",
    ];
    let script = labels
        .iter()
        .fold(Script::to_exit().max_seconds(1.0), |script, label| script.point(*label));
    let Some(observation) = run("jobs-own", &script) else { return };
    let order: Vec<&str> = observation.hits.iter().map(|hit| hit.label.as_str()).collect();
    let expected = [
        "J2", "J3", "J4", "J4", "J4AGAIN", "J5", "J6", "TASK1", "J7", "TASK2", "J7", "J7DONE", "MAIN", "EXIT",
    ];
    assert_eq!(order, expected);
    assert!(observation.restarts.is_empty(), "{:?}", observation.restarts);
}

/// Runs `jobs-save` with a GOJAM at the first hit of `label`, and returns BOOTS, STATE1N, OUT
/// and ENTERED, after checking it restarted once and reached EXIT.
fn save_after_gojam_at(label: &str) -> Option<[u16; 4]> {
    let counters = ["BOOTS", "STATE1N", "OUT", "ENTERED", "FAILREG"];
    let script = counters
        .iter()
        .fold(Script::to_exit().max_seconds(0.5), |script, counter| script.read(*counter))
        .at(
            When::Point {
                label: label.into(),
                hit: 1,
            },
            Action::Gojam,
        );
    let observation = run("jobs-save", &script)?;
    assert!(observation.exit.is_some(), "never reached EXIT: {:?}", observation.restarts);
    assert_eq!(observation.restarts.len(), 1, "{:?}", observation.restarts);
    let values = counters.map(|counter| observation.value(counter).unwrap().bits());
    assert_eq!(values[4], 0, "FAILREG");
    Some([values[0], values[1], values[2], values[3]])
}

/// A GOJAM in a save after it wrote the job's word finds the save pending: REDOSAVS runs it again
/// from the top, reading only what it read the first time, and the job resumes at its new point.
#[test]
fn a_save_is_redone_with_its_own_word_already_set() {
    let Some(values) = save_after_gojam_at("SAVWROTE") else {
        return;
    };
    assert_eq!(values, [1, 1, 5, 1], "BOOTS, STATE1N, OUT, ENTERED");
}

/// A GOJAM before a save resumes the job at the point it was at.
#[test]
fn a_gojam_before_a_save_resumes_the_job_where_it_was() {
    let Some(values) = save_after_gojam_at("BEFORE") else { return };
    assert_eq!(values, [1, 2, 5, 1], "BOOTS, STATE1N, OUT, ENTERED");
}

/// Reads `symbols` at the end of `observation`.
fn values<const N: usize>(observation: &Observation, symbols: [&str; N]) -> [u16; N] {
    symbols.map(|symbol| observation.value(symbol).unwrap_or_else(|| panic!("{symbol} unread")).bits())
}

const FAILREGS: [&str; 3] = ["FAILREG", "FAILREG1", "FAILREG2"];

fn read_all(script: Script, symbols: &[&str]) -> Script {
    symbols.iter().fold(script, |script, symbol| script.read(*symbol))
}

/// A resume word past its job's points, two saves pending at once, a task entry armed as
/// another task and a selected program outside the program table are each alarm 1107 and a
/// fresh start, which selects P00. A valid selection survives a plain restart, MODREG rebuilt.
#[test]
fn corruption_is_alarm_1107_and_a_fresh_start() {
    let script = read_all(
        Script::to_exit().max_seconds(1.0),
        &[&["BOOTS", "SELSUM", "SELPROG", "MODREG"][..], &FAILREGS].concat(),
    );
    let script = (1..=6).fold(script, |script, hit| {
        script.at(
            When::Point {
                label: "CORRUPT".into(),
                hit,
            },
            Action::Gojam,
        )
    });
    let Some(observation) = run("jobs-corrupt", &script) else {
        return;
    };
    assert!(observation.exit.is_some(), "never reached EXIT: {:?}", observation.restarts);
    assert_eq!(observation.restarts.len(), 6, "{:?}", observation.restarts);
    assert_eq!(values(&observation, ["BOOTS", "SELSUM"]), [6, 0], "BOOTS, SELSUM");
    assert_eq!(values(&observation, ["SELPROG", "MODREG"]), [1, 7], "SELPROG, MODREG");
    // Five alarms: the third word holds the latest, with bit 15 for more than three.
    assert_eq!(values(&observation, FAILREGS), [0o1107, 0o1107, 0o41107]);
}

const ESCALATE: [&str; 3] = ["BOOTS", "RUNS", "J2RUN"];

/// Runs `jobs-escalate` with `script`'s GOJAMs too, and checks what every run of it ends with:
/// MAIN ran 4 times and was ended with one 1110, and J2 ran after it: the abort ends the failing
/// root alone.
fn check_escalation(script: Script, gojams: usize) {
    let Some(observation) = run(
        "jobs-escalate",
        &read_all(read_all(script.max_seconds(1.0), &ESCALATE), &FAILREGS),
    ) else {
        return;
    };
    assert!(observation.exit.is_some(), "never reached EXIT: {:?}", observation.restarts);
    assert_eq!(observation.restarts.len(), 4 + gojams, "{:?}", observation.restarts);
    assert_eq!(values(&observation, ESCALATE), [1, 4, 1], "{ESCALATE:?}");
    assert_eq!(values(&observation, FAILREGS), [0o1110, 0, 0]);
}

/// A job that keeps crashing with no save in between ends through the abort path on the restart
/// after RSTLIMIT (3), with alarm 1110; the jobs it outranked go on.
#[test]
fn a_restart_loop_ends_the_job_with_alarm_1110() {
    check_escalation(Script::to_exit(), 0);
}

/// A GOJAM in the abort path, before it records the alarm (ABTFIN) or after (the ENDROW it
/// calls), finishes the abort on the restart, recording the alarm once.
#[test]
fn a_gojam_in_the_abort_path_finishes_it_once() {
    for label in ["ABTFIN", "ENDROW"] {
        check_escalation(
            Script::to_exit().at(
                When::Point {
                    label: label.into(),
                    hit: 1,
                },
                Action::Gojam,
            ),
            1,
        );
    }
}

/// Restarts with a save in between never escalate, however many there are: the 1202 case.
#[test]
fn restarts_with_progress_never_escalate() {
    let script = (1..=9).fold(read_all(Script::to_exit(), &["BOOTS", "VALUE", "FAILREG"]), |script, hit| {
        script.at(
            When::Point {
                label: "SAVED".into(),
                hit,
            },
            Action::Gojam,
        )
    });
    let Some(observation) = run("jobs-progress", &script) else {
        return;
    };
    assert!(observation.exit.is_some(), "never reached EXIT: {:?}", observation.restarts);
    assert_eq!(observation.restarts.len(), 9, "{:?}", observation.restarts);
    assert_eq!(values(&observation, ["BOOTS", "VALUE", "FAILREG"]), [1, 10, 0]);
}

/// A restart in the middle of PROGINIT makes the fresh start again, and one that never finishes
/// aborts after RSTLIMIT (3) more tries, with alarm 1110: every job ended, P00 selected.
#[test]
fn a_fresh_start_that_never_finishes_aborts() {
    let counters = ["BOOTS", "MAINRUN"];
    let script = read_all(read_all(Script::to_exit().max_seconds(0.5), &counters), &FAILREGS);
    let Some(observation) = run("jobs-fsloop", &script) else {
        return;
    };
    assert!(observation.exit.is_some(), "never reached EXIT: {:?}", observation.restarts);
    assert_eq!(observation.restarts.len(), 4, "{:?}", observation.restarts);
    assert_eq!(values(&observation, counters), [4, 0], "{counters:?}");
    assert_eq!(values(&observation, FAILREGS), [0o1110, 0, 0]);
}

const SWEEP_COUNTERS: [&str; 4] = ["BOOTS", "COUNTA", "COUNTB", "TDONE"];

fn sweep_script() -> Script {
    read_all(
        Script::to_exit().max_seconds(1.0).point("RSTGO"),
        &[&SWEEP_COUNTERS[..], &["FAILREG"]].concat(),
    )
}

/// What `jobs-sweep` must end with, disturbed or not: both jobs' counts and the task's flag, no
/// alarm, at EXIT after exactly the restarts forced, with `boots` runs of PROGINIT.
fn check_sweep(observation: &Observation, gojams: usize, boots: RangeInclusive<u16>) -> Result<(), String> {
    if observation.exit.is_none() {
        return Err(format!("never reached EXIT; restarts {:?}", observation.restarts));
    }
    if observation.restarts.len() != gojams {
        return Err(format!("restarts {:?}", observation.restarts));
    }
    let read = |symbol: &str| observation.value(symbol).map_or(u16::MAX, |word| word.bits());
    let values = SWEEP_COUNTERS.map(read);
    if !boots.contains(&values[0]) || values[1..] != [3, 3, 1] || read("FAILREG") != 0 {
        return Err(format!("{SWEEP_COUNTERS:?} are {values:?}, FAILREG {:o}", read("FAILREG")));
    }
    Ok(())
}

/// Two jobs and a task, restarted through the scheduler's restart walk, survive a GOJAM at every
/// instruction from power-up to EXIT, one GOJAM a run, and end as an undisturbed run does. A GOJAM
/// before the fresh start is done (the first RSTGO) may run PROGINIT a second time. Every
/// instruction with `MOONSHOT_SWEEP=full`; otherwise the sample [`sweep::plan`] takes.
#[test]
fn two_jobs_and_a_task_survive_a_gojam_at_every_instruction() {
    let Some(program) = Program::assemble("jobs-sweep") else {
        return;
    };
    let clean = program
        .run(
            &sweep::NEAR
                .iter()
                .fold(sweep_script().traced(), |script, label| script.point(*label)),
        )
        .unwrap();
    check_sweep(&clean, 0, 1..=1).unwrap();
    let fresh_start_done = clean.hits.iter().find(|hit| hit.label == "RSTGO").unwrap().cycle;
    let end = clean.exit.unwrap();

    let sweep = sweep::plan(sweep::Mode::from_env("jobs-sweep"), 1..end, &clean, &[]);
    eprintln!("jobs-sweep: {sweep}");
    let failures: Vec<String> = sweep::each(&sweep.cycles, |cycle| {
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
        "{} of {} GOJAMs failed ({sweep}), first:\n{}",
        failures.len(),
        sweep.cycles.len(),
        shown.join("\n")
    );
}

/// Runs `program` with a GOJAM at each instruction from the `hit`th hit of `from` to EXIT, one a run
/// (every instruction with `MOONSHOT_SWEEP=full`, else the sample [`sweep::plan`] takes), and checks
/// each run with `check`, given the GOJAMs forced: 0 for the undisturbed run, then 1.
fn sweep_from(
    name: &str,
    script: fn() -> Script,
    (from, hit): (&str, usize),
    check: impl Fn(&Observation, usize) -> Result<(), String> + Sync,
) {
    let Some(program) = Program::assemble(name) else {
        return;
    };
    let labels = [&sweep::NEAR[..], &[from]].concat();
    let clean = program
        .run(&labels.iter().fold(script().traced(), |script, label| script.point(*label)))
        .unwrap();
    check(&clean, 0).map_err(|e| format!("undisturbed: {e}")).unwrap();
    let start = clean.hits.iter().filter(|h| h.label == from).nth(hit - 1).expect(from).cycle;
    let end = clean.exit.unwrap();
    let sweep = sweep::plan(sweep::Mode::from_env(name), start..end, &clean, &[]);
    eprintln!("{name}: {sweep}");
    let failures: Vec<String> = sweep::each(&sweep.cycles, |cycle| {
        program
            .run(&script().at(When::Cycle(cycle), Action::Gojam))
            .map_err(|e| format!("{e:#}"))
            .and_then(|observation| check(&observation, 1))
    })
    .into_iter()
    .filter_map(|(cycle, result)| result.err().map(|e| format!("GOJAM at cycle {cycle}: {e}")))
    .collect();
    let shown: Vec<&str> = failures.iter().take(10).map(String::as_str).collect();
    assert!(
        failures.is_empty(),
        "{} of {} GOJAMs failed ({sweep}), first:\n{}",
        failures.len(),
        sweep.cycles.len(),
        shown.join("\n")
    );
}

/// What a run ended with: EXIT reached, `restarts` GOJAMs, each counter in its range and FAILREG
/// as given.
fn ended_with(
    observation: &Observation,
    restarts: usize,
    counters: &[(&str, RangeInclusive<u16>)],
    failreg: [u16; 3],
) -> Result<(), String> {
    if observation.exit.is_none() {
        return Err(format!("never reached EXIT; restarts {:?}", observation.restarts));
    }
    if observation.restarts.len() != restarts {
        return Err(format!("restarts {:?}", observation.restarts));
    }
    let read = |symbol: &str| observation.value(symbol).map_or(u16::MAX, |word| word.bits());
    for (counter, range) in counters {
        if !range.contains(&read(counter)) {
            return Err(format!("{counter} is {}, not in {range:?}", read(counter)));
        }
    }
    let failregs = FAILREGS.map(read);
    if failregs != failreg {
        return Err(format!("FAILREG is {failregs:?}"));
    }
    Ok(())
}

/// A GOJAM anywhere in the abort of a fresh start that never finishes, from the restart that
/// decides it (the 5th GOPROG, power-up the 1st) to EXIT, finishes the abort: no job runs, and
/// 1110 is recorded once.
#[test]
fn a_gojam_in_the_fresh_start_abort_finishes_it_once() {
    fn script() -> Script {
        read_all(
            Script::to_exit().max_seconds(0.5),
            &[&["BOOTS", "MAINRUN"][..], &FAILREGS].concat(),
        )
    }
    let counters = [("BOOTS", 4..=4), ("MAINRUN", 0..=0)];
    sweep_from("jobs-fsloop", script, ("GOPROG", 5), |observation, forced| {
        ended_with(observation, 4 + forced, &counters, [0o1110, 0, 0])
    });
}

/// A POODOO from a job ends every job and task through V37KLEAN, and a GOJAM anywhere from the
/// point V37KLEAN marks the abort under way (V37ALL) to EXIT finishes it, rather than resuming
/// the rows not yet ended: neither the job that called POODOO nor the job and task it outranked
/// run again, its alarm is recorded once, and P00 is selected in place of the P1 PROGINIT left.
#[test]
fn a_gojam_inside_v37klean_finishes_the_abort() {
    fn script() -> Script {
        read_all(
            Script::to_exit().max_seconds(1.0),
            &[&["MAINRUN", "J2RUN", "TSKRUN", "SELPROG", "MODREG"][..], &FAILREGS].concat(),
        )
    }
    let counters = [
        ("MAINRUN", 1..=1),
        ("J2RUN", 0..=0),
        ("TSKRUN", 0..=0),
        ("SELPROG", 0..=0),
        ("MODREG", 0..=0),
    ];
    sweep_from("jobs-poodoo", script, ("V37ALL", 1), |observation, forced| {
        ended_with(observation, forced, &counters, [0o1234, 0, 0])
    });
}

/// A save routine that crashes every time is counted against its job before it is redone, so
/// the job escalates after RSTLIMIT (3) restarts: it ends with its save dropped and alarm 1110,
/// and the job it outranked runs.
#[test]
fn a_save_that_crashes_every_time_escalates() {
    let counters = ["RUNS", "SAVES", "J2RUN"];
    let script = read_all(read_all(Script::to_exit().max_seconds(1.0), &counters), &FAILREGS);
    let Some(observation) = run("jobs-savecrash", &script) else {
        return;
    };
    let expected = [("RUNS", 1..=1), ("SAVES", 4..=4), ("J2RUN", 1..=1)];
    ended_with(&observation, 4, &expected, [0o1110, 0, 0]).unwrap();
}

/// A task that crashes every run is counted against its entry, so it escalates after RSTLIMIT
/// (3) restarts: it is disarmed with alarm 1110, and the run ends.
#[test]
fn a_task_that_crashes_every_run_escalates() {
    let counters = ["MAINRUN", "TRUNS"];
    let script = read_all(read_all(Script::to_exit().max_seconds(1.0), &counters), &FAILREGS);
    let Some(observation) = run("jobs-taskcrash", &script) else {
        return;
    };
    let expected = [("MAINRUN", 1..=1), ("TRUNS", 4..=4)];
    ended_with(&observation, 4, &expected, [0o1110, 0, 0]).unwrap();
}

/// A task's interrupt can land while the running job is in runtime code that runs with
/// interrupts on: BANKCALL and SWRETURN, a routine in another bank, CHKFAIL and ALARM's exit.
/// When its save leaves the job alone, the job goes on there, its BANKCALL returning to it
/// (SAVE keeps BUF2); when its save stops the job, the interrupt's exit drops the job there and
/// the next one starts clean. `jobs-rupt` tallies where each of its 128 interrupts landed, and
/// each place must be met both ways.
#[test]
fn an_interrupt_in_bankcall_or_a_check_can_stop_the_job() {
    let places = ["PBC", "PFAR", "PCHK", "SBC", "SFAR", "SCHK"];
    let script = read_all(
        Script::to_exit().max_seconds(4.0).point("BADRET"),
        &[&places[..], &["TRUNS", "MAINRUN", "STARTS"], &FAILREGS].concat(),
    );
    let Some(observation) = run("jobs-rupt", &script) else {
        return;
    };
    assert!(
        observation.hits.iter().all(|hit| hit.label != "BADRET"),
        "a BANKCALL returned out of step"
    );
    let tallies = places.map(|place| (place, observation.value(place).unwrap().bits()));
    assert!(tallies.iter().all(|(_, count)| *count > 0), "{tallies:?}");
    let expected = [("TRUNS", 128..=128), ("MAINRUN", 1..=1), ("STARTS", 64..=64)];
    ended_with(&observation, 0, &expected, [0o3001, 0o3001, 0o43001]).unwrap();
}

const TASK_ABORT: [&str; 5] = ["MAINRUN", "TRUNS", "SAFRUN", "SELPROG", "MODREG"];

fn task_abort_script() -> Script {
    read_all(read_all(Script::to_exit().max_seconds(1.0), &TASK_ABORT), &FAILREGS)
}

/// A task in a program that crashes every run escalates through the abort path into the
/// program's abort program: past RSTLIMIT (3) restarts it is disarmed with alarm 1110, and SAFE,
/// P1's abort program, is selected and starts its job; MAIN, in no program, isn't touched.
#[test]
fn a_task_in_a_program_escalates_into_its_abort_program() {
    let Some(observation) = run("jobs-taskabort", &task_abort_script()) else {
        return;
    };
    let expected = [
        ("MAINRUN", 1..=1),
        ("TRUNS", 4..=4),
        ("SAFRUN", 1..=1),
        ("SELPROG", 2..=2),
        ("MODREG", 70..=70),
    ];
    ended_with(&observation, 4, &expected, [0o1110, 0, 0]).unwrap();
}

/// A GOJAM anywhere from the restart that decides the escalation (the 5th GOPROG, power-up the
/// 1st) to EXIT, the abort path's SELECTP among them, finishes the abort once: SELECTP is
/// repeatable, so SAFE is selected and SAFING started however often it's redone. SAFING itself
/// may run twice, as a GOJAM before it ends runs it again from its start.
#[test]
fn a_gojam_in_a_task_escalation_selects_the_abort_program_once() {
    let counters = [
        ("MAINRUN", 1..=1),
        ("TRUNS", 4..=4),
        ("SAFRUN", 1..=2),
        ("SELPROG", 2..=2),
        ("MODREG", 70..=70),
    ];
    sweep_from("jobs-taskabort", task_abort_script, ("GOPROG", 5), |observation, forced| {
        ended_with(observation, 4 + forced, &counters, [0o1110, 0, 0])
    });
}

fn select_abort_script() -> Script {
    let counters = ["MAINRUN", "SAVES", "OLDRUN", "NEWRUN", "SELPROG", "MODREG"];
    let script = read_all(read_all(Script::to_exit().max_seconds(1.0), &counters), &FAILREGS);
    [2, 3, 4, 5].into_iter().fold(script, |script, hit| {
        script.at(
            When::Point {
                label: "SELTWORD".into(),
                hit,
            },
            Action::Gojam,
        )
    })
}

/// A save that a GOJAM catches in its select and that then escalates leaves no row of the old
/// program running, nor the root it ends: the abort path finishes the select SELPROG names, as
/// SELBUSY says it was cut, writing every row to step; then it drops the save, ends MAIN, clearing
/// its row's bits so no step starts it again, and selects the staged program (here none, as SAFE
/// is an abort program). Each select writes SELTODO's one word at SELTWORD once; PROGINIT's is hit
/// 1, and the GOJAMs land at each try of the save's, after SELPROG names SAFE and before SELTODO is
/// written, so OLD's stop is left to the abort path's finish.
#[test]
fn an_escalation_in_a_select_finishes_the_select() {
    let Some(observation) = run("jobs-selabort", &select_abort_script()) else {
        return;
    };
    let expected = [
        ("MAINRUN", 1..=1),
        ("SAVES", 4..=4),
        ("OLDRUN", 0..=0),
        ("NEWRUN", 1..=1),
        ("SELPROG", 2..=2),
        ("MODREG", 70..=70),
    ];
    ended_with(&observation, 4, &expected, [0o1110, 0, 0]).unwrap();
}

/// A GOJAM anywhere from the restart that decides that escalation (the 5th GOPROG) to EXIT, the
/// abort path's finish of the select among them, still stops OLD before it runs: ABTFIN reruns,
/// and SELBUSY stays set until SELTODO is written. NEW may run twice, as a GOJAM before it ends
/// reruns it.
#[test]
fn a_gojam_in_an_escalation_in_a_select_still_stops_the_old_rows() {
    let counters = [
        ("MAINRUN", 1..=1),
        ("SAVES", 4..=4),
        ("OLDRUN", 0..=0),
        ("NEWRUN", 1..=2),
        ("SELPROG", 2..=2),
        ("MODREG", 70..=70),
    ];
    sweep_from("jobs-selabort", select_abort_script, ("GOPROG", 5), |observation, forced| {
        ended_with(observation, 4 + forced, &counters, [0o1110, 0, 0])
    });
}

/// A GOJAM in one of CHANJOB's steps of a select's walk counts against no root (load.md 5.1,
/// should-fix 1): CHANJOB clears RUNROOT before it steps. MAIN's save selects SAFE and MAIN
/// yields with its row live; the GOJAMs land at the walk's first step and at each restart's retry
/// of it. With RSTLIMIT 0 one GOJAM counted against MAIN would abort it (alarm 1110), and none
/// does. Each restart resumes MAIN at its one point, its start, so it runs and saves twice in
/// all; OLD is stopped before it runs, and NEW runs.
#[test]
fn a_gojam_in_a_step_counts_against_no_root() {
    let counters = ["MAINRUN", "MAINEND", "SAVES", "OLDRUN", "NEWRUN", "SELPROG", "MODREG"];
    let script = read_all(read_all(Script::to_exit().max_seconds(1.0), &counters), &FAILREGS);
    let script = [5, 6, 7, 8].into_iter().fold(script, |script, hit| {
        script.at(
            When::Point {
                label: "CHJSTEP".into(),
                hit,
            },
            Action::Gojam,
        )
    });
    let Some(observation) = run("jobs-selstep", &script) else {
        return;
    };
    let expected = [
        ("MAINRUN", 2..=2),
        ("MAINEND", 1..=1),
        ("SAVES", 2..=2),
        ("OLDRUN", 0..=0),
        ("NEWRUN", 1..=1),
        ("SELPROG", 2..=2),
        ("MODREG", 70..=70),
    ];
    ended_with(&observation, 4, &expected, [0, 0, 0]).unwrap();
}

/// Two interpretive jobs switch in the middle of interpretive code: MAIN starts INTB from an RTB,
/// leaves through CHANG2 at the next DANZIG, and resumes through INTRSM with its own MPAC,
/// push-down list and FIXLOC, while INTB writes its own work area. RESA and RESB are each 88 (in
/// the low word of the double).
#[test]
fn interpretive_jobs_switch_inside_interpretive_code() {
    let script = read_all(read_all(Script::to_exit().max_seconds(1.0), &["RESA1", "RESB1"]), &FAILREGS);
    let Some(observation) = run("jobs-interp", &script) else {
        return;
    };
    ended_with(&observation, 0, &[("RESA1", 88..=88), ("RESB1", 88..=88)], [0, 0, 0]).unwrap();
}

/// An interpretive double at the last word of an unswitched erasable bank (0377, 0777) loads and
/// stores whole: the interpreter addresses unswitched erasable directly, not through the EBANK
/// window, whose last word's next is fixed memory. A double at a switched bank's last words, in
/// the window, does too.
#[test]
fn an_interpretive_double_may_straddle_an_unswitched_bank() {
    let words = ["RES", "RES1", "EDGE0", "EDGE0B", "EDGE1", "EDGE1B"];
    let script = read_all(read_all(Script::to_exit().max_seconds(1.0), &words), &FAILREGS);
    let Some(observation) = run("jobs-interp-ebank", &script) else {
        return;
    };
    let counters: Vec<_> = words
        .iter()
        .enumerate()
        .map(|(i, w)| (*w, if i % 2 == 0 { 0o12345..=0o12345 } else { 0o23456..=0o23456 }))
        .collect();
    ended_with(&observation, 0, &counters, [0, 0, 0]).unwrap();
}

/// A job's slot size is its row's: a 59-word slot keeps the whole core set across a switch, so
/// MAIN reads back its own 5s after JOB2, with a 6-word slot, wrote 7s over them, gets OVFIND
/// back from PUSHLOC's sign, and FIXLOC at its own work area; and JOB2's switches copy 6 words,
/// so the 3s in the words after its slot stay.
#[test]
fn a_59_word_slot_keeps_the_core_set_and_work_area_across_a_switch() {
    let script = read_all(
        read_all(Script::to_exit().max_seconds(1.0), &["SUM", "RAN2", "GSUM", "OVF", "FIXOFF"]),
        &FAILREGS,
    );
    let Some(observation) = run("jobs-core", &script) else {
        return;
    };
    ended_with(
        &observation,
        0,
        &[
            ("RAN2", 1..=1),
            ("SUM", 50..=50),
            ("GSUM", 30..=30),
            ("OVF", 1..=1),
            ("FIXOFF", 16..=16),
        ],
        [0, 0, 0],
    )
    .unwrap();
}
