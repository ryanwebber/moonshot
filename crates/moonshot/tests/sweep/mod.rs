//! The restart sweep of a program (implementation plan, Checkpoint D), for `programs.rs`.

use std::{
    path::Path,
    sync::{
        Mutex, PoisonError,
        atomic::{AtomicU64, Ordering},
    },
};

use harness::{Action, CompileOutcome, Observation, Oracle, Script, TestPlan, When, WorkDir, sweep};

use crate::common::{REPO_ROOT, SKIP_AGC_ENV, oracle, outcome};

/// The options the program tests sweep with: poisoned (memory.md 5), as they run.
pub fn poisoned() -> moonshot::Options {
    moonshot::Options {
        poison: true,
        ..moonshot::Options::default()
    }
}

/// What a restart sweep found.
pub struct Swept {
    /// The GOJAMs it forced, one a run.
    pub sweep: sweep::Sweep,
    /// The GOJAMs the program didn't survive: the cycle, and what went wrong.
    pub failures: Vec<(u64, String)>,
    /// Each of the header's `restart-at:` lines, and the cycle of the instruction its GOJAM comes
    /// at, which the sweep took too.
    pub restart_at: Vec<(String, u64)>,
}

impl Swept {
    /// Fails with the first few failures, if there were any.
    pub fn check(&self) -> Result<(), String> {
        if self.failures.is_empty() {
            return Ok(());
        }
        let shown: Vec<String> = self
            .failures
            .iter()
            .take(10)
            .map(|(cycle, e)| format!("GOJAM at cycle {cycle}: {e}"))
            .collect();
        Err(format!(
            "{} of {} GOJAMs failed ({}), first:\n{}",
            self.failures.len(),
            self.sweep.cycles.len(),
            self.sweep,
            shown.join("\n")
        ))
    }
}

/// What a full sweep of one program may cost, in cycles run: each instruction is a run, and each
/// run goes to `EXIT`, so the cost grows with the square of the program's length. At about 0.1 µs
/// a cycle on a loaded Mac this is some 3 CPU-minutes for each layout a program is swept in; the
/// largest now is ex16_5, at 1.6e9, then many_states and overlay_programs, at about 1e9.
const SWEEP_BUDGET: u64 = 2_000_000_000;

/// What a sampled sweep, the default suite's, may cost in the same units: the largest now is
/// many_states, at 2.9e8. Many programs near it would still make a slow default suite, so keep the
/// rest well under it.
const SAMPLE_BUDGET: u64 = 300_000_000;

const ADVICE: &str = "the cost grows with the square of the program's length, so shorten it (fewer \
                      samples, longer task periods, shorter waits) or split it";

/// Fails when a program's full sweep would cost more than [`SWEEP_BUDGET`], which every mode
/// checks, so that a program that grows fails the default suite too, not only a slow full sweep,
/// or when its sampled sweep, of `sampled` runs, would cost more than [`SAMPLE_BUDGET`]: each run
/// taken to go as far as the undisturbed one, to `end`. Both budgets are `allowance` times over
/// (the header's `sweep-allowance:`).
fn check_budget(relative: &str, instructions: usize, sampled: usize, end: u64, allowance: f64) -> Result<(), String> {
    let cost = instructions as u64 * end;
    if cost as f64 > SWEEP_BUDGET as f64 * allowance {
        return Err(format!(
            "{relative}: a full sweep would run {instructions} times to EXIT at cycle {end}, \
             {cost:.1e} cycles against a budget of {budget:.1e}: {ADVICE}",
            cost = cost as f64,
            budget = SWEEP_BUDGET as f64 * allowance,
        ));
    }
    let cost = sampled as u64 * end;
    if cost as f64 > SAMPLE_BUDGET as f64 * allowance {
        return Err(format!(
            "{relative}: a sampled sweep would run {sampled} times to EXIT at cycle {end}, \
             {cost:.1e} cycles against a budget of {budget:.1e}: {ADVICE}",
            cost = cost as f64,
            budget = SAMPLE_BUDGET as f64 * allowance,
        ));
    }
    Ok(())
}

/// [`check_budget`] again once the runs are done, on what they cost: `spent`, each run's last
/// cycle summed, and `longest`, the GOJAM's cycle and the last of the run that went furthest. A
/// GOJAM can make a run go far past the undisturbed run's `EXIT` (a load keyed again waits on the
/// key bucket), which the estimate can't see. A sampled sweep's cost a run, times every
/// instruction, is what its full sweep would cost.
fn check_spent(relative: &str, sweep: &sweep::Sweep, spent: u64, longest: (u64, u64), allowance: f64) -> Result<(), String> {
    let runs = sweep.cycles.len().max(1) as f64;
    let (gojam, last) = longest;
    let full = match sweep.mode {
        sweep::Mode::Full => spent as f64,
        sweep::Mode::Sample(_) => spent as f64 / runs * sweep.instructions as f64,
    };
    let over = |what: &str, cost: f64, budget: u64| {
        format!(
            "{relative}: {what} costs {cost:.1e} cycles against a budget of {budget:.1e}, at {per:.0} \
             cycles a run; the longest, a GOJAM at cycle {gojam}, ran to cycle {last}: {ADVICE}, or \
             shorten what a restart makes it wait for",
            per = spent as f64 / runs,
            budget = budget as f64 * allowance,
        )
    };
    if full > SWEEP_BUDGET as f64 * allowance {
        return Err(over("a full sweep", full, SWEEP_BUDGET));
    }
    if matches!(sweep.mode, sweep::Mode::Sample(_)) && spent as f64 > SAMPLE_BUDGET as f64 * allowance {
        return Err(over("the sampled sweep", spent as f64, SAMPLE_BUDGET));
    }
    Ok(())
}

/// The restart sweep (implementation plan, Checkpoint D) of `source`, a program with a header that
/// expects values: one run for each instruction [`sweep::plan`] picks from power-up to `EXIT` (every
/// one with `MOONSHOT_SWEEP=full`, see [`harness::sweep`]), each with a GOJAM there, must leave what
/// the header expects. `runtime` replaces `runtime/`, for the test that a broken runtime fails. It's
/// compiled with `options`: the program tests sweep it poisoned ([`poisoned`]), and spread over the
/// banks, so that GOJAMs come in far transfers and returns too; the tests that a broken overlay
/// fails lay it out wrong (memory.md 5). `None` when it's skipped for want of yaAGC.
pub fn sweep_program(
    name: &str,
    relative: &str,
    source: &str,
    runtime: Option<&Path>,
    options: moonshot::Options,
) -> Result<Option<Swept>, String> {
    let path = Path::new(REPO_ROOT).join(relative);
    let plan = TestPlan::parse(&path, source).map_err(|e| format!("{relative}: {e}"))?;
    let compilation = moonshot::compile_source(relative, source, options);
    let compiled = outcome(&compilation);
    let CompileOutcome::Compiled { assembly, points, .. } = &compiled else {
        return Err(format!("{relative}: a swept program must compile"));
    };
    let Some(oracle) = oracle() else {
        eprintln!("{name}: sweep skipped: {SKIP_AGC_ENV}=1");
        return Ok(None);
    };
    let mut dir = WorkDir::new(name).map_err(|e| format!("{e:#}"))?;
    if let Some(runtime) = runtime {
        dir.link("runtime", runtime).map_err(|e| format!("{e:#}"))?;
    }
    let rope = oracle
        .toolchain
        .assemble(assembly, &dir, name)
        .map_err(|e| format!("{e:#}\n  (files kept in {})", dir.keep().display()))?;
    // Every run is timed (proposal timing, 5.3), after its GOJAM too: the restart's resumed
    // segments are measured as any others.
    let script = plan
        .script()
        .expect("a program that compiles has a script")
        .loaded(compilation.pad_load(&plan.pad).map_err(|e| format!("{relative}: {e}"))?);
    let script = moonshot::timing::marked(&compilation, &rope, script)?;
    let timed = |observation: &Observation| -> Result<(), String> {
        moonshot::timing::check(&compilation, observation)
            .map(drop)
            .map_err(|e| format!("timing: {e}"))
    };

    // The undisturbed run, traced, stopping at the program's points, the runtime's in
    // `sweep::NEAR` and those its `restart-at:` lines name, to find the instructions to sweep.
    let restart_labels = |point: &str| -> Vec<String> {
        points
            .iter()
            .find(|(name, _)| name == point)
            .map_or_else(|| vec![point.to_owned()], |(_, labels)| labels.clone())
    };
    let near: Vec<String> = points
        .iter()
        .flat_map(|(_, labels)| labels.iter().cloned())
        .chain(sweep::NEAR.map(String::from))
        .chain(plan.restarts.iter().flat_map(|restart| restart_labels(&restart.point)))
        .collect();
    let clean = oracle
        .run(&rope, &near.into_iter().fold(script.clone().traced(), Script::point))
        .map_err(|e| format!("{e:#}"))?;
    plan.check_run(&clean)
        .and_then(|()| timed(&clean))
        .map_err(|e| format!("the undisturbed run: {e}"))?;
    let end = clean.exit.expect("check_run saw it reach EXIT");

    // The cycle of each `restart-at:` line's GOJAM, which the sweep always takes: whatever
    // codegen does to the hand-picked counts, the sweep covers what they meant to.
    let restart_at: Vec<(String, u64)> = plan
        .restarts
        .iter()
        .map(|restart| {
            let labels = restart_labels(&restart.point);
            let hit = clean
                .hits
                .iter()
                .filter(|hit| labels.contains(&hit.label))
                .nth(restart.hit - 1)
                .ok_or_else(|| format!("{relative}: the undisturbed run never reached `{restart}`"))?;
            // A GOJAM comes at the first instruction at or after its cycle: name that one.
            let at = hit.cycle + restart.after;
            let step = clean.trace.iter().find(|step| step.cycle >= at);
            Ok((restart.to_string(), step.map_or(at, |step| step.cycle)))
        })
        .collect::<Result<_, String>>()?;

    let always: Vec<u64> = restart_at.iter().map(|(_, cycle)| *cycle).collect();
    let sweep = sweep::plan(sweep::Mode::from_env(name), 1..end, &clean, &always);
    eprintln!("{name}: {sweep}");
    let sampled = match sweep.mode {
        sweep::Mode::Full => 0,
        sweep::Mode::Sample(_) => sweep.cycles.len(),
    };
    check_budget(relative, sweep.instructions, sampled, end, plan.sweep_allowance)?;
    // Each run is the undisturbed one until its GOJAM, so it starts at the last checkpoint
    // before it (see `Script::rewinding`): at most 64 of them, one every `end / 63` cycles.
    let script = script.rewinding(end / 63 + 1);
    // What the runs cost: each one's last cycle, summed, and the furthest, with its GOJAM's cycle.
    let spent = AtomicU64::new(0);
    let longest = Mutex::new((0, 0));
    let failures: Vec<(u64, String)> = sweep::each(&sweep.cycles, |cycle| {
        let script = script.clone().at(When::Cycle(cycle), Action::Gojam);
        let observation = oracle.run(&rope, &script).map_err(|e| format!("{e:#}"))?;
        spent.fetch_add(observation.cycles, Ordering::Relaxed);
        {
            let mut longest = longest.lock().unwrap_or_else(PoisonError::into_inner);
            if observation.cycles > longest.1 {
                *longest = (cycle, observation.cycles);
            }
        }
        match observation.restarts.len() {
            1 => plan.check_run(&observation).and_then(|()| timed(&observation)),
            _ => Err(format!("restarts {:?}", observation.restarts)),
        }
    })
    .into_iter()
    .filter_map(|(cycle, result)| result.err().map(|e| (cycle, e)))
    .collect();
    if !failures.is_empty() {
        eprintln!("{name}: files kept in {}", dir.keep().display());
    } else {
        let longest = longest.into_inner().unwrap_or_else(PoisonError::into_inner);
        check_spent(relative, &sweep, spent.into_inner(), longest, plan.sweep_allowance)?;
    }
    Ok(Some(Swept {
        sweep,
        failures,
        restart_at,
    }))
}

#[test]
fn a_program_past_the_sweep_budget_fails() {
    assert!(check_budget("fits.moon", 30_000, 3_000, 50_000, 1.0).is_ok());
    let e = check_budget("long.moon", 54_000, 0, 96_000, 1.0).unwrap_err();
    assert!(e.contains("long.moon") && e.contains("full sweep"), "{e}");
    let e = check_budget("looped.moon", 20_000, 8_000, 60_000, 1.0).unwrap_err();
    assert!(e.contains("looped.moon") && e.contains("sampled sweep"), "{e}");
    assert!(check_budget("looped.moon", 20_000, 8_000, 60_000, 2.0).is_ok());
}

/// A sweep whose runs go on past the undisturbed run's `EXIT` fails on what they spent, though
/// its estimate fits: a sampled one as the full sweep it stands for.
#[test]
fn a_sweep_whose_runs_go_long_fails() {
    let sampled = |runs: usize, instructions| sweep::Sweep {
        mode: sweep::Mode::Sample(1),
        cycles: (1..=runs as u64).collect(),
        instructions,
        places: runs,
        range: 1..50_000,
    };
    // 2,000 runs of 3,000 instructions, each to cycle 50,000: 1e8 sampled, 1.5e8 in full.
    assert!(check_spent("fits.moon", &sampled(2_000, 3_000), 100_000_000, (10, 50_000), 1.0).is_ok());
    // Half of them keyed again, to cycle 550,000: 6e8 sampled, over its budget.
    let e = check_spent("keyed.moon", &sampled(2_000, 3_000), 600_000_000, (10, 550_000), 1.0).unwrap_err();
    assert!(
        e.contains("keyed.moon") && e.contains("sampled sweep") && e.contains("cycle 550000"),
        "{e}"
    );
    // 2,000 runs of 30,000 instructions at 3e5 a run: 6e8 sampled, 9e9 in full.
    let e = check_spent("long.moon", &sampled(2_000, 30_000), 600_000_000, (10, 550_000), 2.5).unwrap_err();
    assert!(e.contains("long.moon") && e.contains("full sweep"), "{e}");
    assert!(check_spent("long.moon", &sampled(2_000, 30_000), 600_000_000, (10, 550_000), 4.6).is_ok());
}

/// A rewound run is the fresh one (`Script::rewinding`): 16.5 with the crew's keys, the ROD
/// switch's injects and READ_RADAR, a T3 task, all running when the GOJAMs come, so a checkpoint
/// that missed some of yaAGC's state would show in what the program writes, marks or reads. The
/// GOJAMs come at and beside checkpoints, at a key's and an inject's cycle, and between.
#[test]
fn a_rewound_run_is_the_fresh_one() {
    let relative = "tests/programs/ex16_5.moon";
    let source = std::fs::read_to_string(Path::new(REPO_ROOT).join(relative)).unwrap();
    let plan = TestPlan::parse(&Path::new(REPO_ROOT).join(relative), &source).unwrap();
    let compilation = moonshot::compile_source(relative, &source, poisoned());
    let CompileOutcome::Compiled { assembly, .. } = &outcome(&compilation) else {
        panic!("{relative} compiles");
    };
    let Some(oracle) = oracle() else {
        eprintln!("rewind: skipped: {SKIP_AGC_ENV}=1");
        return;
    };
    let dir = WorkDir::new("rewind").unwrap();
    let rope = oracle.toolchain.assemble(assembly, &dir, "rewind").unwrap();
    let script = plan.script().unwrap().loaded(compilation.pad_load(&plan.pad).unwrap());
    let script = moonshot::timing::marked(&compilation, &rope, script).unwrap();
    assert!(
        !plan.keys.is_empty() && script.events.len() > plan.keys.len(),
        "keys and injects"
    );
    let end = oracle.run(&rope, &script).unwrap().exit.expect("it reaches EXIT");
    let every = end / 63 + 1;
    let rewinding = script.clone().rewinding(every);
    let mut cycles: Vec<u64> = (1..63)
        .step_by(7)
        .flat_map(|k| [k * every - 1, k * every, k * every + 1])
        .collect();
    cycles.extend(script.events.iter().filter_map(|event| match event.when {
        When::Cycle(cycle) => Some(cycle),
        _ => None,
    }));
    cycles.extend((1..8).map(|k| end * k / 8 + 17));
    let seen = |o: &Observation| format!("{:?}", (o.exit, o.cycles, &o.symbols, &o.hits, &o.restarts, &o.io, &o.marks));
    let mut rewound = 0;
    for cycle in cycles {
        let fresh = oracle
            .run(&rope, &script.clone().at(When::Cycle(cycle), Action::Gojam))
            .unwrap();
        let run = oracle
            .run(&rope, &rewinding.clone().at(When::Cycle(cycle), Action::Gojam))
            .unwrap();
        assert_eq!(seen(&run), seen(&fresh), "a GOJAM at cycle {cycle}");
        assert_eq!(run.restarts.len(), 1, "a GOJAM at cycle {cycle}");
        rewound += usize::from(run.transcript.contains("Rewound to cycle"));
    }
    assert!(rewound > 20, "only {rewound} runs rewound");
}
