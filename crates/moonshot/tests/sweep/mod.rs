//! The restart sweep of a program (implementation plan, Checkpoint D), for `programs.rs`.

use std::path::Path;

use harness::{Action, CompileOutcome, Observation, Oracle, Script, TestPlan, When, WorkDir, sweep};

use crate::common::{REPO_ROOT, SKIP_AGC_ENV, oracle, outcome};

/// Runtime labels where restarts are decided. Without `MOONSHOT_SWEEP=full` a sweep takes every
/// cycle either side of each hit of these, and of the program's restart points.
const SWEEP_NEAR: [&str; 5] = ["ENDRSTRT", "SAVE", "PHSCHNGX", "TASKOVER", "ENDOFJOB"];

/// A GOJAM before power-up's fresh start has set the phase tables finds them disagreeing, and
/// the restart path records alarm 01107 before it does the fresh start again (or over, if it had
/// begun it). That's the runtime telling the truth about the tables, not the program going wrong,
/// so the sweep doesn't hold it against the program: it drops the alarm, and the program's own
/// move up a word, where they would have been without it. That's exact for a program that
/// records up to two alarms; a third has taken FAILREG's last word already.
fn forgive_unfinished_fresh_start(observation: &mut Observation) {
    let word = |observation: &Observation, name: &str| observation.symbols.iter().position(|(symbol, _)| symbol == name);
    let [first, second, last] = agc::runtime::FAILREG_WORDS.map(|name| word(observation, name));
    let (Some(first), Some(second), Some(last)) = (first, second, last) else {
        return;
    };
    if observation.symbols[first].1.bits() != PTBAD_ALARM {
        return;
    }
    observation.symbols[first].1 = observation.symbols[second].1;
    observation.symbols[second].1 = observation.symbols[last].1;
    observation.symbols[last].1 = agc::Word::from_bits(0);
}

/// The alarm Luminary's restart path records when the phase tables disagree (`PTBAD`).
const PTBAD_ALARM: u16 = 0o1107;

/// What a restart sweep found.
pub struct Swept {
    /// The cycle the undisturbed run reached `EXIT` at: the sweep forced GOJAMs before it.
    pub end: u64,
    /// How many runs it made, one GOJAM each.
    pub runs: usize,
    /// The GOJAMs the program didn't survive: the cycle, and what went wrong.
    pub failures: Vec<(u64, String)>,
    /// Each of the header's `restart-at:` lines, and the cycle its GOJAM comes at, which the
    /// sweep took too.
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
            "{} of {} GOJAMs in 1..{} failed, first:\n{}",
            self.failures.len(),
            self.runs,
            self.end,
            shown.join("\n")
        ))
    }
}

/// The restart sweep (implementation plan, Checkpoint D) of `source`, a program with a header that
/// expects values: one run for each sampled cycle from power-up to `EXIT` (every cycle with
/// `MOONSHOT_SWEEP=full`, see [`harness::sweep`]), each with a GOJAM at that cycle, must leave what
/// the header expects. `runtime` replaces `runtime/`, for the test that a broken runtime fails.
/// `None` when it's skipped for want of yaAGC.
pub fn sweep_program(name: &str, relative: &str, source: &str, runtime: Option<&Path>) -> Result<Option<Swept>, String> {
    let path = Path::new(REPO_ROOT).join(relative);
    let plan = TestPlan::parse(&path, source).map_err(|e| format!("{relative}: {e}"))?;
    let compilation = moonshot::compile_source(
        relative,
        source,
        moonshot::Options {
            on_error: plan.on_error,
            ..Default::default()
        },
    );
    let compiled = outcome(&compilation);
    let CompileOutcome::Compiled { assembly, points, .. } = &compiled else {
        return Err(format!("{relative}: a swept program must compile"));
    };
    let Some(oracle) = oracle() else {
        eprintln!("{name}: sweep skipped: {SKIP_AGC_ENV}=1");
        return Ok(None);
    };
    let script = plan.script().expect("a program that compiles has a script");

    let mut dir = WorkDir::new(name).map_err(|e| format!("{e:#}"))?;
    if let Some(runtime) = runtime {
        dir.link("runtime", runtime).map_err(|e| format!("{e:#}"))?;
    }
    let rope = oracle
        .toolchain
        .assemble(assembly, &dir, name)
        .map_err(|e| format!("{e:#}\n  (files kept in {})", dir.keep().display()))?;

    // The undisturbed run, stopping at the program's points, the runtime's in SWEEP_NEAR and
    // those its `restart-at:` lines name, to find the cycles worth sweeping one by one.
    let restart_labels = |point: &str| -> Vec<String> {
        points
            .iter()
            .find(|(name, _)| name == point)
            .map_or_else(|| vec![point.to_owned()], |(_, labels)| labels.clone())
    };
    let near: Vec<String> = points
        .iter()
        .flat_map(|(_, labels)| labels.iter().cloned())
        .chain(SWEEP_NEAR.map(String::from))
        .chain(plan.restarts.iter().flat_map(|restart| restart_labels(&restart.point)))
        .collect();
    let clean = oracle
        .run(&rope, &near.into_iter().fold(script.clone(), Script::point))
        .map_err(|e| format!("{e:#}"))?;
    plan.check_run(&clean).map_err(|e| format!("the undisturbed run: {e}"))?;
    let end = clean.exit.expect("check_run saw it reach EXIT");
    let fresh_start_done = clean
        .hits
        .iter()
        .find(|hit| hit.label == "ENDRSTRT")
        .map_or(0, |hit| hit.cycle);
    let hits: Vec<u64> = clean.hits.iter().map(|hit| hit.cycle).collect();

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
            Ok((restart.to_string(), hit.cycle + restart.after))
        })
        .collect::<Result<_, String>>()?;

    let mut cycles = sweep::cycles(1..end, &hits);
    cycles.extend(restart_at.iter().map(|(_, cycle)| *cycle).filter(|cycle| *cycle < end));
    cycles.sort_unstable();
    cycles.dedup();
    eprintln!("{name}: sweeping {} of the {} cycles in 1..{end}", cycles.len(), end - 1);
    let failures: Vec<(u64, String)> = sweep::each(&cycles, |cycle| {
        let script = script.clone().at(When::Cycle(cycle), Action::Gojam);
        let mut observation = oracle.run(&rope, &script).map_err(|e| format!("{e:#}"))?;
        if cycle < fresh_start_done {
            forgive_unfinished_fresh_start(&mut observation);
        }
        match observation.restarts.len() {
            1 => plan.check_run(&observation),
            _ => Err(format!("restarts {:?}", observation.restarts)),
        }
    })
    .into_iter()
    .filter_map(|(cycle, result)| result.err().map(|e| (cycle, e)))
    .collect();
    if !failures.is_empty() {
        eprintln!("{name}: files kept in {}", dir.keep().display());
    }
    Ok(Some(Swept {
        end,
        runs: cycles.len(),
        failures,
        restart_at,
    }))
}
