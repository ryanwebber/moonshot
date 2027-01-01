//! Abort programs (proposal jobs-and-scheduler, 2.4 and 4.4): the programs some program's `abort`
//! names, whose jobs make the outputs safe while everything else waits.
//!
//! An abort ends the root that failed and selects its program's abort program, and the abort
//! job runs from its `start`. A restart in it resumes it at its last save, as any job, so what it
//! does must be safe to run again from there, and must not fail: an abort while an abort program
//! is selected keeps the selection, so there'd be nothing left to make the outputs safe. Hence
//! its rules, each checked on the code the job reaches after range analysis:
//! - it outranks every job not in an abort program, `MAIN` included (E0915), so nothing else runs
//!   while the outputs are unsafe;
//! - it has no `wait`, no action (a `once` call or a plain `@asm`, which only a `commit` makes)
//!   and no check that can fail (E0916). A `requires` and `goto … else` are allowed: the check is
//!   a branch, not a failure. Nor does it run on the interpreter (`dp * dp`, `/` by a `dp`, `dot`, `cross`), which may yield
//!   between any two ops.
//!
//! A task in an abort program has none of these rules: it can't command an output (E0909 keeps
//! the `RELINT` an output's sub ends with out of a task's code), and an abort in it ends that task
//! alone and keeps the selection, so what the abort job made safe stays safe.

use std::collections::{BTreeMap, HashSet};

use agc::runtime::Symbol;
use syntax::{Code, Diagnostic, Diagnostics, Span};

use crate::{
    analysis::{
        effects::is_action,
        ranges::{Facts, Outcome, Point},
        roots::{Context, Roots},
    },
    effect::Effect,
    hir::{Guard, Hir, JobId, ProgramId},
    mir::{AsmOperand, BodyId, Mir, Stmt, Terminator},
    symbol::Interner,
    types::Types,
};

/// What an abort job may not do.
#[derive(Debug, Clone, Copy, PartialEq, Eq)]
enum Forbidden {
    Wait,
    Action,
    Check,
    /// What runs on the interpreter, as messages name it.
    Interpretive(&'static str),
}

/// Reports each abort job that doesn't outrank a job outside the abort programs (E0915), and
/// each wait, action or check that can fail that an abort job's code reaches (E0916).
pub fn check_abort_jobs(
    mir: &Mir,
    hir: &Hir,
    types: &Types,
    facts: &Facts,
    roots: &Roots,
    interner: &Interner,
    diagnostics: &mut Diagnostics,
) {
    // Each abort job, with the abort program that lists it.
    let mut aborts: BTreeMap<JobId, ProgramId> = BTreeMap::new();
    for &p in &roots.programs {
        let abort = mir.programs[p].abort;
        for &job in &mir.programs[abort].jobs {
            aborts.entry(job).or_insert(abort);
        }
    }
    if aborts.is_empty() {
        return;
    }
    let others = roots.jobs.iter().filter(|j| !aborts.contains_key(j));
    let Some(&highest) = others.max_by_key(|&&j| mir.jobs[j].priority) else {
        return;
    };
    let failing: HashSet<(BodyId, Point)> = facts
        .checks()
        .iter()
        .filter(|c| c.guard == Guard::Checked && !matches!(c.outcome, Outcome::Removed(_)))
        .map(|c| (c.body, c.point))
        .collect();
    let name = |s| interner.get(s).to_owned();
    let mut reported: HashSet<Span> = HashSet::new();
    for (&job, &program) in &aborts {
        let (job_name, program_name) = (name(mir.jobs[job].name), name(mir.programs[program].name));
        if mir.jobs[job].priority <= mir.jobs[highest].priority {
            let other = name(mir.jobs[highest].name);
            diagnostics.emit(
                Diagnostic::error(
                    Code::AbortPriority,
                    format!("`{job_name}`, in the abort program `{program_name}`, doesn't outrank `{other}`"),
                    hir.jobs[job].span,
                    format!("`{job_name}` has priority {}", mir.jobs[job].priority),
                )
                .with_secondary(
                    hir.jobs[highest].span,
                    format!("`{other}` has priority {}", mir.jobs[highest].priority),
                )
                .with_note(
                    "an abort program's job makes the outputs safe, and nothing outside the abort programs may run before it",
                )
                .with_help(format!("give `{job_name}` a priority above {}", mir.jobs[highest].priority)),
            );
        }
        let index = roots.index(job).expect("an abort program's jobs are roots");
        let mut found: Vec<(Forbidden, Span)> = Vec::new();
        for &id in &roots.reached(Context::Job(index)).bodies {
            // A `once` sub's actions are reported where the job commits the call.
            let in_once = mir.bodies[id].effect == Effect::Once;
            for (block, b) in mir.bodies[id].blocks.iter_enumerated() {
                if !facts.live(id, block) {
                    continue;
                }
                for (i, stmt) in b.stmts.iter().enumerate() {
                    if is_action(mir, stmt) && !in_once {
                        found.push((Forbidden::Action, stmt.span()));
                    } else if failing.contains(&(id, Point { block, stmt: i })) {
                        found.push((Forbidden::Check, stmt.span()));
                    } else if sleeps(stmt) && id == mir.jobs[job].start {
                        found.push((Forbidden::Wait, stmt.span()));
                    } else if let Some(op) = mir.bodies[id].interprets(stmt, types) {
                        found.push((Forbidden::Interpretive(op), stmt.span()));
                    }
                }
                // A wait is a state that sleeps, reported where the job's code enters it.
                if let Terminator::GotoState { state, span, .. } = &b.term
                    && mir.bodies[*state].blocks.iter().flat_map(|b| &b.stmts).any(sleeps)
                {
                    found.push((Forbidden::Wait, *span));
                }
            }
        }
        for (forbidden, at) in found {
            if reported.insert(at) {
                diagnostics.emit(forbidden_in_abort(forbidden, at, &job_name, &program_name));
            }
        }
    }
}

fn forbidden_in_abort(forbidden: Forbidden, at: Span, job: &str, program: &str) -> Diagnostic {
    let (message, label, why) = match forbidden {
        Forbidden::Wait => (
            "a wait in an abort program's job".to_string(),
            "this sleeps",
            "it runs in one stretch, so it never sleeps while the outputs are unsafe",
        ),
        Forbidden::Action => (
            "an action in an abort program's job".to_string(),
            "committed here",
            "a restart runs it again from its last save, so it may only repeat what's harmless to repeat",
        ),
        Forbidden::Check => (
            "a check that can fail in an abort program's job".to_string(),
            "this can fail",
            "an abort while an abort program is selected keeps the selection, so the failure would leave the outputs unsafe",
        ),
        Forbidden::Interpretive(op) => (
            format!("{op} in an abort program's job"),
            "this runs on the interpreter",
            "it runs in one stretch, and the interpreter may give way to another job between any two ops",
        ),
    };
    Diagnostic::error(Code::AbortCode, message, at, label)
        .with_note(format!("`{job}` is in `{program}`, an abort program: {why}"))
        .with_help(match forbidden {
            Forbidden::Wait => "make the outputs safe at once, and wait after selecting the next program",
            Forbidden::Action => "make the outputs safe with absolute writes and repeatable outputs, which a restart can redo",
            Forbidden::Check => "use wrapping or saturating arithmetic, or types range analysis can prove",
            Forbidden::Interpretive(_) => "keep to `sp`s: `dp` times an `sp` doesn't run on the interpreter",
        })
}

/// Whether `stmt` puts the job to sleep: a wait's `@asm TC SLEEPJOB`, or a flash's `TC JOBSLEEP`.
fn sleeps(stmt: &Stmt) -> bool {
    matches!(
        stmt,
        Stmt::Asm {
            operand: AsmOperand::Runtime(Symbol::Sleepjob | Symbol::Jobsleep),
            ..
        }
    )
}
