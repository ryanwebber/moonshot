//! The named points of a program that a restart test (semantics 16.6) forces a GOJAM at, each
//! with the assembly labels it stands for. The test harness breaks at those labels in yaAGC's
//! debugger, so it never needs to know how the compiler names them.
//!
//! For each state `s`:
//! - `s.entry`: the state's first instruction, where a `goto` or a restart enters it (and, for a
//!   wait, `wait.entry` and `wait_until.entry`, where it sleeps).
//! - `s.body`: each checkpoint in the body (a `goto` or `done`), once the `goto`'s arguments are
//!   worked out and before the save: the body's work is done and none of it is
//!   saved. A state with several checkpoints has a label for each, and they count together.
//! - `s.save`: the save routines that enter the state, from whichever state's `goto`. `SAVE` has
//!   marked the save pending, and nothing is copied yet.
//!
//! A job's own states are named for it already (`ROD.hold`). Each job other than `MAIN` has its
//! own copy of a module's state, named for the job: `ROD::shared.entry`, `ROD::wait.entry`.
//!
//! A task's `run` has the same three, named for its task: `TICK.run.entry`, `TICK.run.body` (its
//! end, once its work is done) and `TICK.run.save` (its end save).

use std::collections::HashMap;

use crate::{
    layout::Layout,
    lir::{Context, Item, Label, Lir, Row},
    mir::{BodyId, BodyKind, Mir, Terminator},
    symbol::Interner,
};

#[derive(Debug, Clone, PartialEq, Eq)]
pub struct RestartPoint {
    pub name: String,
    /// The labels it stands for, each once: arrivals at any of them count as arrivals at it.
    pub labels: Vec<String>,
}

#[must_use]
pub fn restart_points(mir: &Mir, lir: &Lir, layout: &Layout, interner: &Interner) -> Vec<RestartPoint> {
    // The save routines that enter each state are in the bodies of the states that go to it, in
    // the same job: the same state's copy in another job has its own.
    let mut saves: HashMap<(Context, BodyId), Vec<Label>> = HashMap::new();
    for source in lir.instances.iter() {
        for item in &source.items {
            if let &Item::Label(label @ Label::Save(_, block)) = item
                && let Terminator::GotoState { state, .. } = mir.bodies[source.body].blocks[block].term
            {
                saves.entry((source.context, state)).or_default().push(label);
            }
        }
    }
    let mut points = Vec::new();
    for (instance, body) in lir.instances.iter_enumerated() {
        if !matches!(body.kind, BodyKind::State | BodyKind::Run) {
            continue;
        }
        // A job's own states are already named for it (`ROD.hold`); a module's state copied into a
        // job other than MAIN is named for the job too (`ROD::shared`). A task's `run` is named
        // for its task (`TICK.run`).
        let state = interner.get(body.name);
        let state = match (
            body.context,
            lir.jobs.iter().find(|job| Context::Job(job.row) == body.context),
        ) {
            (Context::Job(row), Some(job)) if row != Row::MAIN => {
                let job = interner.get(job.name);
                match state.strip_prefix(job) {
                    Some(rest) if rest.starts_with('.') => state.to_string(),
                    _ => format!("{job}::{state}"),
                }
            }
            _ => state.to_string(),
        };
        let labels: Vec<Label> = body
            .items
            .iter()
            .filter_map(|item| match item {
                Item::Label(label) => Some(*label),
                _ => None,
            })
            .collect();
        let mut point = |name: String, of: &mut dyn Iterator<Item = Label>| {
            let mut names: Vec<String> = Vec::new();
            for label in of {
                let name = layout.name(&label);
                if !names.contains(&name) {
                    names.push(name);
                }
            }
            if !names.is_empty() {
                points.push(RestartPoint { name, labels: names });
            }
        };
        point(format!("{state}.entry"), &mut std::iter::once(Label::Entry(instance)));
        point(
            format!("{state}.body"),
            &mut labels.iter().copied().filter(|l| matches!(l, Label::Checkpoint(..))),
        );
        // A task's end saves are its run's own; a state's are in the states that go to it.
        if body.kind == BodyKind::Run {
            point(
                format!("{state}.save"),
                &mut labels.iter().copied().filter(|l| matches!(l, Label::Save(..))),
            );
            continue;
        }
        point(
            format!("{state}.save"),
            &mut saves.get(&(body.context, body.body)).into_iter().flatten().copied(),
        );
    }
    points
}

#[cfg(test)]
mod tests {
    use syntax::SourceMap;

    use crate::{Options, compile};

    #[test]
    fn names_each_state_s_points_and_finds_their_labels() {
        let mut sources = SourceMap::new();
        let entry = sources.add(
            "main.moon",
            "state main () {
                goto wait(for: 1s) then goto next(n: 1);
            }
            state next (n: int) {
                if n > 0 {
                    goto next(n: n - 1);
                }
                done;
            }",
        );
        let c = compile(sources, entry, Options::default());
        assert!(!c.has_errors(), "{}", c.render_diagnostics());
        let assembly = c.assembly().expect("it compiled");
        let names: Vec<&str> = c.restart_points().iter().map(|p| p.name.as_str()).collect();
        let expected = [
            "main.entry",
            "main.body",
            "main.save",
            "next.entry",
            "next.body",
            "next.save",
            "MAIN.start.entry",
            "MAIN.start.body",
            "wait.entry",
            "wait.body",
            "wait.save",
            "main.then.elapsed.entry",
            "main.then.elapsed.body",
            "main.then.elapsed.save",
            "DSKY.start.entry",
            "DSKY.start.body",
            "DSKY.start.save",
            "DSKY.show.entry",
            "DSKY.show.body",
            "DSKY.show.save",
            "DSKY.answer.entry",
            "DSKY.answer.body",
            "DSKY.answer.save",
            "DSKY::change_program.entry",
            "DSKY::change_program.body",
            "DSKY::change_program.save",
        ];
        assert_eq!(names, expected);
        let point = |name: &str| &c.restart_points().iter().find(|p| p.name == name).expect("named").labels;
        // next's goto and its done.
        assert_eq!(point("next.body").len(), 2);
        // The arm's save routine and next's own.
        assert_eq!(point("next.save").len(), 2);
        // Each is a label in the assembly, at the start of a line, where the debugger can break.
        for point in c.restart_points() {
            for label in &point.labels {
                assert!(
                    assembly.lines().any(|line| line.split('\t').next() == Some(label.as_str())),
                    "{} is at {label}, which isn't an instruction's label",
                    point.name
                );
            }
        }
    }

    /// A module's state has a copy in each job that reaches it, with its own points.
    #[test]
    fn a_state_in_another_job_is_named_for_it() {
        let mut sources = SourceMap::new();
        let entry = sources.add(
            "main.moon",
            "job ROD (priority: 10) {
                state start () { goto hold(n: 1); }
                state hold (n: int) { goto shared(n: n); }
            }
            state shared (n: int) { done; }
            state main () {
                $core::start(ROD);
                goto shared(n: 2);
            }",
        );
        let c = compile(sources, entry, Options::default());
        assert!(!c.has_errors(), "{}", c.render_diagnostics());
        let names: Vec<&str> = c.restart_points().iter().map(|p| p.name.as_str()).collect();
        for name in ["shared.save", "ROD.hold.entry", "ROD::shared.entry", "ROD::shared.save"] {
            assert!(names.contains(&name), "no {name} in {names:?}");
        }
        let point = |name: &str| &c.restart_points().iter().find(|p| p.name == name).expect("named").labels;
        // Each copy is entered by its own job's goto alone.
        assert_eq!(point("shared.save").len(), 1);
        assert_eq!(point("ROD::shared.save").len(), 1);
        assert_ne!(point("shared.save"), point("ROD::shared.save"));
    }
    /// An arm is copied only into the job whose `goto … then` it's an arm of, though the
    /// `wait` it follows is shared and dispatches to every arm.
    #[test]
    fn an_arm_is_only_in_its_caller_s_job() {
        let mut sources = SourceMap::new();
        let entry = sources.add(
            "main.moon",
            "job NAP (priority: 10) {
                state start () { goto wait(for: 3cs) then goto rested; }
                state rested () { done; }
            }
            state main () {
                $core::start(NAP);
                goto wait(for: 6cs) then goto woke;
            }
            state woke () { done; }",
        );
        let c = compile(sources, entry, Options::default());
        assert!(!c.has_errors(), "{}", c.render_diagnostics());
        let names: Vec<&str> = c.restart_points().iter().map(|p| p.name.as_str()).collect();
        for name in ["main.then.elapsed.entry", "NAP.start.then.elapsed.entry", "NAP::wait.entry"] {
            assert!(names.contains(&name), "no {name} in {names:?}");
        }
        // One copy of each arm: MAIN's isn't in NAP, nor NAP's in MAIN.
        assert!(!names.iter().any(|n| n.starts_with("NAP::main.then")), "{names:?}");
        assert!(
            !names.iter().any(|n| n.starts_with("MAIN::") || n.contains("::NAP.")),
            "{names:?}"
        );
        assert_eq!(names.iter().filter(|n| n.ends_with("then.elapsed.entry")).count(), 2);
    }
}
