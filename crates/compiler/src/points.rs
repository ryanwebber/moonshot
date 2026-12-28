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
//! And when a `goto abort` enters the runtime's abort state, `abort.entry`, its first
//! instruction, and `abort.save`, the saves into it.

use crate::{
    hir::RuntimeState,
    layout::Layout,
    lir::{Item, Label, Lir, StartLabel},
    mir::{BodyKind, Mir, Terminator},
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
    let mut points = Vec::new();
    for (instance, body) in lir.instances.iter_enumerated() {
        if body.kind != BodyKind::State {
            continue;
        }
        let state = interner.get(body.name);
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
        // The save routines that enter this state are in the bodies of the states that go to it.
        let mut saves = lir.instances.iter().flat_map(|source| {
            source.items.iter().filter_map(move |item| match item {
                Item::Label(label @ Label::Save(_, block)) => match mir.bodies[source.body].blocks[*block].term {
                    Terminator::GotoState { state, .. } if state == body.body => Some(*label),
                    _ => None,
                },
                _ => None,
            })
        });
        point(format!("{state}.save"), &mut saves);
    }
    // The abort state's, when a `goto abort` enters it: its entry, and the saves into it.
    let abort_saves: Vec<String> = lir
        .instances
        .iter()
        .flat_map(|source| {
            source.items.iter().filter_map(move |item| match item {
                Item::Label(label @ Label::Save(_, block)) => match mir.bodies[source.body].blocks[*block].term {
                    Terminator::GotoRuntime {
                        state: RuntimeState::Abort,
                        ..
                    } => Some(layout.name(label)),
                    _ => None,
                },
                _ => None,
            })
        })
        .collect();
    if !abort_saves.is_empty() {
        let entry = Label::Start(StartLabel::Abort);
        points.push(RestartPoint {
            name: "abort.entry".to_string(),
            labels: vec![layout.name(&entry)],
        });
        points.push(RestartPoint {
            name: "abort.save".to_string(),
            labels: abort_saves,
        });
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
            "next.entry",
            "next.body",
            "next.save",
            "wait.entry",
            "wait.body",
            "wait.save",
            "main.then.elapsed.entry",
            "main.then.elapsed.body",
            "main.then.elapsed.save",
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
}
