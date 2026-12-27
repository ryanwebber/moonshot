//! The named points of a program that a restart test (semantics 16.6) forces a GOJAM at, each
//! with the assembly labels it stands for. The test harness breaks at those labels in yaAGC's
//! debugger, so it never needs to know how the compiler names them.
//!
//! For each state `s`:
//! - `s.entry`: the state's first instruction, where a `goto` or a restart enters it.
//! - `s.body`: the start of each checkpoint in the body (a `goto`, `yield` or `done`), before its
//!   staging and commit: the body's work since the last checkpoint is done and none of it is
//!   committed. A state with several checkpoints has a label for each, and they count together.
//! - `s.commit`: the commit routine that enters the state. `COMMIT` has marked the commit
//!   pending, and nothing is copied yet.
//! - `s.yield#k`: just after the `k`th `yield` of the body (in source order, from 1) has
//!   committed, where the job then gives way or sleeps. A restart resumes here.
//! - `s.yield#k.commit`: that yield's commit routine.

use crate::{
    layout::Layout,
    lir::{Item, Label, Lir},
    mir::{BodyKind, Mir},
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
        point(
            format!("{state}.commit"),
            &mut labels.iter().copied().filter(|l| matches!(l, Label::Commit(..))),
        );
        let mut yields: Vec<_> = labels
            .iter()
            .filter_map(|l| match l {
                Label::Resume(_, block) => Some(*block),
                _ => None,
            })
            .collect();
        yields.sort_by_key(|&block| mir.bodies[body.body].blocks[block].term.span().lo);
        for (k, block) in yields.into_iter().enumerate() {
            let k = k + 1;
            point(
                format!("{state}.yield#{k}"),
                &mut std::iter::once(Label::Resume(instance, block)),
            );
            point(
                format!("{state}.yield#{k}.commit"),
                &mut std::iter::once(Label::YieldCommit(instance, block)),
            );
        }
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
            "state main () [] {
                yield;
                yield after 1s;
                goto next(n: 1);
            }
            state next (n: int) [n] {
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
        assert_eq!(
            names,
            [
                "main.entry",
                "main.body",
                "main.yield#1",
                "main.yield#1.commit",
                "main.yield#2",
                "main.yield#2.commit",
                "next.entry",
                "next.body",
                "next.commit",
            ]
        );
        let point = |name: &str| &c.restart_points().iter().find(|p| p.name == name).expect("named").labels;
        // The two yields' checkpoints and the goto's; next's goto and its done.
        assert_eq!(point("main.body").len(), 3);
        assert_eq!(point("next.body").len(), 2);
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
