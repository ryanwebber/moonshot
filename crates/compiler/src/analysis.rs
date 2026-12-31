//! Whole-program analyses, over MIR but for [`wcet`]'s on LIR. They return facts or diagnostics
//! and never change the IR.
//!
//! Every function has a single static workspace, so a call cycle would overwrite a frame that's
//! still in use: recursion, direct or not, is an error. [`ranges`] finds the checks that can't
//! fail, and those that always do. [`effects`] infers what each body does to the world outside
//! erasable memory, and checks where `once` calls are. [`aborts`] checks the abort programs' jobs.
//! [`wcet`] bounds the time of each segment of code between yields, each task and each inhibited
//! stretch, from the instructions' and the runtime's costs.

pub mod aborts;
pub mod budgets;
pub mod effects;
pub mod load;
pub mod pushdown;
pub mod ranges;
pub mod roots;
pub mod wcet;
pub mod yields;

use std::collections::HashSet;

use syntax::{
    Code, Diagnostic, Diagnostics, Span,
    index::{Idx, IndexVec},
};

use crate::{
    hir::Hir,
    mir::{BodyId, Mir, Stmt},
    mir_build,
    symbol::Interner,
};

/// Who calls whom: each body's callees in the order they're first called, with the span of
/// that first call.
pub struct CallGraph {
    pub calls: IndexVec<BodyId, Vec<(BodyId, Span)>>,
}

impl CallGraph {
    #[must_use]
    pub fn build(mir: &Mir) -> Self {
        let calls = mir
            .bodies
            .iter()
            .map(|body| {
                let mut callees: Vec<(BodyId, Span)> = Vec::new();
                let mut seen = HashSet::new();
                for stmt in body.blocks.iter().flat_map(|b| &b.stmts) {
                    if let Stmt::Call { callee, span, .. } = stmt
                        && seen.insert(*callee)
                    {
                        callees.push((*callee, *span));
                    }
                }
                callees
            })
            .collect();
        CallGraph { calls }
    }
}

#[derive(Clone, Copy, PartialEq)]
enum Mark {
    New,
    OnPath,
    Done,
}

/// Reports each call cycle the depth-first search finds, once.
pub fn check_recursion(mir: &Mir, graph: &CallGraph, interner: &Interner, diagnostics: &mut Diagnostics) {
    let mut marks = vec![Mark::New; mir.bodies.len()];
    let mut cycles = Vec::new();
    for root in mir.bodies.ids() {
        if marks[root.index()] == Mark::New {
            visit(root, graph, &mut marks, &mut Vec::new(), &mut cycles);
        }
    }
    for cycle in cycles {
        diagnostics.emit(recursion_error(mir, interner, &cycle));
    }
}

/// `path` holds, for each body from the root down, the call it made to the next one. Each cycle
/// found goes in `cycles`, as the part of the path it is.
fn visit(
    f: BodyId,
    graph: &CallGraph,
    marks: &mut [Mark],
    path: &mut Vec<(BodyId, Span)>,
    cycles: &mut Vec<Vec<(BodyId, Span)>>,
) {
    marks[f.index()] = Mark::OnPath;
    for &(callee, span) in &graph.calls[f] {
        path.push((f, span));
        match marks[callee.index()] {
            Mark::New => visit(callee, graph, marks, path, cycles),
            Mark::OnPath => {
                let start = path.iter().position(|(caller, _)| *caller == callee).expect("on the path");
                cycles.push(path[start..].to_vec());
            }
            Mark::Done => {}
        }
        path.pop();
    }
    marks[f.index()] = Mark::Done;
}

/// `cycle` is each call in the cycle as (caller, span of its call to the next one); the last
/// one calls the first.
fn recursion_error(mir: &Mir, interner: &Interner, cycle: &[(BodyId, Span)]) -> Diagnostic {
    let name = |f: BodyId| interner.get(mir.bodies[f].name);
    let callee_of = |i: usize| cycle[(i + 1) % cycle.len()].0;
    let mut names: Vec<&str> = cycle.iter().map(|(f, _)| name(*f)).collect();
    names.push(name(cycle[0].0));

    let last = cycle.len() - 1;
    let (caller, span) = cycle[last];
    let mut d = Diagnostic::error(
        Code::Recursion,
        format!("recursion isn't supported: {}", names.join(" -> ")),
        span,
        format!("`{}` calls `{}` here", name(caller), name(callee_of(last))),
    );
    for (i, &(caller, span)) in cycle[..last].iter().enumerate() {
        d = d.with_secondary(span, format!("`{}` calls `{}` here", name(caller), name(callee_of(i))));
    }
    d.with_note("each sub has one static workspace, so it can't be called again while it's running")
}

/// After range analysis, each `goto` into a state with a `requires`: a plain one must be proven
/// (E0811), and one whose `else` can't run is a warning (W0007). A clause is proven when its
/// failing edge is dead, which covers constants too. A `goto` in dead code says nothing.
pub fn check_requires(mir: &Mir, hir: &Hir, facts: &ranges::Facts, interner: &Interner, diagnostics: &mut Diagnostics) {
    for check in &mir.requires_checks {
        let pass = facts.live(check.body, check.pass);
        let failing: Vec<usize> = check
            .fails
            .iter()
            .filter(|&&(_, fail)| facts.live(check.body, fail))
            .map(|&(i, _)| i)
            .collect();
        let state = &hir.fns[check.state];
        let name = hir.qualified_name(check.state, interner);
        if check.has_else {
            if pass && failing.is_empty() {
                diagnostics.warn(mir_build::else_never_runs(&name, check.span, "its arguments always meet it"));
            }
            continue;
        }
        if failing.is_empty() {
            continue;
        }
        let why = if pass {
            "the compiler can't prove the arguments meet it"
        } else {
            "the arguments never meet it"
        };
        let mut error = Diagnostic::error(
            Code::RequiresUnproven,
            format!("this `goto` may not meet the `requires` of `{name}`"),
            check.span,
            why,
        );
        for i in failing {
            error = error.with_secondary(state.requires[i].span, "required here");
        }
        diagnostics.emit(
            error.with_help("add `else { … }` for when it doesn't, or test the same condition in an `if` around the `goto`"),
        );
    }
}
