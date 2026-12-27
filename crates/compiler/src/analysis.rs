//! Whole-program analyses over MIR. They return facts or diagnostics and never change MIR.
//!
//! Phase 0 has one: every function has a single static workspace, so a call cycle would
//! overwrite a frame that's still in use. Recursion, direct or not, is an error.

use syntax::{
    Diagnostic, Span,
    index::{Idx, IndexVec},
};

use crate::{
    codes::E_RECURSION,
    mir::BodyId,
    mir::{Mir, Stmt},
};

/// Who calls whom: each body's callees in the order they're first called, with the span of
/// that first call.
pub struct CallGraph {
    pub calls: IndexVec<BodyId, Vec<(BodyId, Span)>>,
}

impl CallGraph {
    pub fn build(mir: &Mir) -> Self {
        let calls = mir
            .bodies
            .iter()
            .map(|body| {
                let mut callees: Vec<(BodyId, Span)> = Vec::new();
                for stmt in body.blocks.iter().flat_map(|b| &b.stmts) {
                    if let Stmt::Call { callee, span, .. } = stmt
                        && !callees.iter().any(|(c, _)| c == callee)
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
pub fn check_recursion(mir: &Mir, graph: &CallGraph, diagnostics: &mut Vec<Diagnostic>) {
    let mut marks = vec![Mark::New; mir.bodies.len()];
    for root in mir.bodies.ids() {
        if marks[root.index()] == Mark::New {
            visit(root, mir, graph, &mut marks, &mut Vec::new(), diagnostics);
        }
    }
}

/// `path` holds, for each body from the root down, the call it made to the next one.
fn visit(
    f: BodyId,
    mir: &Mir,
    graph: &CallGraph,
    marks: &mut [Mark],
    path: &mut Vec<(BodyId, Span)>,
    diagnostics: &mut Vec<Diagnostic>,
) {
    marks[f.index()] = Mark::OnPath;
    for &(callee, span) in &graph.calls[f] {
        path.push((f, span));
        match marks[callee.index()] {
            Mark::New => visit(callee, mir, graph, marks, path, diagnostics),
            Mark::OnPath => {
                let start = path.iter().position(|(caller, _)| *caller == callee).expect("on the path");
                diagnostics.push(recursion_error(mir, &path[start..]));
            }
            Mark::Done => {}
        }
        path.pop();
    }
    marks[f.index()] = Mark::Done;
}

/// `cycle` is each call in the cycle as (caller, span of its call to the next one); the last
/// one calls the first.
fn recursion_error(mir: &Mir, cycle: &[(BodyId, Span)]) -> Diagnostic {
    let name = |f: BodyId| mir.bodies[f].name.as_str();
    let callee_of = |i: usize| cycle[(i + 1) % cycle.len()].0;
    let mut names: Vec<&str> = cycle.iter().map(|(f, _)| name(*f)).collect();
    names.push(name(cycle[0].0));

    let last = cycle.len() - 1;
    let (caller, span) = cycle[last];
    let mut d = Diagnostic::error(
        E_RECURSION,
        format!("recursion isn't supported: {}", names.join(" -> ")),
        span,
        format!("`{}` calls `{}` here", name(caller), name(callee_of(last))),
    );
    for (i, &(caller, span)) in cycle[..last].iter().enumerate() {
        d = d.with_secondary(span, format!("`{}` calls `{}` here", name(caller), name(callee_of(i))));
    }
    d.with_note("each sub has one static workspace, so it can't be called again while it's running")
}
