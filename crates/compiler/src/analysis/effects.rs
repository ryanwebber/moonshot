//! Effects (semantics 6.4): each body's effect, inferred over the call graph, and the rule that
//! places a `once` call.
//!
//! A body's effect is the strongest effect of anything it does: an `@asm` has the one it declares,
//! a call the callee's, and everything else is repeatable. The inference is a fixed point, so it
//! ends on a call cycle too, although [`super::check_recursion`] rejects those.
//!
//! After a restart, everything between the last checkpoint and the restart runs again, so a
//! `once` call in that stretch is made again. The rule narrows the stretch to the call itself:
//! from a `once` call, every path must reach a checkpoint (`done`, `goto` or `yield`)
//! through nothing but [`free`] statements. In a sub, which has no checkpoints, every
//! path must reach the `return`, so the rule at the sub's call site covers the call.

use syntax::{
    Code, Diagnostic, Diagnostics, Span,
    index::{Idx, IndexVec},
};

use crate::{
    effect::Effect,
    hir::{ArithMode, Guard},
    mir::{Block, BlockId, Body, BodyId, BodyKind, Mir, Rvalue, Stmt, Terminator},
    symbol::Interner,
};

/// Each body's effect, and the first thing it does that gives it that effect.
pub struct Effects {
    pub of: IndexVec<BodyId, Effect>,
    cause: IndexVec<BodyId, Option<Cause>>,
}

/// What makes a body `once`.
#[derive(Debug, Clone, Copy, PartialEq, Eq)]
enum Cause {
    /// An `@asm` that declares no effect.
    Asm(Span),
    /// A call to a `once` body.
    Call(BodyId, Span),
}

impl Effects {
    #[must_use]
    pub fn infer(mir: &Mir) -> Self {
        let mut effects = Effects {
            of: mir.bodies.iter().map(|_| Effect::Repeatable).collect(),
            cause: mir.bodies.iter().map(|_| None).collect(),
        };
        // Effects only grow, and there are two of them, so this ends.
        let mut changed = true;
        while changed {
            changed = false;
            for (id, body) in mir.bodies.iter_enumerated() {
                if effects.of[id] == Effect::Once {
                    continue;
                }
                let cause = body.blocks.iter().flat_map(|b| &b.stmts).find_map(|s| effects.once_cause(s));
                if let Some(cause) = cause {
                    effects.of[id] = Effect::Once;
                    effects.cause[id] = Some(cause);
                    changed = true;
                }
            }
        }
        effects
    }

    /// The effect of one statement.
    #[must_use]
    pub fn of_stmt(&self, stmt: &Stmt) -> Effect {
        match stmt {
            Stmt::Asm { effect, .. } => *effect,
            Stmt::Call { callee, .. } => self.of[*callee],
            Stmt::Assign { .. } | Stmt::SetRaw { .. } | Stmt::Fail { .. } | Stmt::Alarm { .. } => Effect::Repeatable,
        }
    }

    fn once_cause(&self, stmt: &Stmt) -> Option<Cause> {
        match stmt {
            Stmt::Asm {
                effect: Effect::Once,
                span,
                ..
            } => Some(Cause::Asm(*span)),
            Stmt::Call { callee, span, .. } if self.of[*callee] == Effect::Once => Some(Cause::Call(*callee, *span)),
            _ => None,
        }
    }

    /// Labels that say why `stmt`, a `once` statement, is `once`: down the chain of calls to the
    /// `@asm` at the bottom.
    fn explain(&self, mir: &Mir, interner: &Interner, stmt: &Stmt) -> (String, Vec<(Span, String)>) {
        let name = |b: BodyId| interner.get(mir.bodies[b].name).to_string();
        let asm = "an `@asm` is `once` unless it declares `effect: repeatable`".to_string();
        let mut labels = Vec::new();
        let (primary, mut next) = match self.once_cause(stmt).expect("a once statement") {
            Cause::Asm(_) => return (asm, labels),
            Cause::Call(callee, _) => (format!("`{}` is `once`", name(callee)), callee),
        };
        // No cycles: a body is `once` because of a body that became `once` before it.
        loop {
            match self.cause[next].expect("a once body has a cause") {
                Cause::Asm(span) => {
                    labels.push((span, format!("`{}` is `once` because of this: {asm}", name(next))));
                    break;
                }
                Cause::Call(callee, span) => {
                    labels.push((
                        span,
                        format!("`{}` is `once` because it calls `{}`", name(next), name(callee)),
                    ));
                    next = callee;
                }
            }
        }
        (primary, labels)
    }
}

/// A statement that may come between a `once` call and the checkpoint after it: one that makes
/// no call and can't fail. A failed check can end in a restart, and a call can take any time, and
/// either would widen the stretch a restart repeats the call from.
fn free(stmt: &Stmt) -> bool {
    match stmt {
        Stmt::Assign { rv, .. } => match rv {
            Rvalue::Use(_) | Rvalue::Neg(_) | Rvalue::Abs(_) | Rvalue::Mul { .. } | Rvalue::Now => true,
            Rvalue::Binary { mode, .. } => *mode != ArithMode::Checked,
            Rvalue::Div { guard, .. } => *guard != Guard::Checked,
            Rvalue::Convert { guard, .. } => *guard != Some(Guard::Checked),
        },
        Stmt::SetRaw { .. } => true,
        Stmt::Call { .. } | Stmt::Asm { .. } | Stmt::Fail { .. } | Stmt::Alarm { .. } => false,
    }
}

/// A point in a body: a statement, or the terminator when `stmt` is the block's length.
#[derive(Debug, Clone, Copy, PartialEq, Eq)]
struct Point {
    block: BlockId,
    stmt: usize,
}

/// What a path from a `once` call met before a checkpoint.
enum Hazard {
    /// A statement that isn't [`free`].
    Stmt(Point),
    /// A jump back to the call itself, with the jump's span.
    Loop(Span),
}

/// Checks where every `once` call is: in a state, just before a checkpoint; in a sub, just before
/// it returns.
pub fn check_once(mir: &Mir, effects: &Effects, interner: &Interner, diagnostics: &mut Diagnostics) {
    // Initialisers make no `once` call at all: that's their own rule, not this one.
    for body in mir.bodies.iter().filter(|b| b.kind != BodyKind::Init) {
        let reachable = body.reachable();
        for (block, b) in body.blocks.iter_enumerated() {
            if !reachable[block] {
                continue;
            }
            let mut i = 0;
            while i < b.stmts.len() {
                let run = Run::at(b, block, i);
                i = run.last + 1;
                let Some(call) = (run.first..=run.last).find(|&s| effects.of_stmt(&b.stmts[s]) == Effect::Once) else {
                    continue;
                };
                if let Some(hazard) = hazard_after(body, &run) {
                    let call = Point { block, stmt: call };
                    diagnostics.emit(once_error(mir, body, effects, interner, call, &hazard));
                }
            }
        }
    }
}

/// Statements `first..=last` of `block`, taken as one: a single statement, or a run of `@asm`
/// instructions one after another. Today's `@asm` is one instruction, and a run of them is the
/// block the language will write in one `@asm` (semantics 13), so the rule places the run.
struct Run {
    block: BlockId,
    first: usize,
    last: usize,
}

impl Run {
    fn at(b: &Block, block: BlockId, first: usize) -> Run {
        let is_asm = |s: &Stmt| matches!(s, Stmt::Asm { .. });
        let mut last = first;
        if is_asm(&b.stmts[first]) {
            while b.stmts.get(last + 1).is_some_and(is_asm) {
                last += 1;
            }
        }
        Run { block, first, last }
    }

    fn contains(&self, p: Point) -> bool {
        p.block == self.block && (self.first..=self.last).contains(&p.stmt)
    }
}

/// The first thing a path from `run` meets that isn't free, before it reaches the end the body's
/// kind needs, if there is one.
fn hazard_after(body: &Body, run: &Run) -> Option<Hazard> {
    let mut seen: IndexVec<BlockId, bool> = body.blocks.iter().map(|_| false).collect();
    // Each entry is a point to go on from, and the span of the jump that got there.
    let mut stack: Vec<(Point, Option<Span>)> = vec![(
        Point {
            block: run.block,
            stmt: run.last + 1,
        },
        None,
    )];
    while let Some((at, jump)) = stack.pop() {
        let block = &body.blocks[at.block];
        if let Some(offset) = block.stmts[at.stmt..].iter().position(|s| !free(s)) {
            let stmt = at.stmt + offset;
            // A loop back to the call is reported as the loop.
            if run.contains(Point { block: at.block, stmt }) {
                return Some(Hazard::Loop(jump.expect("the call is behind a jump")));
            }
            return Some(Hazard::Stmt(Point { block: at.block, stmt }));
        }
        match &block.term {
            // `done`, `goto` and `yield` are checkpoints: a yield commits before it waits.
            Terminator::Done { .. }
            | Terminator::GotoState { .. }
            | Terminator::Yield { .. }
            | Terminator::Unreachable { .. } => {}
            // A state has no `return`, and a sub's is where its caller takes over.
            Terminator::Return { .. } => {}
            term @ (Terminator::Goto { .. } | Terminator::Branch { .. }) => {
                for next in term.successors() {
                    if !seen[next] {
                        seen[next] = true;
                        stack.push((Point { block: next, stmt: 0 }, Some(term.span())));
                    }
                }
            }
        }
    }
    None
}

/// Where a restart after `call` goes back to: the checkpoints a path to the call last passed,
/// each a `yield` or the state's entry. Empty in a sub, whose caller decides.
fn resume_points(body: &Body, call: Point) -> Vec<(Span, &'static str)> {
    if body.kind == BodyKind::Sub {
        return Vec::new();
    }
    let mut entry = false;
    let mut yields: Vec<Span> = Vec::new();
    let mut seen: IndexVec<BlockId, bool> = body.blocks.iter().map(|_| false).collect();
    seen[call.block] = true;
    let mut stack = vec![call.block];
    while let Some(block) = stack.pop() {
        entry |= block == BlockId::new(0);
        for (from, b) in body.blocks.iter_enumerated() {
            match &b.term {
                // A restart after this `yield` comes back to its `next`.
                Terminator::Yield { next, span, .. } if *next == block => {
                    if !yields.contains(span) {
                        yields.push(*span);
                    }
                }
                term if term.successors().contains(&block) && !seen[from] => {
                    seen[from] = true;
                    stack.push(from);
                }
                _ => {}
            }
        }
    }
    yields.sort_by_key(|s| s.lo);
    let mut points = Vec::new();
    if entry {
        points.push((
            body.span,
            "a restart after the call goes back to the state's entry, and makes it again",
        ));
    }
    for span in yields {
        points.push((
            span,
            "a restart after the call comes back to this `yield`, and makes it again",
        ));
    }
    points
}

fn once_error(mir: &Mir, body: &Body, effects: &Effects, interner: &Interner, call: Point, hazard: &Hazard) -> Diagnostic {
    let stmt = &body.blocks[call.block].stmts[call.stmt];
    let (label, why) = effects.explain(mir, interner, stmt);
    let span = stmt.span();
    let (code, message, note, help) = match body.kind {
        BodyKind::State => (
            Code::OnceBeforeCheckpoint,
            "a `once` call must be followed at once by a checkpoint",
            "a restart repeats everything since the last checkpoint, so a checkpoint straight after a `once` call keeps a restart from making it twice",
            "make the call the last thing before `done`, a `goto` or a `yield`, and work out what the checkpoint needs (a `goto`'s arguments, a `yield at`'s time) before the call",
        ),
        BodyKind::Sub => (
            Code::OnceNotLast,
            "a `once` call must be the last thing a sub does",
            "a sub that makes a `once` call is `once` itself, and the rule at its call site covers the call only if nothing runs after it",
            "make the call the last thing before the sub returns",
        ),
        BodyKind::Init => unreachable!("the once rule doesn't check initialisers"),
    };
    let mut d = Diagnostic::error(code, message, span, label);
    d = match hazard {
        Hazard::Stmt(p) => {
            let s = &body.blocks[p.block].stmts[p.stmt];
            let what = match s {
                Stmt::Call { .. } | Stmt::Asm { .. } | Stmt::Alarm { .. } => "this runs after it",
                _ => "this can fail after it",
            };
            let end = match body.kind {
                BodyKind::State => "before the next checkpoint",
                BodyKind::Sub => "before the sub returns",
                BodyKind::Init => unreachable!("the once rule doesn't check initialisers"),
            };
            d.with_secondary(s.span(), format!("{what}, {end}"))
        }
        Hazard::Loop(span) => d.with_secondary(*span, "the loop comes back to the call, with no checkpoint between"),
    };
    for (span, text) in resume_points(body, call) {
        d = d.with_secondary(span, text);
    }
    for (span, text) in why {
        d = d.with_secondary(span, text);
    }
    d.with_note(note).with_help(help)
}

/// Checks that a state's initialisers make no `once` call: a restart while a `goto` stages the
/// state's values runs them again, and there's no checkpoint inside them to stop it.
pub fn check_initialisers(mir: &Mir, effects: &Effects, interner: &Interner, diagnostics: &mut Diagnostics) {
    for (id, body) in mir.bodies.iter_enumerated() {
        if body.kind != BodyKind::Init || effects.of[id] == Effect::Repeatable {
            continue;
        }
        let reachable = body.reachable();
        let once = body
            .blocks
            .iter_enumerated()
            .filter(|(block, _)| reachable[*block])
            .flat_map(|(_, b)| &b.stmts)
            .filter(|s| effects.of_stmt(s) == Effect::Once);
        for stmt in once {
            let (label, why) = effects.explain(mir, interner, stmt);
            let mut d = Diagnostic::error(
                Code::OnceInInitialiser,
                "a state's initialisers may call only `repeatable` functions",
                stmt.span(),
                label,
            );
            for (span, text) in why {
                d = d.with_secondary(span, text);
            }
            // The state the initialisers belong to: an `Init` body's origin is the state's item.
            let state = body.origin.map_or(id, |f| mir.body_of[f]);
            diagnostics.emit(
                d.with_secondary(
                    body.span,
                    format!(
                        "a restart while entering `{}` runs its initialisers again",
                        interner.get(mir.bodies[state].name)
                    ),
                )
                .with_note(
                    "a `goto` stages the new state's values before it commits, and a restart before the commit stages them again",
                )
                .with_help("make the call in the state's body, just before a checkpoint, and assign the value there"),
            );
        }
    }
}
