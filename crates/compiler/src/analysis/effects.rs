//! The once rule (semantics 6.4): a committed action can't happen twice because of a failure in
//! the program.
//!
//! An action is a call to a `once` sub, or a plain `@asm`; `resolve` has made sure each one is
//! committed. A restart runs the state the job is in again from the top, so from an action to the
//! state's `goto` or `done`, nothing may fail. In a `once` sub the stretch runs from its action to
//! its `return`, and the rule at its caller covers the rest, where the call is the action.
//!
//! The rule runs after range analysis, so a check that can't fail is no hazard, and a branch
//! that always goes one way is followed that way only.

use std::collections::{HashMap, HashSet};

use syntax::{Code, Diagnostic, Diagnostics, Span, index::IndexVec};

use crate::{
    alarm::Check,
    analysis::ranges::{Facts, Outcome, Point},
    effect::Effect,
    hir::{Guard, RuntimeState},
    mir::{BlockId, Body, BodyId, BodyKind, Mir, Stmt, Terminator},
    symbol::Interner,
};

/// What can fail.
#[derive(Debug, Clone, Copy, PartialEq, Eq)]
enum Failure {
    /// A check range analysis didn't remove.
    Check(Check),
    /// A call to a sub that can fail.
    Call(BodyId),
    /// A `goto restart`, which runs the state again from its entry on purpose.
    Restart,
}

struct Rule<'a> {
    mir: &'a Mir,
    facts: &'a Facts,
    /// The checks that may fail, at each point of each body.
    checks: HashMap<(BodyId, Point), Check>,
    /// Whether anything in each body can fail.
    can_fail: IndexVec<BodyId, bool>,
}

impl Rule<'_> {
    fn failure(&self, body: BodyId, point: Point, stmt: &Stmt) -> Option<Failure> {
        if let Some(&check) = self.checks.get(&(body, point)) {
            return Some(Failure::Check(check));
        }
        match stmt {
            Stmt::Call { callee, .. } if self.can_fail[*callee] => Some(Failure::Call(*callee)),
            _ => None,
        }
    }

    /// The blocks a branch at the end of `block` can go to.
    fn successors(&self, id: BodyId, body: &Body, block: BlockId) -> Vec<BlockId> {
        match self.facts.decided(id, block) {
            Some(only) => vec![only],
            None => body.blocks[block].term.successors(),
        }
    }

    /// The nearest thing that can fail on some path from just after `from` to the end of the body
    /// (a `goto`, `done` or `return`), with where it is. Of the failures the same number of
    /// branches away, it's the first in the source.
    fn failure_after(&self, id: BodyId, from: Point) -> Option<(Point, Failure)> {
        let body = &self.mir.bodies[id];
        let mut seen: IndexVec<BlockId, bool> = body.blocks.iter().map(|_| false).collect();
        let mut level = vec![Point {
            block: from.block,
            stmt: from.stmt + 1,
        }];
        while !level.is_empty() {
            let mut found = None;
            let mut next_level = Vec::new();
            for at in level {
                let stmts = &body.blocks[at.block].stmts;
                let first = stmts.iter().enumerate().skip(at.stmt).find_map(|(i, stmt)| {
                    let point = Point {
                        block: at.block,
                        stmt: i,
                    };
                    self.failure(id, point, stmt).map(|failure| (point, failure, stmt.span().lo))
                });
                // A `goto restart` fails at the end of its block, after the statements.
                let first = first.or_else(|| match &body.blocks[at.block].term {
                    term @ Terminator::GotoRuntime {
                        state: RuntimeState::Restart,
                        ..
                    } => {
                        let point = Point {
                            block: at.block,
                            stmt: stmts.len(),
                        };
                        Some((point, Failure::Restart, term.span().lo))
                    }
                    _ => None,
                });
                match (first, found) {
                    (Some(f), Some((_, _, lo))) if f.2 >= lo => {}
                    (Some(f), _) => found = Some(f),
                    (None, _) => {}
                }
                for next in self.successors(id, body, at.block) {
                    if !seen[next] {
                        seen[next] = true;
                        next_level.push(Point { block: next, stmt: 0 });
                    }
                }
            }
            if let Some((point, failure, _)) = found {
                return Some((point, failure));
            }
            level = next_level;
        }
        None
    }
}

/// Whether `stmt` is an action: a call to a `once` sub, or a plain `@asm`.
#[must_use]
pub fn is_action(mir: &Mir, stmt: &Stmt) -> bool {
    match stmt {
        Stmt::Asm { effect, .. } => *effect == Effect::Once,
        Stmt::Call { callee, .. } => mir.bodies[*callee].effect == Effect::Once,
        Stmt::Assign { .. }
        | Stmt::SetRaw { .. }
        | Stmt::TestEnd { .. }
        | Stmt::Fail { .. }
        | Stmt::Alarm { .. }
        | Stmt::StoreGlobal { .. }
        | Stmt::Request { .. }
        | Stmt::Arm { .. } => false,
    }
}

/// Reports each committed action that something after it, before the state saves, can make
/// happen twice (E0412).
pub fn check_once(mir: &Mir, facts: &Facts, interner: &Interner, diagnostics: &mut Diagnostics) {
    let checks = facts
        .checks()
        .iter()
        .filter(|c| c.guard == Guard::Checked && !matches!(c.outcome, Outcome::Removed(_)))
        .map(|c| ((c.body, c.point), c.check))
        .collect();
    let mut rule = Rule {
        mir,
        facts,
        checks,
        can_fail: mir.bodies.iter().map(|_| false).collect(),
    };
    // A body can fail if something in it can. There's no recursion, so this ends.
    let mut changed = true;
    while changed {
        changed = false;
        for (id, body) in mir.bodies.iter_enumerated() {
            if rule.can_fail[id] {
                continue;
            }
            let fails = body.blocks.iter_enumerated().any(|(block, b)| {
                facts.live(id, block)
                    && b.stmts
                        .iter()
                        .enumerate()
                        .any(|(stmt, s)| rule.failure(id, Point { block, stmt }, s).is_some())
            });
            if fails {
                rule.can_fail[id] = true;
                changed = true;
            }
        }
    }

    for (id, body) in mir.bodies.iter_enumerated() {
        // Each failure is reported once, at the first action it follows.
        let mut reported = HashSet::new();
        for (block, b) in body.blocks.iter_enumerated() {
            if !facts.live(id, block) {
                continue;
            }
            for (stmt, s) in b.stmts.iter().enumerate() {
                if !is_action(mir, s) {
                    continue;
                }
                let Some((at, failure)) = rule.failure_after(id, Point { block, stmt }) else {
                    continue;
                };
                if reported.insert(at) {
                    let b = &body.blocks[at.block];
                    let failed = b.stmts.get(at.stmt).map_or(b.term.span(), Stmt::span);
                    diagnostics.emit(could_fire_twice(mir, body, interner, s, failed, failure));
                }
            }
        }
    }
}

fn could_fire_twice(mir: &Mir, body: &Body, interner: &Interner, action: &Stmt, at: Span, failure: Failure) -> Diagnostic {
    let name = |b: &Body| interner.get(b.name).to_string();
    let what = match action {
        Stmt::Call { callee, .. } => format!("`{}`", name(&mir.bodies[*callee])),
        Stmt::Asm { op, .. } => format!("`@asm {}`", op.mnemonic()),
        _ => unreachable!("an action is a call or an `@asm`"),
    };
    let fails = match failure {
        Failure::Check(Check::Overflow) => "this can overflow".to_string(),
        Failure::Check(Check::Quotient) => "this quotient can be too large".to_string(),
        Failure::Check(Check::DivideByZero) => "this can divide by zero".to_string(),
        Failure::Check(Check::Narrowing) => "this can be out of its type's range".to_string(),
        Failure::Check(Check::LoopBound) => "this loop can run out of its bound".to_string(),
        Failure::Check(Check::User(_)) => "this check can fail".to_string(),
        Failure::Call(callee) => format!("`{}` can fail", name(&mir.bodies[callee])),
        Failure::Restart => "this restarts the computer".to_string(),
    };
    let again = match body.kind {
        BodyKind::State | BodyKind::Run => format!("a restart would run `{}` again from the top", name(body)),
        BodyKind::Sub => format!(
            "a restart would run the state that called `{}` again from the top",
            name(body)
        ),
    };
    Diagnostic::error(
        Code::CouldFireTwice,
        format!("{what} could fire twice"),
        action.span(),
        "committed here",
    )
    .with_secondary(at, format!("{fails}, and {again}"))
    .with_help(match failure {
        Failure::Restart => "after a `commit`, `goto abort(alarm: code)` instead: an abort runs nothing again",
        _ => "work out what can fail before the `commit`",
    })
}
