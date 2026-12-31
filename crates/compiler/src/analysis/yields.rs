//! Yield points (proposal jobs-and-scheduler, 2.4): where a job gives way, with
//! `CCS NEWJOB / TC CHANG1`, to a job of higher priority that's ready.
//!
//! A job yields at each state's entry and at the head of each loop, and nowhere else: between
//! yields it runs on, interrupts aside. Except from a committed action to its state's save: a
//! restart resumes every root from its last save, so a job that ran there and restarted, by
//! `goto restart` or a failed check under `OnError::Restart`, would run the action again. So in a
//! root that some other root can restart, a loop after an action has no yield, and nor has any
//! loop in a sub called there: the root's copy of the sub is *quiet*. That's the once rule
//! (E0412) across roots. A loop left without a yield keeps every lower-priority job waiting
//! while it runs, so each gets W0008, and the build report lists them.
//!
//! The interpreter may yield between any two of its ops, so interpretive code (`dp * dp`, `/` by
//! a `dp`, `dot`, `cross`, `abs` of a `vec`) can't be left without one as a loop can: in such a
//! root it's an error there (E0922).
//!
//! When no other root can restart, a yield can't replay an action, and every loop has one.
//!
//! Interpretive code with a basic form (`Body::interprets_where_it_can`) isn't refused there, nor
//! in a task or an abort program's job: [`Yields::basic`] lists where it lowers to the basic form.

use std::collections::{BTreeMap, BTreeSet};

use syntax::{Code, Diagnostic, Diagnostics, Span, index::IndexVec};

use crate::{
    analysis::{
        effects::is_action,
        ranges::{Facts, Point},
        roots::{Context, Roots},
    },
    hir::{JobId, OnError, RuntimeState},
    mir::{BlockId, Body, BodyId, BodyKind, Mir, Stmt, Terminator},
    symbol::{Interner, Symbol},
    types::Types,
};

/// Where each root's code yields.
pub struct Yields {
    /// Whether there's another job to yield to.
    several: bool,
    /// For each root, the loop heads that yield, by body.
    heads: Vec<BTreeSet<(BodyId, BlockId)>>,
    /// The loops left without a yield, by root.
    pub quiet_loops: Vec<Vec<QuietLoop>>,
    /// The statements with a basic form that can't run on the interpreter: in code a task or
    /// an abort program's job reaches, or after an action as E0922 says.
    pub basic: BTreeSet<(BodyId, Point)>,
}

/// A loop with no yield, so that no other root runs while it does.
#[derive(Debug, Clone, Copy, PartialEq, Eq)]
pub struct QuietLoop {
    pub body: BodyId,
    pub span: Span,
}

impl Yields {
    /// Whether a state yields at its entry: when the program has a job other than its own.
    #[must_use]
    pub fn at_entry(&self) -> bool {
        self.several
    }

    /// Whether the head of a loop, `block` of `body` in root `root`, yields. A block that heads
    /// no loop never does.
    #[must_use]
    pub fn at_head(&self, root: usize, body: BodyId, block: BlockId) -> bool {
        self.several && self.heads[root].contains(&(body, block))
    }

    /// Places each root's yields, and reports each loop left without one (W0008).
    /// Reports interpretive code where a yield could replay an action, too (E0922).
    pub fn find(
        mir: &Mir,
        types: &Types,
        facts: &Facts,
        roots: &Roots,
        interner: &Interner,
        diagnostics: &mut Diagnostics,
    ) -> Yields {
        let restarts: Vec<bool> = (0..roots.jobs.len()).map(|r| can_restart(mir, facts, roots, r)).collect();
        let after: IndexVec<BodyId, IndexVec<BlockId, bool>> = mir
            .bodies
            .iter_enumerated()
            .map(|(id, body)| after_action(mir, facts, id, body))
            .collect();
        let mut yields = Yields {
            several: roots.jobs.len() > 1,
            heads: Vec::new(),
            quiet_loops: Vec::new(),
            basic: BTreeSet::new(),
        };
        // A task runs in the interrupted job's interpreter, and an abort program's job in one
        // stretch (E0921, E0916).
        let aborts: BTreeSet<JobId> = roots
            .programs
            .iter()
            .flat_map(|&p| mir.programs[mir.programs[p].abort].jobs.iter().copied())
            .collect();
        let refused = roots.contexts().filter(|&c| match c {
            Context::Job(r) => aborts.contains(&roots.jobs[r]),
            Context::Interrupt => true,
        });
        for context in refused {
            for &id in &roots.reached(context).bodies {
                for (block, b) in mir.bodies[id].blocks.iter_enumerated() {
                    for (stmt, s) in b.stmts.iter().enumerate() {
                        if Body::interprets_where_it_can(s) {
                            yields.basic.insert((id, Point { block, stmt }));
                        }
                    }
                }
            }
        }
        for root in 0..roots.jobs.len() {
            let bodies = &roots.reached(Context::Job(root)).bodies;
            let guarded = restarts.iter().enumerate().any(|(other, &can)| can && other != root);
            let quiet = if guarded {
                quiet_subs(mir, facts, bodies, &after)
            } else {
                BTreeSet::new()
            };
            let mut heads = BTreeSet::new();
            let mut quiet_loops = Vec::new();
            for &id in bodies.iter().filter(|_| guarded) {
                interpretive_after_action(
                    mir,
                    types,
                    facts,
                    id,
                    quiet.contains(&id),
                    &after[id],
                    |op, point, span, action| {
                        let Some(op) = op else {
                            yields.basic.insert((id, point));
                            return;
                        };
                        let job = interner.get(mir.jobs[roots.jobs[root]].name);
                        let in_sub = quiet.contains(&id).then(|| interner.get(mir.bodies[id].name));
                        diagnostics.emit(after_commit(op, job, in_sub, span, action));
                    },
                );
            }
            for &id in bodies {
                let body = &mir.bodies[id];
                for (head, span) in loop_heads(facts, id, body) {
                    if quiet.contains(&id) || (guarded && after[id][head]) {
                        quiet_loops.push(QuietLoop { body: id, span });
                        let in_sub = quiet.contains(&id).then_some(body.name);
                        diagnostics.warn(no_yield(mir, roots, root, in_sub, interner, span));
                    } else {
                        heads.insert((id, head));
                    }
                }
            }
            yields.heads.push(heads);
            yields.quiet_loops.push(quiet_loops);
        }
        yields
    }
}

/// Whether root `root` can restart the program on purpose: its `on_error` is `Restart`, or its
/// code reaches a `goto restart`. A GOJAM can come anywhere, and the once rule allows for it.
fn can_restart(mir: &Mir, facts: &Facts, roots: &Roots, root: usize) -> bool {
    mir.jobs[roots.jobs[root]].on_error == OnError::Restart
        || roots.reached(Context::Job(root)).bodies.iter().any(|&id| {
            mir.bodies[id].blocks.iter_enumerated().any(|(block, b)| {
                facts.live(id, block)
                    && matches!(
                        b.term,
                        Terminator::GotoRuntime {
                            state: RuntimeState::Restart,
                            ..
                        }
                    )
            })
        })
}

/// The blocks a branch at the end of `block` can go to, as compiled.
fn successors(facts: &Facts, id: BodyId, body: &Body, block: BlockId) -> Vec<BlockId> {
    match facts.decided(id, block) {
        Some(only) => vec![only],
        None => body.blocks[block].term.successors(),
    }
}

/// The blocks a path from an action in `body` may reach, before the state's save or the sub's
/// return: those that start after an action has happened.
fn after_action(mir: &Mir, facts: &Facts, id: BodyId, body: &Body) -> IndexVec<BlockId, bool> {
    let mut after: IndexVec<BlockId, bool> = body.blocks.iter().map(|_| false).collect();
    let mut work: Vec<BlockId> = body
        .blocks
        .iter_enumerated()
        .filter(|&(block, b)| facts.live(id, block) && b.stmts.iter().any(|s| is_action(mir, s)))
        .flat_map(|(block, _)| successors(facts, id, body, block))
        .collect();
    while let Some(block) = work.pop() {
        if !after[block] {
            after[block] = true;
            work.extend(successors(facts, id, body, block));
        }
    }
    after
}

/// The subs whose copy in a root is quiet: those called after an action, and those a quiet sub
/// calls, of the root's `bodies`. `after` holds the blocks after an action in each body.
fn quiet_subs(
    mir: &Mir,
    facts: &Facts,
    bodies: &[BodyId],
    after: &IndexVec<BodyId, IndexVec<BlockId, bool>>,
) -> BTreeSet<BodyId> {
    let mut quiet = BTreeSet::new();
    let mut work = Vec::new();
    for &id in bodies {
        for (block, b) in mir.bodies[id].blocks.iter_enumerated() {
            if !facts.live(id, block) {
                continue;
            }
            let mut acted = after[id][block];
            for stmt in &b.stmts {
                if let Stmt::Call { callee, .. } = stmt
                    && acted
                {
                    work.push(*callee);
                }
                acted |= is_action(mir, stmt);
            }
        }
    }
    while let Some(id) = work.pop() {
        if !quiet.insert(id) {
            continue;
        }
        for (block, b) in mir.bodies[id].blocks.iter_enumerated() {
            if facts.live(id, block) {
                work.extend(b.stmts.iter().filter_map(|s| match s {
                    Stmt::Call { callee, .. } => Some(*callee),
                    _ => None,
                }));
            }
        }
    }
    debug_assert!(quiet.iter().all(|&id| mir.bodies[id].kind == BodyKind::Sub));
    quiet
}

/// Calls `found` with each interpretive statement of `id` that may run after an action, before
/// the save or the return, and the first action in the body if it has one: every statement, if
/// the body is a `quiet` sub. Its op is `None` when it has a basic form.
fn interpretive_after_action(
    mir: &Mir,
    types: &Types,
    facts: &Facts,
    id: BodyId,
    quiet: bool,
    after: &IndexVec<BlockId, bool>,
    mut found: impl FnMut(Option<&'static str>, Point, Span, Option<Span>),
) {
    let body = &mir.bodies[id];
    let live = || body.blocks.iter_enumerated().filter(|&(block, _)| facts.live(id, block));
    let first = live().flat_map(|(_, b)| &b.stmts).find(|s| is_action(mir, s)).map(Stmt::span);
    for (block, b) in live() {
        let mut acted = quiet || after[block];
        for (i, stmt) in b.stmts.iter().enumerate() {
            if acted {
                let point = Point { block, stmt: i };
                if let Some(op) = body.interprets(stmt, types) {
                    found(Some(op), point, stmt.span(), first);
                } else if Body::interprets_where_it_can(stmt) {
                    found(None, point, stmt.span(), first);
                }
            }
            acted |= is_action(mir, stmt);
        }
    }
}

/// E0922, for interpretive code `op` in `job` after an action, or in `in_sub`, a sub called
/// there.
fn after_commit(op: &str, job: &str, in_sub: Option<&str>, span: Span, action: Option<Span>) -> Diagnostic {
    let where_ = match in_sub {
        Some(sub) => format!("`{sub}` is called after a committed action"),
        None => "it may run after a committed action".to_string(),
    };
    let mut d = Diagnostic::error(
        Code::InterpreterAfterCommit,
        format!("{op} after a committed action in `{job}`"),
        span,
        "this runs on the interpreter, which may yield between any two ops",
    );
    if let Some(action) = action {
        d = d.with_secondary(action, "committed here");
    }
    d.with_note(format!(
        "{where_}, before the state saves: a restart another job made at a yield there would run the action again"
    ))
    .with_help("move it before the action, or into the next state; `dp` times an `sp` doesn't run on the interpreter")
}

/// The heads of the loops in `body` that some path goes round, each with the loop statement.
fn loop_heads(facts: &Facts, id: BodyId, body: &Body) -> BTreeMap<BlockId, Span> {
    body.loops
        .iter()
        .filter(|l| facts.live(id, l.back))
        .map(|l| (l.head, l.span))
        .collect()
}

/// W0008, for a loop in root `root`'s code after an action, or in `in_sub`, a sub called there.
fn no_yield(mir: &Mir, roots: &Roots, root: usize, in_sub: Option<Symbol>, interner: &Interner, span: Span) -> Diagnostic {
    let job = interner.get(mir.jobs[roots.jobs[root]].name);
    let where_ = match in_sub {
        Some(sub) => format!("`{}` is called after a committed action", interner.get(sub)),
        None => "it may run after a committed action".to_string(),
    };
    Diagnostic::warning(
        Code::LoopWithoutYield,
        format!("this loop doesn't yield in `{job}`"),
        span,
        "no job of lower priority runs while it does",
    )
    .with_note(format!(
        "{where_}, before the state saves: a restart another job made there would run the action again"
    ))
    .with_help("move the loop before the action, or into the next state")
}

#[cfg(test)]
mod tests {
    use agc::runtime::Symbol as Runtime;
    use syntax::SourceMap;

    use crate::{
        Compilation, Options, compile,
        lir::{Item, Operand},
    };

    fn compiled(text: &str) -> Compilation {
        let mut sources = SourceMap::new();
        let entry = sources.add("main.moon", text);
        compile(sources, entry, Options::default())
    }

    /// How many yields the instance named `name` has.
    fn yields_in(c: &Compilation, name: &str) -> usize {
        let body = c.instance(name).unwrap_or_else(|| panic!("`{name}` is lowered"));
        body.items
            .iter()
            .filter(|item| {
                matches!(
                    item,
                    Item::Insn {
                        operand: Operand::Runtime(Runtime::Chang1),
                        ..
                    }
                )
            })
            .count()
    }

    const PULSE: &str = "sub pulse () once { var x: int = 0; commit { @asm CA (x); @asm TS (x); } }\n";

    fn fire(other: &str) -> String {
        format!(
            "job FIRE (priority: 5) {{\n\
             \x20   state start () {{\n\
             \x20       var a: int = 0;\n\
             \x20       for i in 1..3 {{ a = wrap(a + i); }}\n\
             \x20       commit pulse();\n\
             \x20       for i in 1..3 {{ a = wrap(a + i); }}\n\
             \x20       let n = count();\n\
             \x20       done;\n\
             \x20   }}\n\
             \x20   sub count () -> int {{ var n: int = 0; for i in 1..4 {{ n = wrap(n + 1); }} return n; }}\n\
             }}\n\
             job OTHER ({other}) {{ state start () {{ done; }} }}\n\
             state main () {{ $core::start(FIRE); $core::start(OTHER); done; }}\n\
             {PULSE}"
        )
    }

    #[test]
    fn a_state_yields_at_its_entry_and_each_loop() {
        let c = compiled(&fire("priority: 9"));
        assert!(!c.has_errors(), "{}", c.render_diagnostics());
        assert!(c.diagnostics().is_empty(), "{}", c.render_diagnostics());
        assert_eq!(yields_in(&c, "FIRE.start"), 3);
        assert_eq!(yields_in(&c, "FIRE.count"), 1);
        assert_eq!(yields_in(&c, "main"), 1);
    }

    #[test]
    fn no_loop_yields_after_an_action_when_another_job_can_restart() {
        for other in [
            "priority: 9, on_error: OnError::Restart",
            "priority: 9) { state start () { goto restart(alarm: 0o4001); } } job UNUSED (priority: 1",
        ] {
            let c = compiled(&fire(other));
            assert!(!c.has_errors(), "{}", c.render_diagnostics());
            // The entry and the loop before the action; the sub called after it is quiet.
            assert_eq!(yields_in(&c, "FIRE.start"), 2, "{other}");
            assert_eq!(yields_in(&c, "FIRE.count"), 0, "{other}");
            let codes: Vec<&str> = c.diagnostics().iter().map(|d| d.code.as_str()).collect();
            assert_eq!(codes, ["W0008", "W0008"], "{other}");
        }
    }

    #[test]
    fn a_job_that_restarts_only_itself_keeps_its_yields() {
        let c = compiled(
            &fire("priority: 9").replace("job FIRE (priority: 5)", "job FIRE (priority: 5, on_error: OnError::Restart)"),
        );
        assert!(!c.has_errors(), "{}", c.render_diagnostics());
        assert_eq!(yields_in(&c, "FIRE.start"), 3);
    }

    #[test]
    fn a_program_with_one_job_has_no_yields() {
        let c = compiled("state main () { var a: int = 0; for i in 1..3 { a = wrap(a + i); } done; }\n");
        assert!(!c.has_errors(), "{}", c.render_diagnostics());
        assert_eq!(yields_in(&c, "main"), 0);
        assert_eq!(yields_in(&c, "MAIN.start"), 0);
    }
}
