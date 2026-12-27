//! MIR → MIR: makes each slot of a state that is live across a `yield` one of its values
//! (semantics 16.3). A restart after the yield's commit comes back to the yield with the state's
//! committed values, and only those: so whatever the code after it reads, and nothing after it
//! writes first, must be a value too. The slot keeps its type and its uses; only its kind
//! changes, to `Value(Promoted(..))`, which lowering gives a committed copy.
//!
//! Liveness is the usual backward fixpoint, and errs towards live: a write to part of a slot, or
//! by `@asm`, doesn't end the slot's life. Promoting a slot that didn't need it costs a few words
//! and a copy at each commit, never correctness.

use std::collections::BTreeSet;

use syntax::index::IndexVec;

use crate::mir::{
    AsmOperand, BlockId, Body, BodyKind, Cond, Operand, Place, Promoted, SlotId, SlotKind, Stmt, Terminator, ValueOrigin,
};

/// Promotes `body`'s slots live across a yield. Only a state yields.
pub fn promote(body: &mut Body) {
    if body.kind != BodyKind::State {
        return;
    }
    let yields: Vec<BlockId> = body.yields().collect();
    if yields.is_empty() {
        return;
    }
    let live_in = live_in(body);
    let mut across = BTreeSet::new();
    for block in yields {
        for target in body.blocks[block].term.successors() {
            across.extend(live_in[target].iter().copied());
        }
    }
    for slot in across {
        let decl = &mut body.slots[slot];
        decl.kind = match decl.kind {
            SlotKind::Local(name) => SlotKind::Value(ValueOrigin::Promoted(Promoted::Local(name))),
            SlotKind::Var(name) => SlotKind::Value(ValueOrigin::Promoted(Promoted::Var(name))),
            SlotKind::Temp => SlotKind::Value(ValueOrigin::Promoted(Promoted::Temp)),
            // A value already keeps its value; a state has no parameters.
            kind @ (SlotKind::Value(_) | SlotKind::Param(_)) => kind,
        };
    }
}

/// The slots live on entry to each block.
fn live_in(body: &Body) -> IndexVec<BlockId, BTreeSet<SlotId>> {
    let mut live: IndexVec<BlockId, BTreeSet<SlotId>> = body.blocks.iter().map(|_| BTreeSet::new()).collect();
    loop {
        let mut changed = false;
        // Backwards through the blocks converges faster, for code built in order.
        for (block, b) in body.blocks.iter_enumerated().rev() {
            let mut now: BTreeSet<SlotId> = BTreeSet::new();
            for next in b.term.successors() {
                now.extend(live[next].iter().copied());
            }
            now.extend(term_reads(&b.term));
            for stmt in b.stmts.iter().rev() {
                let (reads, kills) = stmt_effect(stmt);
                if let Some(kill) = kills {
                    now.remove(&kill);
                }
                now.extend(reads);
            }
            if now != live[block] {
                live[block] = now;
                changed = true;
            }
        }
        if !changed {
            return live;
        }
    }
}

/// The slots `stmt` reads, and the slot it writes whole, if it does.
fn stmt_effect(stmt: &Stmt) -> (Vec<SlotId>, Option<SlotId>) {
    let slots = |ops: &mut dyn Iterator<Item = Operand>| ops.filter_map(Operand::slot).collect::<Vec<_>>();
    match stmt {
        Stmt::Assign { dst, rv, .. } => {
            let mut operands = Vec::new();
            let _ = rv.clone().map_operands(|op| {
                operands.push(op);
                op
            });
            let mut reads = slots(&mut operands.into_iter());
            match dst {
                Place::Slot(s) => (reads, Some(*s)),
                // The rest of the slot lives on.
                Place::Part(p) => {
                    reads.push(p.slot);
                    (reads, None)
                }
            }
        }
        Stmt::Call { dst, args, .. } => (slots(&mut args.iter().copied()), *dst),
        Stmt::Asm {
            operand: AsmOperand::Slot(s),
            ..
        } => (vec![*s], None),
        Stmt::SetRaw { value, .. } => (value.slot().into_iter().collect(), None),
        Stmt::Asm { .. } | Stmt::Fail { .. } | Stmt::Alarm { .. } => (Vec::new(), None),
    }
}

/// The slots a terminator reads.
fn term_reads(term: &Terminator) -> Vec<SlotId> {
    let operands: Vec<Operand> = match term {
        Terminator::Branch {
            cond: Cond::Test(op), ..
        } => vec![*op],
        Terminator::Branch {
            cond: Cond::Compare { l, r, .. },
            ..
        } => vec![*l, *r],
        Terminator::Return { value, .. } => value.iter().copied().collect(),
        Terminator::GotoState { args, .. } => args.clone(),
        Terminator::Yield { wait, .. } => wait.iter().map(|&s| Operand::Slot(s)).collect(),
        Terminator::Goto { .. } | Terminator::Done { .. } | Terminator::Unreachable { .. } => Vec::new(),
    };
    operands.into_iter().filter_map(Operand::slot).collect()
}

#[cfg(test)]
mod tests {
    use syntax::SourceMap;

    use crate::{Options, Stage, compile};

    /// main's slot lines in the MIR dump: each slot's comment, such as `local a` or
    /// `value, promoted local a`.
    fn slots(text: &str) -> Vec<String> {
        let mut sources = SourceMap::new();
        let entry = sources.add("main.moon", text);
        let c = compile(sources, entry, Options::default());
        assert!(!c.has_errors(), "{}", c.render_diagnostics());
        let dump = c.dump(Stage::Mir).expect("it builds MIR");
        dump.lines()
            .skip(1)
            .take_while(|line| !line.trim_start().starts_with("bb"))
            .filter_map(|line| line.split_once("// ").map(|(_, what)| what.to_string()))
            .collect()
    }

    #[test]
    fn only_what_is_read_after_a_yield_is_promoted() {
        let slots = slots(
            "state main () [] {
                let before: int = 1;
                let kept: int = before + 1;
                var counted: int = 0;
                $tests::set_raw(slot: 0, value: before);
                yield;
                let after: int = kept + counted;
                counted = after;
                $tests::set_raw(slot: 1, value: counted);
                done;
            }",
        );
        assert_eq!(
            slots,
            [
                "local before",
                "value, promoted local kept",
                "value, promoted var counted",
                "local after"
            ]
        );
    }

    #[test]
    fn a_loop_counter_is_promoted() {
        let slots = slots(
            "state main () [] {
                for i in 0..3 {
                    yield;
                }
                done;
            }",
        );
        assert_eq!(slots, ["value, promoted local i"]);
    }

    #[test]
    fn a_deadline_is_a_value_and_a_state_without_yields_keeps_its_locals() {
        let slots = slots(
            "state main () [] {
                yield at $clock::now();
                done;
            }",
        );
        assert!(slots.iter().any(|s| s == "value, deadline"), "{slots:?}");
        let slots = self::slots(
            "state main () [] {
                let a: int = 1;
                $tests::set_raw(slot: 0, value: a);
                done;
            }",
        );
        assert_eq!(slots, ["local a"]);
    }
}
