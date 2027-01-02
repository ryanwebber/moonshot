//! The TC Trap (proposal load, 9.3): yaAGC arms it once every 5 ms (426.67 mct) and restarts the
//! AGC if the window held no instruction that sets its `ExecutedTC`, or held only such
//! instructions. So the program's code must not run as long as a window either way: this checks
//! the longest run of each kind, on every path of the instruction graph, against [`LIMIT`].
//!
//! `ExecutedTC` is set by `TC` (and `RETURN`, which is `TC Q`), `TCF` (and `NOOP`, `TCF` to the
//! next word), `CS`, `DXCH`, `TS` and `XCH`; by the instruction after a taken `BZF`, unless it's
//! an extended one (its `EXTEND` takes the transient); and by `INHINT` or `RELINT` after a taken
//! `BZF` or `BZMF` (yaAGC 0cfe36b, agc_engine.c). The graph says which way a branch went, so each
//! instruction's kind is exact on each path into it.
//!
//! A call into the runtime ends a run of either kind: its `TC` sets the flag, and every routine
//! has instructions of both kinds before it comes back. Nothing bounds the runtime's own runs, but
//! every yaAGC run has the trap on, and a test fails on the restart it causes. An interrupt between
//! two instructions only breaks a run, so the check leaves them out.

use std::collections::{HashMap, HashSet};

use agc::isa::Op;

use crate::{
    interface::Interface,
    lir::{
        InstanceId, Item, Lir,
        flow::{Edge, Graph, NodeId},
    },
    verify::{VerifyError, Where},
};

/// The longest a run of either kind may take: the window's 426 mct, less 5 for the counter
/// increments it can hold (at most 4 clock increments and a TIME2 overflow in 5 ms), less 11 for
/// the longest instruction that straddles its ends and the rounding. That is with no background: a
/// program's `background` load shortens it (load.md 9.3), which nothing checks yet (9.4).
pub const LIMIT: u32 = 410;

/// The two kinds of run the trap watches for.
#[derive(Debug, Clone, Copy, PartialEq, Eq, Hash)]
pub enum Kind {
    /// No instruction that sets `ExecutedTC`.
    NoTc,
    /// Only instructions that set it.
    OnlyTc,
}

/// The longest run of a kind: its cost, or `None` for a loop that is all of it, and the
/// instruction it starts at.
#[derive(Debug, Clone, Copy, PartialEq, Eq)]
pub struct Run {
    pub mct: Option<u32>,
    pub instance: InstanceId,
    pub item: usize,
}

/// How the instruction was reached, for the transient a taken branch leaves.
#[derive(Debug, Clone, Copy, PartialEq, Eq, Hash)]
enum After {
    Other,
    TakenBzf,
    TakenBzmf,
}

/// The longest runs of each kind in the program's code.
pub fn runs(lir: &Lir, interface: &Interface) -> Result<[Option<Run>; 2], Vec<VerifyError>> {
    let graph = Graph::build(lir, interface)?;
    let walk = Walk { lir, graph: &graph };
    Ok([Kind::NoTc, Kind::OnlyTc].map(|kind| walk.longest(kind)))
}

/// Checks both kinds of run against [`LIMIT`].
pub fn check(lir: &Lir, interface: &Interface) -> Result<(), Vec<VerifyError>> {
    let errors: Vec<VerifyError> = runs(lir, interface)?
        .into_iter()
        .zip([Kind::NoTc, Kind::OnlyTc])
        .filter_map(|(run, kind)| {
            let run = run?;
            let what = match kind {
                Kind::NoTc => "with no instruction that sets the TC Trap's flag (`TC`, `TCF`, `CS`, `DXCH`, `TS`, `XCH`)",
                Kind::OnlyTc => "of only instructions that set the TC Trap's flag (`TC`, `TCF`, `CS`, `DXCH`, `TS`, `XCH`)",
            };
            let found = match run.mct {
                None => format!("a loop {what}, from item {}", run.item),
                Some(mct) if mct > LIMIT => format!("a run of {mct} mct {what}, from item {}, past its {LIMIT}", run.item),
                Some(_) => return None,
            };
            Some(VerifyError::new(Where::Lir(Some(run.instance)), found))
        })
        .collect();
    if errors.is_empty() { Ok(()) } else { Err(errors) }
}

struct Walk<'a> {
    lir: &'a Lir,
    graph: &'a Graph,
}

impl Walk<'_> {
    fn op(&self, n: NodeId) -> Op {
        let node = &self.graph.nodes[n];
        match &self.lir.instances[node.instance].items[node.item] {
            Item::Insn { op, .. } => *op,
            _ => unreachable!("only instructions are nodes"),
        }
    }

    /// Whether node `n`, reached so, sets `ExecutedTC`.
    fn sets(&self, n: NodeId, after: After) -> bool {
        let op = self.op(n);
        let own = matches!(
            op,
            Op::Tc | Op::Tcf | Op::Noop | Op::Return | Op::Cs | Op::Dxch | Op::Ts | Op::Xch
        );
        let transient = match after {
            After::TakenBzf => !op.is_extended(),
            After::TakenBzmf => matches!(op, Op::Inhint | Op::Relint),
            After::Other => false,
        };
        own || transient
    }

    /// The next instructions in the same run, how each is reached, and what the edge costs.
    fn next(&self, n: NodeId) -> impl Iterator<Item = (NodeId, After, u32)> + '_ {
        let op = self.op(n);
        self.graph.nodes[n].succ.iter().filter_map(move |&(v, e)| match e {
            Edge::Next | Edge::Skip(_) | Edge::Pending | Edge::Cleared => Some((v, After::Other, 0)),
            Edge::Jump => Some((
                v,
                match op {
                    Op::Bzf => After::TakenBzf,
                    Op::Bzmf => After::TakenBzmf,
                    _ => After::Other,
                },
                0,
            )),
            // A branch that falls through takes one MCT more than one that jumps.
            Edge::NotTaken => Some((v, After::Other, 1)),
            // Through the runtime: a run of either kind ends there.
            Edge::Save | Edge::Saved | Edge::Call(_) => None,
        })
    }

    fn longest(&self, kind: Kind) -> Option<Run> {
        let mut memo = HashMap::new();
        let mut stack = HashSet::new();
        let mut best: Option<(Option<u32>, NodeId)> = None;
        let mut starts: Vec<(NodeId, After)> = (0..self.graph.nodes.len()).map(|n| (n, After::Other)).collect();
        for n in 0..self.graph.nodes.len() {
            starts.extend(self.next(n).filter(|&(_, a, _)| a != After::Other).map(|(v, a, _)| (v, a)));
        }
        for (n, after) in starts {
            if self.sets(n, after) != (kind == Kind::OnlyTc) {
                continue;
            }
            let mct = self.from(n, after, kind, &mut memo, &mut stack);
            let longer = match best {
                None => true,
                Some((None, _)) => false,
                Some((Some(b), _)) => mct.is_none_or(|m| m > b),
            };
            if longer {
                best = Some((mct, n));
            }
        }
        best.map(|(mct, n)| Run {
            mct,
            instance: self.graph.nodes[n].instance,
            item: self.graph.nodes[n].item,
        })
    }

    /// The longest run of `kind` from node `n`, which is of it: `None` if it can loop.
    fn from(
        &self,
        n: NodeId,
        after: After,
        kind: Kind,
        memo: &mut HashMap<(NodeId, After), Option<u32>>,
        stack: &mut HashSet<(NodeId, After)>,
    ) -> Option<u32> {
        let key = (n, after);
        if let Some(&m) = memo.get(&key) {
            return m;
        }
        if !stack.insert(key) {
            return None;
        }
        let mut rest = Some(0);
        for (v, a, edge) in self.next(n).collect::<Vec<_>>() {
            if self.sets(v, a) != (kind == Kind::OnlyTc) {
                rest = rest.map(|r| r.max(edge));
                continue;
            }
            rest = match (rest, self.from(v, a, kind, memo, stack)) {
                (Some(r), Some(m)) => Some(r.max(edge + m)),
                _ => None,
            };
        }
        stack.remove(&key);
        let mct = rest.map(|r| r + self.op(n).cost());
        memo.insert(key, mct);
        mct
    }
}

#[cfg(test)]
mod tests {
    use syntax::SourceMap;

    use super::*;
    use crate::{Options, compile, interface::interface};

    /// `main` with `x` in a word, `ca` of `CA x` and then `xch` of `XCH x`, before the exit's `TC`.
    fn asm(ca: usize, xch: usize) -> String {
        let line = |insn: &str, n: usize| format!("    @asm(effect: repeatable) {insn} (x);\n").repeat(n);
        format!(
            "state main () {{\n    var x: int = 1;\n{}{}    $tests::exit_with(value: x);\n    done;\n}}\n",
            line("CA", ca),
            line("XCH", xch)
        )
    }

    fn runs_of(source: &str) -> [Option<u32>; 2] {
        let mut sources = SourceMap::new();
        let entry = sources.add("main.moon", source);
        let c = compile(sources, entry, Options::default());
        assert!(!c.has_errors(), "{}", c.render_diagnostics());
        runs(c.lir().unwrap(), interface()).unwrap().map(|run| run.unwrap().mct)
    }

    /// The `CA`s after the first value's `XCH` are the run with no `TC`-like instruction, 2 mct
    /// each; the `XCH`s and the exit's `TC` are the run of only those.
    #[test]
    fn each_run_is_counted_from_the_op_costs() {
        assert_eq!(runs_of(&asm(30, 20)), [Some(60), Some(41)]);
        assert_eq!(runs_of(&asm(205, 3)), [Some(LIMIT), Some(7)]);
    }
}
