//! Which module-level `var`s need their writers' working copies.
//!
//! A restart drops what a body stored since its last save (proposal jobs-and-scheduler, 4.1).
//! The working copy is one way: the body stores to it, its saves commit it to the `var`, and a
//! restart into the body loads it again from the `var`. A store can do without it when it waits
//! for the save instead: the save copies the value stored to the `var`, as it copies a `goto`'s
//! arguments to the target's parameters. That's sound when, from the store to each save after it,
//!
//! - the body's code doesn't read the `var`, itself or through a sub: it would read what the last
//!   save committed, not the store;
//! - the value stays where it is: a constant, or one of the body's slots that nothing writes
//!   after the store and that isn't a parameter, which a save may write (a `goto` of a state to
//!   itself, an arm's in-place read);
//! - every path into the save stored it, and the same value.
//!
//! A restart before the save reruns the body from its entry, and it finds the `var` as the last
//! save left it. A restart in the save runs it again from the top (`REDOSAVS`), which reads the
//! same slot: the overlay keeps a save's inputs off the words the save writes, and the verifier
//! checks it.
//!
//! The saves are a state's `goto`s and `done`s and a task's `run`'s end. A `var` that a sub
//! stores to keeps its copy, and so does one with a store any of the rules refuse.

use std::collections::{BTreeMap, HashMap, HashSet};

use syntax::index::{Idx, IndexVec};

use crate::{
    hir::GlobalId,
    mir::{BlockId, Body, BodyId, BodyKind, Mir, Operand, Rvalue, Stmt, Terminator},
};

/// Where each `var`'s stores go: which keep a working copy, and for the others, what each save
/// commits.
#[derive(Debug, Default)]
pub struct Copies {
    /// The `var`s with a working copy (of those with writers).
    copied: HashSet<GlobalId>,
    /// For a `var` without one, the value each save commits: the block that ends in the save
    /// (a `goto`, `done` or a `run`'s end), and what the body stored to it on every path there.
    commits: HashMap<(BodyId, BlockId), Vec<(GlobalId, Operand)>>,
}

impl Copies {
    /// Works out which stores can wait for the save.
    #[must_use]
    pub fn find(mir: &Mir) -> Self {
        let mut refused: HashSet<GlobalId> = HashSet::new();
        let mut commits = HashMap::new();
        let mut reads = Reads::new(mir);
        for (id, body) in mir.bodies.iter_enumerated() {
            match body.kind {
                BodyKind::State | BodyKind::Run => {
                    for (block, stored) in pending(body, &mut reads, &mut refused) {
                        commits.insert((id, block), stored);
                    }
                }
                BodyKind::Sub => {
                    for stmt in body.blocks.iter().flat_map(|b| &b.stmts) {
                        if let Stmt::StoreGlobal { global, .. } = stmt {
                            refused.insert(*global);
                        }
                    }
                }
            }
        }
        for stored in commits.values_mut() {
            stored.retain(|(g, _)| !refused.contains(g));
        }
        commits.retain(|_, stored| !stored.is_empty());
        Copies {
            copied: refused,
            commits,
        }
    }

    /// Every `var` without a working copy: its stores go straight to it, which only a mutation
    /// does (`lower::Mutation::StoreInPlace`).
    #[must_use]
    pub fn none() -> Self {
        Copies::default()
    }

    /// Whether `g`'s writers keep a working copy of it (if it has writers).
    #[must_use]
    pub fn copied(&self, g: GlobalId) -> bool {
        self.copied.contains(&g)
    }

    /// What the save `block` of `body` ends in commits to `g`, when `g` has no copy and the body
    /// stored to it.
    #[must_use]
    pub fn commit(&self, body: BodyId, block: BlockId, g: GlobalId) -> Option<Operand> {
        self.commits
            .get(&(body, block))?
            .iter()
            .find_map(|&(global, value)| (global == g).then_some(value))
    }
}

/// What a body has stored to a `var` and not yet saved, at a point of its code.
#[derive(Debug, Clone, Copy, PartialEq, Eq)]
enum Pending {
    Stored(Operand),
    /// Stored on some paths here, or different values on different paths: a save can't commit it.
    Mixed,
}

/// Each block's pending stores where it ends in a save, and the `var`s whose stores can't wait
/// added to `refused`.
fn pending(body: &Body, reads: &mut Reads<'_>, refused: &mut HashSet<GlobalId>) -> Vec<(BlockId, Vec<(GlobalId, Operand)>)> {
    type State = BTreeMap<GlobalId, Pending>;
    let mut entry: IndexVec<BlockId, Option<State>> = body.blocks.iter().map(|_| None).collect();
    entry[BlockId::new(0)] = Some(State::new());
    let mut work = vec![BlockId::new(0)];
    let mut saves = BTreeMap::new();
    while let Some(b) = work.pop() {
        let mut state = entry[b].clone().expect("only reached blocks are on the list");
        for stmt in &body.blocks[b].stmts {
            // What it reads of a `var` it stored is the copy's, which there isn't.
            let read: Vec<GlobalId> = match stmt {
                Stmt::Assign {
                    rv: Rvalue::Global(g), ..
                } => vec![*g],
                Stmt::Call { callee, .. } => reads.of(*callee).iter().copied().collect(),
                _ => Vec::new(),
            };
            for g in read {
                if state.contains_key(&g) {
                    refused.insert(g);
                }
            }
            // The value a store left must stay put until the save.
            if let Some(written) = stmt.written() {
                for (&g, pending) in &state {
                    if let Pending::Stored(value) = pending
                        && value.slot() == Some(written)
                    {
                        refused.insert(g);
                    }
                }
            }
            if let Stmt::StoreGlobal { global, value, .. } = stmt {
                let param = value.slot().is_some_and(|s| s.index() < body.param_count as usize);
                if param {
                    refused.insert(*global);
                }
                state.insert(*global, Pending::Stored(*value));
            }
        }
        let term = &body.blocks[b].term;
        if matches!(term, Terminator::GotoState { .. } | Terminator::Done { .. })
            || (body.kind == BodyKind::Run && matches!(term, Terminator::Return { .. }))
        {
            let mut stored = Vec::new();
            for (&g, pending) in &state {
                match pending {
                    Pending::Stored(value) => stored.push((g, *value)),
                    Pending::Mixed => _ = refused.insert(g),
                }
            }
            saves.insert(b, stored);
        }
        for next in term.successors() {
            let joined = match &entry[next] {
                None => state.clone(),
                Some(old) => join(old, &state),
            };
            if entry[next].as_ref() != Some(&joined) {
                entry[next] = Some(joined);
                work.push(next);
            }
        }
    }
    saves.into_iter().collect()
}

/// Two paths' pending stores where they meet.
fn join(a: &BTreeMap<GlobalId, Pending>, b: &BTreeMap<GlobalId, Pending>) -> BTreeMap<GlobalId, Pending> {
    a.keys()
        .chain(b.keys())
        .map(|&g| {
            let pending = if a.get(&g) == b.get(&g) { a[&g] } else { Pending::Mixed };
            (g, pending)
        })
        .collect()
}

/// The `var`s a sub reads, itself or through the subs it calls.
struct Reads<'a> {
    mir: &'a Mir,
    of: HashMap<BodyId, HashSet<GlobalId>>,
}

impl<'a> Reads<'a> {
    fn new(mir: &'a Mir) -> Self {
        Reads { mir, of: HashMap::new() }
    }

    fn of(&mut self, sub: BodyId) -> &HashSet<GlobalId> {
        if !self.of.contains_key(&sub) {
            let mut reads = HashSet::new();
            let (mut seen, mut stack) = (HashSet::new(), vec![sub]);
            while let Some(id) = stack.pop() {
                if !seen.insert(id) {
                    continue;
                }
                for stmt in self.mir.bodies[id].blocks.iter().flat_map(|b| &b.stmts) {
                    match stmt {
                        Stmt::Call { callee, .. } => stack.push(*callee),
                        Stmt::Assign {
                            rv: Rvalue::Global(g), ..
                        } => _ = reads.insert(*g),
                        _ => {}
                    }
                }
            }
            self.of.insert(sub, reads);
        }
        &self.of[&sub]
    }
}
