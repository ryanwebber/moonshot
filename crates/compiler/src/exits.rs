//! What each `goto … then` saves (proposal state-exits, 6).
//!
//! A `goto T(…) then { … }` is one of `T`'s sites. With `T`'s arguments it saves its site number,
//! which `exit` dispatches on; that word is all that's saved. The site's arms read the caller's
//! values in place, where the caller keeps them, and so does one that hands its home's exits on
//! (`goto home(..)` with no `then`), for the home's pending return.
//!
//! That's sound because nothing writes the caller's workspace between the site's save and the
//! arm's: only the caller's own body does, and a save into the caller. While the return is
//! pending, the job is in `T`, in an arm of `T` that keeps `T`'s return, or in a target one of
//! those went to with a `then`, and so on. None of them is the caller: that would be a cycle of
//! `then`s (E0425, checked below). Any other way on drops the return, so no arm of it runs: a
//! plain `goto` out of them (even into the caller, which then runs afresh), `done`, `abort` or
//! `restart`. The arm runs, and its own `goto` back into the caller is the first save that can
//! write what it reads: that `goto` copies an argument that reads another of the caller's
//! parameters first (mir_build). tests/programs/restart/arms_nested_in_place.moon,
//! arm_swaps.moon and arm_caller_reentered.moon force a GOJAM at each step.

use std::collections::HashMap;

use syntax::{
    Code, Diagnostic, Diagnostics, Span,
    index::{Idx, IndexVec},
};

use crate::{
    hir::{ExitIdx, FnId, Hir, LocalId, SiteIdx},
    symbol::Interner,
};

/// The returns of a whole program.
#[derive(Default)]
pub struct Returns {
    /// Each state with exits: its sites.
    targets: HashMap<FnId, IndexVec<SiteIdx, Site>>,
}

/// One `goto … then`.
pub struct Site {
    /// The function the `goto` is in.
    pub caller: FnId,
    /// The named state `caller` is or is an arm of.
    pub home: FnId,
    pub span: Span,
    /// Its arm for each of the target's exits.
    pub arms: IndexVec<ExitIdx, FnId>,
    /// Each of `caller`'s locals that an arm reads in place.
    pub reads: Vec<LocalId>,
    /// Whether an arm hands `home`'s pending return on, reading it in place.
    pub hands_on: bool,
}

impl Returns {
    /// The sites of `target`, a state with exits.
    #[must_use]
    pub fn sites(&self, target: FnId) -> &IndexVec<SiteIdx, Site> {
        &self.targets[&target]
    }

    /// Every site, by target and in order.
    pub fn all(&self) -> impl Iterator<Item = (FnId, SiteIdx, &Site)> {
        let mut targets: Vec<_> = self.targets.iter().collect();
        targets.sort_by_key(|&(&id, _)| id);
        targets
            .into_iter()
            .flat_map(|(&id, sites)| sites.iter_enumerated().map(move |(s, site)| (id, s, site)))
    }
}

/// Finds every site and what its arms read, or reports the cycles (E0425).
pub fn returns(hir: &Hir, interner: &Interner, diagnostics: &mut Diagnostics) -> Option<Returns> {
    let mut targets: HashMap<FnId, IndexVec<SiteIdx, Site>> = hir
        .fns
        .iter_enumerated()
        .filter(|(_, f)| !f.exits.is_empty())
        .map(|(id, _)| (id, IndexVec::new()))
        .collect();
    // The arms are made in order, a site's together, so each site appears at its first arm.
    for (id, f) in hir.fns.iter_enumerated() {
        let Some(arm) = &f.arm else { continue };
        let sites = targets.get_mut(&arm.target).expect("an arm's target has exits");
        if arm.site.index() == sites.len() {
            sites.push(Site {
                caller: arm.caller,
                home: arm.home,
                span: arm.goto,
                arms: IndexVec::new(),
                reads: Vec::new(),
                hands_on: false,
            });
        }
        let site = &mut sites[arm.site];
        debug_assert_eq!(site.arms.len(), arm.exit.index());
        site.arms.push(id);
        for &(_, local) in &arm.captures {
            if !site.reads.contains(&local) {
                site.reads.push(local);
            }
        }
        site.hands_on |= arm.keeps_return;
    }

    if !acyclic(hir, &targets, interner, diagnostics) {
        return None;
    }
    Some(Returns { targets })
}

/// Whether no state reaches itself through `goto … then`s, each from a state (or an arm of it)
/// to the target. Reports each cycle at the `goto` that closes it.
fn acyclic(
    hir: &Hir,
    targets: &HashMap<FnId, IndexVec<SiteIdx, Site>>,
    interner: &Interner,
    diagnostics: &mut Diagnostics,
) -> bool {
    #[derive(Clone, Copy, PartialEq)]
    enum Mark {
        New,
        Open,
        Done,
    }
    // From each home, the sites it (or an arm of it) is the caller of.
    let mut edges: HashMap<FnId, Vec<(FnId, Span)>> = HashMap::new();
    let mut ids: Vec<FnId> = targets.keys().copied().collect();
    ids.sort();
    for &target in &ids {
        for site in targets[&target].iter() {
            edges.entry(site.home).or_default().push((target, site.span));
        }
    }
    let mut homes: Vec<FnId> = edges.keys().copied().collect();
    homes.sort();
    let mut marks: HashMap<FnId, Mark> = HashMap::new();
    let mut ok = true;
    // Depth first, with the path so far, so that a cycle can be named.
    fn visit(
        id: FnId,
        edges: &HashMap<FnId, Vec<(FnId, Span)>>,
        marks: &mut HashMap<FnId, Mark>,
        path: &mut Vec<FnId>,
        cycle: &mut dyn FnMut(&[FnId], Span),
    ) {
        marks.insert(id, Mark::Open);
        path.push(id);
        for &(to, span) in edges.get(&id).map_or(&[][..], Vec::as_slice) {
            match marks.get(&to).copied().unwrap_or(Mark::New) {
                Mark::New => visit(to, edges, marks, path, cycle),
                Mark::Open => {
                    let from = path.iter().position(|&p| p == to).expect("an open state is on the path");
                    cycle(&path[from..], span);
                }
                Mark::Done => {}
            }
        }
        path.pop();
        marks.insert(id, Mark::Done);
    }
    for home in homes {
        if marks.get(&home).copied().unwrap_or(Mark::New) == Mark::New {
            visit(home, &edges, &mut marks, &mut Vec::new(), &mut |cycle, span| {
                ok = false;
                let names: Vec<String> = cycle
                    .iter()
                    .chain(cycle.first())
                    .map(|&f| format!("`{}`", hir.qualified_name(f, interner)))
                    .collect();
                diagnostics.emit(
                    Diagnostic::error(
                        Code::ThenCycle,
                        format!("these `goto … then`s go round in a cycle: {}", names.join(" → ")),
                        span,
                        "this one closes it",
                    )
                    .with_note("each `goto … then` saves a return until its target exits, so a cycle would need unbounded memory")
                    .with_help(
                        "an arm can go back to its own state with no `then`, `goto state(..)`, which hands the same return on",
                    ),
                );
            });
        }
    }
    ok
}
