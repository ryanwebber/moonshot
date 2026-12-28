//! What each `goto … then` saves, and how big each state's return area is (proposal
//! state-exits, 6).
//!
//! A `goto T(…) then { … }` is one of `T`'s sites. With `T`'s arguments it saves its site number,
//! which `exit` dispatches on, and a return area holding the caller's values that the site's arms
//! read. If an arm hands its home's exits on (`goto home(..)` with no `then`), the caller's own
//! pending return goes in the area too. `T`'s area is the largest any of its sites needs, which is
//! bounded because the `then`s can't form a cycle (E0425).

use std::collections::HashMap;

use syntax::{
    Code, Diagnostic, Diagnostics, Span,
    index::{Idx, IndexVec},
};

use crate::{
    hir::{ExitIdx, FnId, Hir, LocalId, SiteIdx},
    symbol::Interner,
    types::{Ty, TyId, Types},
};

/// The returns of a whole program.
#[derive(Default)]
pub struct Returns {
    /// Each state with exits: its sites, and its area.
    targets: HashMap<FnId, Target>,
}

struct Target {
    sites: IndexVec<SiteIdx, Site>,
    /// `Ty::Words`, the area's size, if any site saves something.
    area: Option<TyId>,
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
    /// Each of `caller`'s locals that an arm reads, and the word of the area it's saved at.
    pub saved: Vec<(LocalId, u32)>,
    /// Where `home`'s pending return is saved, if an arm hands it on: its site word, then its
    /// area.
    pub ret: Option<u32>,
    /// How many words of the area it uses.
    pub words: u32,
}

impl Returns {
    /// The sites of `target`, a state with exits.
    #[must_use]
    pub fn sites(&self, target: FnId) -> &IndexVec<SiteIdx, Site> {
        &self.targets[&target].sites
    }

    /// The type of `state`'s return area, if it has exits and a site saves something.
    #[must_use]
    pub fn area(&self, state: FnId) -> Option<TyId> {
        self.targets.get(&state).and_then(|t| t.area)
    }

    /// Every site, by target and in order.
    pub fn all(&self) -> impl Iterator<Item = (FnId, SiteIdx, &Site)> {
        let mut targets: Vec<_> = self.targets.iter().collect();
        targets.sort_by_key(|&(&id, _)| id);
        targets
            .into_iter()
            .flat_map(|(&id, t)| t.sites.iter_enumerated().map(move |(s, site)| (id, s, site)))
    }
}

/// Lays out every site's saved values and sizes every area, or reports the cycles (E0425).
pub fn returns(hir: &Hir, types: &mut Types, interner: &Interner, diagnostics: &mut Diagnostics) -> Option<Returns> {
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
                saved: Vec::new(),
                ret: None,
                words: 0,
            });
        }
        let site = &mut sites[arm.site];
        debug_assert_eq!(site.arms.len(), arm.exit.index());
        site.arms.push(id);
        let caller = &hir.fns[arm.caller];
        for &(_, local) in &arm.captures {
            if !site.saved.iter().any(|&(l, _)| l == local) {
                site.saved.push((local, site.words));
                site.words += types.words(caller.locals[local].ty);
            }
        }
        if arm.keeps_return {
            site.ret = Some(0);
        }
    }

    if !acyclic(hir, &targets, interner, diagnostics) {
        return None;
    }

    // Each area is sized after those of the homes whose returns its sites save.
    let mut sized: HashMap<FnId, u32> = HashMap::new();
    let ids: Vec<FnId> = targets.keys().copied().collect();
    for id in ids {
        size(id, &mut targets, &mut sized);
    }
    let targets = targets
        .into_iter()
        .map(|(id, sites)| {
            let area = (sized[&id] > 0).then(|| types.intern(Ty::Words(sized[&id])));
            (id, Target { sites, area })
        })
        .collect();
    Some(Returns { targets })
}

/// `id`'s area, placing each pending return a site saves after the values.
fn size(id: FnId, targets: &mut HashMap<FnId, IndexVec<SiteIdx, Site>>, sized: &mut HashMap<FnId, u32>) -> u32 {
    if let Some(&n) = sized.get(&id) {
        return n;
    }
    let homes: Vec<(SiteIdx, FnId)> = targets[&id]
        .iter_enumerated()
        .filter(|(_, s)| s.ret.is_some())
        .map(|(i, s)| (i, s.home))
        .collect();
    for (i, home) in homes {
        let ret = 1 + size(home, targets, sized);
        let site = &mut targets.get_mut(&id).expect("a target")[i];
        site.ret = Some(site.words);
        site.words += ret;
    }
    let n = targets[&id].iter().map(|s| s.words).max().unwrap_or(0);
    sized.insert(id, n);
    n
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
