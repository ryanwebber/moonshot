//! The overlay allocator on small programs: what shares and what doesn't, and that each
//! [`Mutation`] gives a layout the overlay verifier rejects.

use std::collections::BTreeSet;

use syntax::{SourceMap, index::Idx};

use super::*;
use crate::{Compilation, Options, compile};

fn compiled(source: &str, mutation: Option<Mutation>) -> Compilation {
    let mut sources = SourceMap::new();
    let entry = sources.add("main.moon", source);
    let c = compile(
        sources,
        entry,
        Options {
            mutation,
            ..Options::default()
        },
    );
    assert!(!c.has_errors(), "{}", c.render_diagnostics());
    c
}

fn instance(c: &Compilation, name: &str) -> InstanceId {
    c.lir()
        .unwrap()
        .instances
        .iter_enumerated()
        .find(|(_, body)| c.interner.get(body.name) == name)
        .unwrap_or_else(|| panic!("no instance {name}"))
        .0
}

/// The words of `FRAMES` a body's workspace takes.
fn words(c: &Compilation, name: &str) -> BTreeSet<u32> {
    c.frames().unwrap().workspaces[instance(c, name)].words().collect()
}

/// The words of one part of a body's workspace.
fn part(c: &Compilation, name: &str, slot: usize) -> BTreeSet<u32> {
    let id = instance(c, name);
    let ws = &c.frames().unwrap().workspaces[id];
    let slot = FrameSlot::Mir(SlotId::new(slot));
    let at = ws.offset(slot);
    let size = c.lir().unwrap().instances[id].frame.words_of(slot).unwrap();
    (at..at + u32::from(size)).collect()
}

const CHAIN: &str = "
state main () {
    let a: int = 3;
    goto halve(x: a + 1);
}

state halve (x: int) {
    let y = x / 2;
    goto report(z: y);
}

state report (z: int) {
    $tests::set_raw(slot: 0, value: z);
    done;
}
";

#[test]
fn a_job_s_states_share_a_union() {
    let c = compiled(CHAIN, None);
    // `main` is gone once it has saved into `halve`, so `halve`'s division scratch takes its words.
    assert!(!words(&c, "halve").is_disjoint(&words(&c, "main")));
    assert!(c.frames().unwrap().words < c.lir().unwrap().instances.iter().map(|b| b.frame.words()).sum());
}

#[test]
fn a_save_keeps_what_it_reads_from_what_it_writes() {
    let c = compiled(CHAIN, None);
    // `main`'s save reads its `a + 1` as it writes `halve`'s `x`; `halve`'s writes `report`'s `z`.
    assert!(part(&c, "halve", 0).is_disjoint(&words(&c, "main")));
    assert!(part(&c, "report", 0).is_disjoint(&words(&c, "halve")));
}

#[test]
fn subs_stack_along_the_call_graph() {
    let c = compiled(
        "
state main () {
    let a: int = outer(n: 3);
    let b: int = leaf(n: a);
    $tests::set_raw(slot: 0, value: b);
    done;
}

sub outer(n: int) -> int {
    return inner(n: n) + 1;
}

sub inner(n: int) -> int {
    return n + n;
}

sub leaf(n: int) -> int {
    return n - 1;
}
",
        None,
    );
    let (main, outer, inner, leaf) = (words(&c, "main"), words(&c, "outer"), words(&c, "inner"), words(&c, "leaf"));
    assert!(main.is_disjoint(&outer) && main.is_disjoint(&inner) && main.is_disjoint(&leaf));
    assert!(outer.is_disjoint(&inner));
    // `leaf` is on no chain with `outer` or `inner`.
    assert!(!leaf.is_disjoint(&outer.union(&inner).copied().collect()));
}

#[test]
fn a_capture_keeps_its_words() {
    let c = compiled(
        "
state main () {
    let a: int = 3;
    goto settle(n: a) then {
        settled(v) => {
            $tests::set_raw(slot: 0, value: v + a);
            done;
        },
    }
}

state settle (n: int) exits { settled(v: int), } {
    exit settled(v: twice(n: n));
}

sub twice(n: int) -> int {
    return n + n;
}
",
        None,
    );
    let a = part(&c, "main", 0);
    for name in ["settle", "twice", "main.then.settled"] {
        assert!(a.is_disjoint(&words(&c, name)), "{name} shares `a`'s word");
    }
}

#[test]
fn contexts_have_regions_of_their_own() {
    let c = compiled(
        "
task tick (every: 10cs) {
    sub run () {
        let t: int = 2;
        $tests::set_raw(slot: 1, value: t + 1);
    }
}

state main () {
    let a: int = 3;
    $core::arm(tick, at: $clock::now());
    $tests::set_raw(slot: 0, value: a + 1);
    goto finish(k: a);
}

state finish (k: int) {
    $core::disarm(tick);
    $tests::set_raw(slot: 2, value: k);
    done;
}
",
        None,
    );
    let run = words(&c, "tick.run");
    assert!(run.is_disjoint(&words(&c, "main")) && run.is_disjoint(&words(&c, "finish")));
}

/// Each mutation's layout, which the verifier must refuse.
#[track_caller]
fn refused(source: &str, mutation: Mutation) {
    let c = compiled(source, Some(mutation));
    assert!(!c.overlay_errors().is_empty(), "the verifier accepts {mutation:?}");
    assert!(compiled(source, None).overlay_errors().is_empty());
}

#[test]
fn the_verifier_refuses_each_mutation() {
    refused(CHAIN, Mutation::ParamToTemporary);
    refused(
        "
state main () {
    let y: int = 5;
    goto t(a: 7, b: y + 1);
}

state t (a: int, b: int) {
    $tests::set_raw(slot: 0, value: a + b);
    done;
}
",
        Mutation::SaveInputToTarget,
    );
    refused(
        "
state main () {
    let a: int = 3;
    goto settle(n: a) then {
        settled(v) => {
            $tests::set_raw(slot: 0, value: v + a);
            done;
        },
    }
}

state settle (n: int) exits { settled(v: int), } {
    exit settled(v: twice(n: n));
}

sub twice(n: int) -> int {
    let m = n + n;
    return m;
}
",
        Mutation::CaptureToSub,
    );
    refused(
        "
task tick (every: 10cs) {
    sub run () {
        let t: int = 2;
        $tests::set_raw(slot: 1, value: t + 1);
    }
}

state main () {
    let a: int = 3;
    $core::arm(tick, at: $clock::now());
    $tests::set_raw(slot: 0, value: a + 1);
    done;
}
",
        Mutation::TaskOverJob,
    );
}
