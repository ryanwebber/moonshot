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
    assert!(!c.has_untimed_errors(), "{}", c.render_diagnostics());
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
fn tasks_never_share_with_jobs() {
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

/// P63 lists A and B, P64 lists C; D is in no program.
const PROGRAMS: &str = "
job A(priority: 12) {
    state start () {
        goto hold(t: 1);
    }

    state hold (t: int) {
        goto wait(for: 1cs) then goto $program::select(next: P64);
    }
}

job B(priority: 12) {
    state start () {
        goto hold(t: 2);
    }

    state hold (t: int) {
        goto wait(for: 1cs) then goto hold(t: t);
    }
}

job C(priority: 12) {
    state start () {
        goto hold(t: 3);
    }

    state hold (t: int) {
        goto wait(for: 1cs) then goto hold(t: t);
    }
}

job D(priority: 12) {
    state start () {
        goto hold(t: 4);
    }

    state hold (t: int) {
        goto wait(for: 1cs) then goto hold(t: t);
    }
}

program P63(number: 63) { A, B }

program P64(number: 64) { C }

state main () {
    $core::start(D);
    goto $program::select(next: P63);
}
";

/// The words of `FRAMES` the workspaces of the job `name`'s states and subs take.
fn job_words(c: &Compilation, name: &str) -> BTreeSet<u32> {
    let row = c
        .lir()
        .unwrap()
        .jobs
        .iter()
        .find(|job| c.interner.get(job.name) == name)
        .unwrap()
        .row;
    c.frames()
        .unwrap()
        .workspaces
        .iter_enumerated()
        .filter(|&(id, _)| c.lir().unwrap().instances[id].context == Context::Job(row))
        .flat_map(|(_, ws)| ws.words())
        .collect()
}

#[test]
fn jobs_share_words_only_with_jobs_they_never_run_with() {
    let c = compiled(PROGRAMS, None);
    let job = |name: &str| job_words(&c, name);
    let (a, b, cj, d) = (job("A"), job("B"), job("C"), job("D"));
    assert!(a.is_disjoint(&b), "A and B, one program's, share words");
    assert!(
        !cj.is_disjoint(&a.union(&b).copied().collect()),
        "C shares none of P63's words"
    );
    for (name, other) in [("A", &a), ("B", &b), ("C", &cj)] {
        assert!(d.is_disjoint(other), "D, in no program, shares {name}'s words");
    }
}

/// A and B run together; each calls `twice`, which never yields, and holds `t` across a wait.
/// B's start waits with `wait_until`, as `b` does, so to the verifier the arm of `b`'s wait,
/// which reads `k` and `y` in place, is reachable from B's start (tests/programs
/// overlay_capture_across_programs.moon).
const CAPTURE_AT_START: &str = "
type R = { a: int, b: int, c: int };
var v: R = R { a: 1, b: 2, c: 3 };

job A (priority: 20) {
    state start () {
        goto a(x: v);
    }
}

state a (x: R) {
    v = x;
    if x.a > 5 {
        goto $program::select(next: P2);
    }
    goto wait(for: 10cs) then goto a(x: R { a: wrap(x.a + 1), b: x.b, c: x.c });
}

job B (priority: 22) {
    state start () {
        let n = v;
        goto wait_until(time: $clock::now() + 10cs) then goto b(x: n, k: 0);
    }
}

state b (x: R, k: int) {
    let y = R { a: wrap(x.a + 1), b: x.b, c: x.c };
    goto wait_until(time: $clock::now() + 10cs) then goto b(x: y, k: wrap(k + 1));
}

program P1 (number: 1) { A }
program P2 (number: 2) { B }

state main () {
    goto $program::select(next: P1);
}
";

#[test]
fn a_capture_shares_with_no_other_job() {
    let c = compiled(CAPTURE_AT_START, None);
    let a = job_words(&c, "A");
    assert!(!a.is_disjoint(&job_words(&c, "B")), "B shares none of A's words");
    for (slot, what) in [(1, "k"), (2, "y")] {
        assert!(part(&c, "b", slot).is_disjoint(&a), "b's capture {what} shares A's words");
    }
}

// A stores to `g`, so its `twice` reads A's working copy, and B's reads `g`: a copy each.
const TRANSIENTS: &str = "
var g: int = 0;

sub twice(x: int) -> int {
    let y = wrap(x + g);
    return y;
}

job A(priority: 12) {
    state start () {
        goto hold(t: 1);
    }

    state hold (t: int) {
        g = t;
        $tests::set_raw(slot: 0, value: twice(x: t));
        $tests::set_raw(slot: 2, value: twice(x: 1));
        goto wait(for: 1cs) then goto hold(t: wrap(t + 1));
    }
}

job B(priority: 12) {
    state start () {
        goto hold(t: 2);
    }

    state hold (t: int) {
        $tests::set_raw(slot: 1, value: twice(x: t));
        $tests::set_raw(slot: 3, value: twice(x: 1));
        goto wait(for: 1cs) then goto hold(t: wrap(t + 1));
    }
}

state main () {
    $core::start(A);
    $core::start(B);
    done;
}
";

#[test]
fn jobs_that_run_together_share_only_what_no_switch_keeps() {
    let c = compiled(TRANSIENTS, None);
    let lir = c.lir().unwrap();
    let ws = &c.frames().unwrap().workspaces;
    let twice: Vec<BTreeSet<u32>> = lir
        .instances
        .iter_enumerated()
        .filter(|(_, body)| c.interner.get(body.name) == "twice")
        .map(|(id, _)| ws[id].words().collect())
        .collect();
    assert_eq!(twice.len(), 2, "a `twice` for each job");
    assert!(!twice[0].is_disjoint(&twice[1]), "A's and B's `twice` share no word");
    assert!(
        words(&c, "A.hold").is_disjoint(&words(&c, "B.hold")),
        "A's and B's `t` share a word"
    );
}

#[test]
fn a_sub_whose_code_is_the_same_in_each_job_has_one_copy() {
    let c = compiled(&TRANSIENTS.replace("x + g", "x + x").replace("g = t;", ""), None);
    let lir = c.lir().unwrap();
    let twice: Vec<_> = lir
        .instances
        .iter_enumerated()
        .filter(|(_, body)| c.interner.get(body.name) == "twice")
        .collect();
    assert_eq!(twice.len(), 1, "one `twice` for both jobs");
    let (id, body) = twice[0];
    assert_eq!(body.context, Context::Shared);
    let runs_in = &lir.runs_in()[id];
    assert_eq!(runs_in.len(), 2, "`twice` runs in {runs_in:?}");
    assert!(runs_in.iter().all(|c| matches!(c, Context::Job(_))));
    // Its words are apart from what either job's switches keep.
    let ws = &c.frames().unwrap().workspaces;
    let own: BTreeSet<u32> = ws[id].words().collect();
    for hold in ["A.hold", "B.hold"] {
        assert!(own.is_disjoint(&words(&c, hold)), "`twice` shares {hold}'s `t`");
    }
    assert!(c.overlay_errors().is_empty());
}

const SPANS: &str = "
state main () {
    $tests::set_raw(slot: 0, value: f(n: 3));
    done;
}

sub f(n: int) -> int {
    let a: int = wrap(n + 1);
    $tests::set_raw(slot: 1, value: a);
    let b: int = wrap(n + 2);
    return b;
}
";

#[test]
fn a_sub_s_temporaries_share_where_their_uses_don_t_meet() {
    let c = compiled(SPANS, None);
    let frame = c.lir().unwrap().instances[instance(&c, "f")].frame.words();
    assert!(words(&c, "f").len() < frame as usize, "f's {frame} words share none");
    assert!(c.overlay_errors().is_empty());
}

/// A span counts the operands of interpretive code too: `g` is last read by the `VXSC` after
/// `unit`'s region, so `unit`'s result can't take its words.
#[test]
fn a_span_reaches_a_use_in_interpretive_code() {
    let c = compiled(
        "
state main () {
    let r: vec<dp<B24, m>> = [1_740_000.0m, 0.0m, 0.0m];
    let g = f(r: r);
    $tests::set_raw(slot: 0, value: saturate((g[0] * 1000 / 1m/s2) as int));
    done;
}

sub f(r: vec<dp<B24, m>>) -> vec<dp<B1, m/s2>> {
    let d = abs(r);
    let g: dp<B1, m/s2> = ~4_902_777_900_000.0m3/s2 / d / d;
    return (unit(r) * g) as vec<dp<B1, m/s2>>;
}
",
        None,
    );
    assert!(c.overlay_errors().is_empty(), "{:?}", c.overlay_errors());
}

/// `not a or b` numbers a block before one that jumps to it; lowering puts the blocks of a sub
/// without a loop in an order where every jump goes forward, so its temporaries still share.
#[test]
fn a_sub_s_temporaries_share_after_an_or() {
    let c = compiled(
        "
state main () {
    $tests::set_raw(slot: 0, value: f(n: 3));
    done;
}

sub f(n: int) -> int {
    let a: int = wrap(n + 1);
    $tests::set_raw(slot: 1, value: a);
    if not (n > 2) or a > 9 {
        return 0;
    }
    let b: int = wrap(n + 2);
    return b;
}
",
        None,
    );
    let frame = c.lir().unwrap().instances[instance(&c, "f")].frame.words();
    assert!(words(&c, "f").len() < frame as usize, "f's {frame} words share none");
    assert!(c.overlay_errors().is_empty(), "{:?}", c.overlay_errors());
}

/// A loop widens the spans it meets: `s`, `i` and `a`, used round the loop, keep apart, but
/// `before`, used only ahead of it, takes the words of `s`, first written after it, and `after`
/// the words of `i`, last read in it.
#[test]
fn a_loop_keeps_apart_only_what_it_goes_round() {
    let c = compiled(
        "
state main () {
    $tests::set_raw(slot: 0, value: f(n: 3));
    done;
}

sub f(n: int) -> int {
    let before: int = wrap(n + 5);
    $tests::set_raw(slot: 1, value: before);
    var s: int = 0;
    for i in 1..3 {
        let a: int = wrap(n + i);
        s = wrap(s + a);
    }
    let after: int = wrap(s + 1);
    $tests::set_raw(slot: 2, value: after);
    return s;
}
",
        None,
    );
    let slot = |name: &str| {
        c.lir().unwrap().instances[instance(&c, "f")]
            .frame
            .slots
            .iter_enumerated()
            .find(|(_, s)| matches!(s.what, SlotUse::Local(n) if c.interner.get(n) == name))
            .unwrap_or_else(|| panic!("no slot {name}"))
            .0
            .index()
    };
    let [before, s, i, a, after] = ["before", "s", "i", "a", "after"].map(|n| part(&c, "f", slot(n)));
    for (x, y, what) in [(&s, &i, "`s` and `i`"), (&s, &a, "`s` and `a`"), (&i, &a, "`i` and `a`")] {
        assert!(x.is_disjoint(y), "the loop's {what} share");
    }
    assert!(!before.is_disjoint(&s), "`before` shares nothing the loop uses");
    assert!(!after.is_disjoint(&i), "`after` shares nothing the loop used");
    assert!(c.overlay_errors().is_empty(), "{:?}", c.overlay_errors());
}

const STATE: &str = "
state main () {
    goto go(n: 3);
}

state go (n: int) {
    let a: int = wrap(n + 1);
    $tests::set_raw(slot: 1, value: a);
    let b: int = wrap(n + 2);
    $tests::set_raw(slot: 2, value: b);
    let c: int = wrap(n + 3);
    goto next(m: c);
}

state next (m: int) {
    $tests::set_raw(slot: 0, value: m);
    done;
}
";

/// A state's temporaries share as a sub's do (rule 1b): a restart resumes it at its entry,
/// before every span. Its parameter `n` (s0) and `c` (s3), which the goto's save routine reads
/// and a restart in it reads again, keep words of their own.
#[test]
fn a_state_s_temporaries_share_but_not_a_save_s_inputs() {
    let c = compiled(STATE, None);
    let [n, a, b, c3] = [0, 1, 2, 3].map(|s| part(&c, "go", s));
    assert_eq!(a, b, "`a` and `b` don't share");
    for (name, other) in [("n", &n), ("a", &a)] {
        assert!(c3.is_disjoint(other), "the save input `c` shares {name}'s words");
    }
    assert!(n.is_disjoint(&a), "the parameter shares a temporary's words");
    assert!(c.overlay_errors().is_empty(), "{:?}", c.overlay_errors());
}

#[test]
fn a_sub_reads_by_reference_the_one_place_every_call_passes() {
    let c = compiled(
        "
type P = { a: int, b: int };

state main () {
    let p = P { a: 1, b: 2 };
    $tests::set_raw(slot: 0, value: once(p: p));
    $tests::set_raw(slot: 1, value: twice(p: p));
    $tests::set_raw(slot: 2, value: twice(p: P { a: 3, b: 4 }));
    done;
}

sub once(p: P) -> int {
    return wrap(p.a + p.b);
}

sub twice(p: P) -> int {
    return wrap(p.a - p.b);
}
",
        None,
    );
    let lir = c.lir().unwrap();
    let param = |name: &str| lir.instances[instance(&c, name)].frame.slots[SlotId::new(0)].words;
    assert_eq!(param("once"), 0, "once copies its argument in");
    assert_eq!(param("twice"), 2, "twice reads one of two places");
}

/// Each mutation's layout, which the verifier must refuse.
/// Checks that `mutation` breaks `source`'s overlay with an error that gives `expected` as the reason
/// two words can't share, whole: "row 3 and row 4 can run at once" isn't matched by the error that goes on
/// ", and i5.s0 is live across a switch".
#[track_caller]
fn refused(source: &str, mutation: Mutation, expected: &str) {
    let c = compiled(source, Some(mutation));
    let errors = c.overlay_errors();
    let reason = format!("but {expected}");
    assert!(
        errors
            .iter()
            .any(|e| e.ends_with(&reason) || e.contains(&format!("{reason} at `"))),
        "{mutation:?}: expected {expected:?}, got {errors:#?}"
    );
    assert!(compiled(source, None).overlay_errors().is_empty());
}

#[test]
fn the_verifier_refuses_each_mutation() {
    refused(CHAIN, Mutation::ParamToTemporary, "i1.s1 is written while i1.s0 is live");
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
        "i1.s0 is written while i0.s1 is live",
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
        "i2.s1 is written while i0.s0 is live",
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
        "row 1 and interrupt can run at once",
    );
    refused(
        PROGRAMS,
        Mutation::JobOverJob,
        "row 3 and row 4 can run at once, and i15.s1 is live across a switch",
    );
    refused(
        TRANSIENTS,
        Mutation::YieldLiveOverJob,
        "row 3 and row 4 can run at once, and i15.s0 is live across a switch",
    );
    refused(
        &TRANSIENTS.replace("x + g", "x + x").replace("g = t;", ""),
        Mutation::SharedOverJob,
        "row 3 and row 4, which calls it, can run at once, and i16.s0 is live across a switch",
    );
    refused(
        "
state main () {
    let x: int = first(n: 1);
    $tests::set_raw(slot: 0, value: x);
    done;
}

sub first(n: int) -> int {
    let a: int = n + n;
    let m: int = second(n: n + 1);
    return m + a;
}

sub second(n: int) -> int {
    let b: int = n + n;
    return b;
}
",
        Mutation::CalleeOverCaller,
        "i2.ra is written while i1.ra is live",
    );
    refused(
        "
state main () {
    let a: int = 3;
    let b: int = a + 4;
    $tests::set_raw(slot: 0, value: a + b);
    done;
}
",
        Mutation::TemporaryOverTemporary,
        "i0.s1 is written while i0.s0 is live",
    );
    refused(
        "
state main () {
    $tests::set_raw(slot: 0, value: f(n: 3));
    done;
}

sub f(n: int) -> int {
    let a: int = wrap(n + 1);
    let b: int = wrap(n + 2);
    return wrap(a + b);
}
",
        Mutation::TemporaryOverTemporary,
        "i1.s3 is written while i1.s1 is live",
    );
}

/// `TC LIMIT`, on an overflow path, may read L (the sign, when A is ±0), and here L holds the
/// old second word of the `DXCH` that stores `n as dp<B28>`: so that word is live from the
/// state's entry, as the verifier sees it, and gets no span (`live_at_starts`). Range analysis
/// removes the check; `verify_analyses`, which program tests build with, keeps it.
#[test]
fn a_word_read_before_its_span_keeps_its_own() {
    let mut sources = SourceMap::new();
    let entry = sources.add(
        "main.moon",
        "
state main () {
    let a: sp<B3> = 2.50048828125;
    $tests::set_raw(slot: 0, value: a as dp<B10>);
    let n: int = 100;
    $tests::set_raw(slot: 1, value: (n as dp<B28>) as dp<B12>);
    done;
}
",
    );
    let options = Options {
        verify_analyses: true,
        ..Options::default()
    };
    let c = compile(sources, entry, options);
    assert!(!c.has_untimed_errors(), "{}", c.render_diagnostics());
}
