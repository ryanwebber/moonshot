//! The overlay verifier on one program: the classes it finds, sharing it allows, and sharing it
//! refuses, each case a word moved onto another's.

use syntax::{SourceMap, index::Idx};

use super::*;
use crate::{Compilation, Options, compile, mir::SlotId};

// main's `a` is captured by the arm, so live from its write through `settle` to the arm. `twice`'s
// temporary is dead once it returns. `settle`'s `n` is read once, then only a restart reads it.
const PROGRAM: &str = "
state main () {
    let a: int = 3;
    let b: int = twice(n: a);
    goto settle(n: b + 1) then {
        settled(v) => {
            $tests::set_raw(slot: 0, value: v + a);
            goto finish(k: v);
        },
    }
}

state settle (n: int) exits { settled(v: int), } {
    let m = n + 2;
    $tests::set_raw(slot: 1, value: m);
    exit settled(v: m);
}

state finish (k: int) {
    $tests::set_raw(slot: 2, value: k);
    done;
}

sub twice(n: int) -> int {
    return n + n;
}
";

fn compiled(source: &str) -> Compilation {
    compiled_with(source, Options::default())
}

fn compiled_with(source: &str, options: Options) -> Compilation {
    let mut sources = SourceMap::new();
    let entry = sources.add("main.moon", source);
    let c = compile(sources, entry, options);
    assert!(!c.has_errors(), "{}", c.render_diagnostics());
    c
}

fn instance(c: &Compilation, name: &str) -> InstanceId {
    let lir = c.lir().unwrap();
    lir.instances
        .iter_enumerated()
        .find(|(_, body)| c.interner.get(body.name) == name)
        .unwrap_or_else(|| panic!("no instance {name}"))
        .0
}

fn slot(n: usize) -> FrameSlot {
    FrameSlot::Mir(SlotId::new(n))
}

/// Moves `what`'s part to the offset of `onto`'s, then checks.
fn shared(c: &Compilation, what: (&str, FrameSlot), onto: (&str, FrameSlot)) -> Result<Classes, Vec<VerifyError>> {
    let mut frames = c.frames().unwrap().clone();
    let to = frames.workspaces[instance(c, onto.0)].offset(onto.1);
    frames.workspaces[instance(c, what.0)].move_part(what.1, to);
    check(c.lir().unwrap(), &frames)
}

#[track_caller]
fn assert_refused(result: Result<Classes, Vec<VerifyError>>, what: &str) {
    let errors = result.expect_err("the sharing is refused");
    assert!(
        errors.iter().any(|e| e.what.contains(what)),
        "expected {what:?}, got {errors:#?}"
    );
}

#[test]
fn the_classes() {
    let c = compiled(PROGRAM);
    let classes = check(c.lir().unwrap(), c.frames().unwrap()).unwrap();
    let class = |name, s| classes.get(instance(&c, name), s);
    // Parameters a restart resumes with, and a capture an arm reads after one.
    assert_eq!(class("settle", slot(0)), Some(Class::RestartLive));
    assert_eq!(class("main.then.settled", slot(0)), Some(Class::RestartLive));
    assert_eq!(class("main", slot(0)), Some(Class::RestartLive));
    // What main's save copies into settle's `n`, which a restart in the save copies again.
    assert_eq!(class("main", slot(2)), Some(Class::SaveInput));
    // Gone by the next checkpoint.
    assert_eq!(class("main", slot(1)), Some(Class::Transient));
    assert_eq!(class("twice", slot(1)), Some(Class::Transient));
    assert_eq!(class("twice", FrameSlot::ReturnAddress), Some(Class::Transient));
}

#[test]
fn a_yield_makes_a_word_yield_live() {
    // With another job, the loop's head yields, and `a` is live there.
    let c = compiled(
        "
job OTHER (priority: 10) {
    state start () {
        done;
    }
}

state main () {
    let a: int = 3;
    var i: int = 0;
    while i < 2 bound 2 {
        i = i + 1;
    }
    $core::start(OTHER);
    $tests::set_raw(slot: 0, value: a + i);
    done;
}
",
    );
    let classes = check(c.lir().unwrap(), c.frames().unwrap()).unwrap();
    assert_eq!(classes.get(instance(&c, "main"), slot(0)), Some(Class::YieldLive));
}

#[test]
fn words_never_live_at_once_may_share() {
    let c = compiled(PROGRAM);
    // `twice`'s temporary is dead before main's `b` is written: an exchange into `b` reads
    // nothing of what it held.
    shared(&c, ("twice", slot(1)), ("main", slot(1))).unwrap();
    // Two states' temporaries: one state's are dead when the next starts.
    shared(&c, ("finish", slot(0)), ("twice", slot(1))).unwrap();
}

#[test]
fn a_word_live_across_a_call_is_refused() {
    let c = compiled(PROGRAM);
    // `b` holds nothing during the call, but `a` does.
    assert_refused(shared(&c, ("twice", slot(1)), ("main", slot(0))), "i0.s0");
}

#[test]
fn a_parameter_a_restart_reads_is_refused() {
    let c = compiled(PROGRAM);
    // `m` is written after the last read of `n`, so only a restart, which reads `n` again, makes
    // them interfere.
    assert_refused(
        shared(&c, ("settle", slot(2)), ("settle", slot(0))),
        "is written while i1.s0 is live",
    );
}

#[test]
fn a_save_input_is_refused_in_its_save() {
    let c = compiled(PROGRAM);
    // main's save reads the argument, then writes settle's site word: a restart in the save runs
    // it again and reads the argument again.
    assert_refused(
        shared(&c, ("settle", slot(1)), ("main", slot(2))),
        "i1.s1 is written while i0.s2 is live",
    );
}

#[test]
fn a_capture_is_live_through_the_target() {
    let c = compiled(PROGRAM);
    // The arm reads main's `a` after `settle` has run.
    assert_refused(shared(&c, ("settle", slot(2)), ("main", slot(0))), "i0.s0");
}

#[test]
fn contexts_never_share() {
    let c = compiled(
        "
task TICK (every: 1cs) {
    sub run() {
        let t: int = 1;
        $tests::set_raw(slot: 1, value: t);
    }
}

state main () {
    let a: int = 3;
    $core::arm(TICK, at: $clock::now());
    $tests::set_raw(slot: 0, value: a);
    done;
}
",
    );
    assert_refused(
        shared(&c, ("TICK.run", slot(0)), ("main", slot(0))),
        "run in different contexts",
    );
}

/// The words each `TS` of the poison writes in `name`'s code, in order.
fn poisoned(c: &Compilation, name: &str) -> Vec<String> {
    let lir = c.lir().unwrap();
    let poison = lir
        .consts
        .iter_enumerated()
        .find(|&(_, &k)| k == Words::Single(Word::from_bits(POISON)))
        .unwrap()
        .0;
    let items = &lir.instances[instance(c, name)].items;
    items
        .windows(2)
        .filter_map(|pair| match pair {
            [
                Item::Insn {
                    op: Op::Caf,
                    operand: Operand::Const(k),
                    ..
                },
                Item::Insn { op: Op::Ts, operand, .. },
            ] if *k == poison => Some(operand.to_string()),
            _ => None,
        })
        .collect()
}

#[test]
fn poison_writes_the_words_dead_at_entry() {
    let c = compiled_with(
        PROGRAM,
        Options {
            poison: true,
            ..Options::default()
        },
    );
    // `settle`'s `n` is its input; `m` and a temporary aren't. `twice`'s prologue writes its
    // return address, and its parameter is an input.
    assert_eq!(poisoned(&c, "settle"), ["i1.s1", "i1.s2"]);
    assert_eq!(poisoned(&c, "twice"), ["i3.rv", "i3.s1"]);
    // The arm's `v` is an input; it reads main's `a` in place, so main's words aren't its own.
    assert_eq!(poisoned(&c, "main"), ["i0.s0", "i0.s1", "i0.s2"]);
    assert_eq!(poisoned(&c, "main.then.settled"), ["i5.s2"]);
    // It still passes.
    check(c.lir().unwrap(), c.frames().unwrap()).unwrap();
}
