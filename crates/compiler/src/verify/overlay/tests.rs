//! The overlay verifier on one program: sharing it allows, and sharing it refuses, each case a word moved onto another's.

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
    assert!(!c.has_untimed_errors(), "{}", c.render_diagnostics());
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
fn shared(c: &Compilation, what: (&str, FrameSlot), onto: (&str, FrameSlot)) -> Result<(), Vec<VerifyError>> {
    let mut frames = c.frames().unwrap().clone();
    let to = frames.workspaces[instance(c, onto.0)].offset(onto.1);
    frames.workspaces[instance(c, what.0)].move_part(what.1, to);
    check(c.lir().unwrap(), &frames)
}

/// Like [`assert_refused`], for two words refused a share: `why` is the whole reason, so that
/// "row 3 and row 4 can run at once" doesn't also match the error that goes on to name a word live
/// across a switch.
#[track_caller]
fn assert_refused_because(result: Result<(), Vec<VerifyError>>, why: &str) {
    let errors = result.expect_err("the sharing is refused");
    let why = format!("but {why}");
    assert!(
        errors
            .iter()
            .any(|e| e.what.ends_with(&why) || e.what.contains(&format!("{why} at `"))),
        "expected {why:?}, got {errors:#?}"
    );
}

#[track_caller]
fn assert_refused(result: Result<(), Vec<VerifyError>>, what: &str) {
    let errors = result.expect_err("the sharing is refused");
    assert!(
        errors.iter().any(|e| e.what.contains(what)),
        "expected {what:?}, got {errors:#?}"
    );
}

#[test]
fn words_never_live_at_once_may_share() {
    let c = compiled(PROGRAM);
    // `twice`'s temporary is dead before main's `b` is written: an exchange into `b` reads
    // nothing of what it held.
    shared(&c, ("twice", slot(1)), ("main", slot(1))).unwrap();
    // Two states' temporaries: one state's are dead when the next starts. (The DSKY job's words
    // may sit at that offset too, which a word of MAIN's live across a switch can't share.)
    let within_main: Vec<_> = shared(&c, ("finish", slot(0)), ("twice", slot(1)))
        .err()
        .into_iter()
        .flatten()
        .filter(|e| !e.what.contains("can run at once"))
        .collect();
    assert_eq!(within_main, []);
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
fn tasks_never_share_with_jobs() {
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
    assert_refused_because(
        shared(&c, ("TICK.run", slot(0)), ("main", slot(0))),
        "row 1 and interrupt can run at once",
    );
}

#[test]
fn jobs_share_only_with_jobs_they_never_run_with() {
    let c = compiled(
        "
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
        goto wait(for: 1cs) then goto hold(t: wrap(t + 1));
    }
}

program P63(number: 63) { A }

program P64(number: 64) { B }

state main () {
    let a: int = 3;
    $tests::set_raw(slot: 0, value: a);
    goto $program::select(next: P63);
}
",
    );
    // A and B are in programs that never run together. MAIN is in none, so it runs with both,
    // and B's `t` holds a value across its wait.
    let apart = shared(&c, ("A.hold", slot(0)), ("B.hold", slot(0)));
    assert!(apart.is_ok(), "{apart:#?}");
    assert_refused_because(
        shared(&c, ("B.hold", slot(0)), ("main", slot(0))),
        "row 1 and row 4 can run at once, and i20.s0 is live across a switch",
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

/// Compiles `source`, changes its LIR or its frames with `change`, then checks.
fn changed(source: &str, options: Options, change: impl FnOnce(&mut Compilation, &mut Frames)) -> Result<(), Vec<VerifyError>> {
    let mut c = compiled_with(source, options);
    let mut frames = c.frames().unwrap().clone();
    change(&mut c, &mut frames);
    check(c.lir().unwrap(), &frames)
}

/// `name`'s items, to change.
fn items<'c>(c: &'c mut Compilation, name: &str) -> &'c mut Vec<Item> {
    let i = instance(c, name);
    &mut c.lir.as_mut().unwrap().instances[i].items
}

/// Where the first instruction in `items` that `is` picks is.
fn find(items: &[Item], is: impl Fn(Op, &Operand) -> bool) -> usize {
    items
        .iter()
        .position(|item| matches!(item, Item::Insn { op, operand, .. } if is(*op, operand)))
        .expect("the instruction")
}

fn label(c: &Compilation, name: &str) -> Item {
    Item::Label(Label::Local(instance(c, name), 9999))
}

#[test]
fn an_operand_past_its_part_is_refused() {
    let refused = changed(PROGRAM, Options::default(), |c, _| {
        let items = items(c, "settle");
        let at = find(items, |_, operand| matches!(operand, Operand::Slot(_)));
        let Item::Insn {
            operand: Operand::Slot(slot),
            ..
        } = &mut items[at]
        else {
            unreachable!()
        };
        slot.word = 9;
    });
    assert_refused(refused, "names no word of a workspace");
}

#[test]
fn a_label_between_the_cadr_and_its_save_is_refused() {
    let refused = changed(PROGRAM, Options::default(), |c, _| {
        let label = label(c, "main");
        let items = items(c, "main");
        let at = find(items, |op, operand| {
            op == Op::Tc && *operand == Operand::Runtime(Symbol::Save)
        });
        items.insert(at, label);
    });
    assert_refused(refused, "`TC SAVE` that doesn't follow `CAF`");
}

#[test]
fn a_label_before_a_far_transfer_is_refused() {
    let options = Options {
        spread_banks: true,
        ..Options::default()
    };
    let refused = changed(PROGRAM, options, |c, _| {
        let label = label(c, "main");
        let items = items(c, "main");
        let at = find(items, |op, operand| {
            op == Op::Dxch && *operand == Operand::Runtime(Symbol::Fbank)
        });
        items.insert(at, label);
    });
    assert_refused(refused, "`DXCH FBANK` after neither");
}

#[test]
fn an_overflow_skip_onto_data_is_refused() {
    // Without its mark, the `TS` after `AD` can skip the next instruction, onto the data put after it.
    let source = "
state main () {
    let a: int = 3;
    $tests::set_raw(slot: 0, value: a + 1);
    done;
}
";
    let refused = changed(source, Options::default(), |c, _| {
        let items = items(c, "main");
        let at = items.iter().position(|item| matches!(item, Item::Fits)).expect("a mark");
        items.remove(at);
        items.insert(at + 2, Item::Data(Word::from_bits(0)));
    });
    assert_refused(refused, "can skip 2 words, onto data");
}

#[test]
fn an_overflow_skip_past_the_body_s_end_is_refused() {
    // Without its mark, the `TS` after `AD` can skip the next instruction, here the body's last.
    let source = "
state main () {
    let a: int = 3;
    $tests::set_raw(slot: 0, value: a + 1);
    done;
}
";
    let refused = changed(source, Options::default(), |c, _| {
        let items = items(c, "main");
        let at = items.iter().position(|item| matches!(item, Item::Fits)).expect("a mark");
        items.remove(at);
        let Item::Insn { span, .. } = items[at] else { unreachable!() };
        items.truncate(at + 1);
        items.push(Item::Insn {
            op: Op::Tcf,
            operand: Operand::Runtime(Symbol::Endofjob),
            span,
        });
    });
    assert_refused(refused, "can skip 2 words, past the body's end");
}

#[test]
fn a_double_word_op_on_a_part_s_last_word_is_refused() {
    // `finish`'s `k` is one word, so a `DCA` of it reads past its part.
    let refused = changed(PROGRAM, Options::default(), |c, _| {
        let items = items(c, "finish");
        let at = find(items, |_, operand| matches!(operand, Operand::Slot(_)));
        let Item::Insn { op, .. } = &mut items[at] else {
            unreachable!()
        };
        *op = Op::Dca;
    });
    assert_refused(refused, "names a workspace word with no second word");
}

/// Points `row`'s start, its resume table's point 1, at the sub `sub`, which no job starts in.
fn start_at_a_sub(c: &mut Compilation, row: u16, sub: &str) {
    let sub = instance(c, sub);
    let job = c
        .lir
        .as_mut()
        .unwrap()
        .jobs
        .iter_mut()
        .find(|job| job.row.number() == row)
        .expect("the job");
    job.resume.labels_mut()[0] = Label::Entry(sub);
}

#[test]
fn an_ownword_of_a_job_whose_start_has_no_code_is_refused() {
    // MAIN's saves test its own word, which can send it to its start.
    let refused = changed(PROGRAM, Options::default(), |c, _| start_at_a_sub(c, 1, "twice"));
    assert_refused(refused, "`TC OWNWORD` of row 1, whose start has no code");
}

// Two jobs in programs that never run together. B has no save, so no `TC OWNWORD` of its goes
// to its start.
const APART: &str = "
job A(priority: 12) {
    state start () {
        let t: int = 1;
        $tests::set_raw(slot: 1, value: t);
        goto $program::select(next: P64);
    }
}

job B(priority: 12) {
    state start () {
        let t: int = 2;
        $tests::set_raw(slot: 1, value: t);
        goto $tests::pass;
    }
}

sub idle() {
}

program P63(number: 63) { A }

program P64(number: 64) { B }

state main () {
    idle();
    goto $program::select(next: P63);
}
";

#[test]
fn a_job_whose_start_has_no_code_is_refused() {
    let refused = changed(APART, Options::default(), |c, _| start_at_a_sub(c, 4, "idle"));
    assert_refused(refused, "row 4's start has no code");
}

#[test]
fn jobs_apart_share_only_with_a_start_to_check() {
    let share = |c: &Compilation, frames: &mut Frames| {
        let to = frames.workspaces[instance(c, "A.start")].offset(slot(0));
        frames.workspaces[instance(c, "B.start")].move_part(slot(0), to);
    };
    let shared = changed(APART, Options::default(), |c, frames| share(c, frames));
    assert!(shared.is_ok(), "{shared:#?}");
    let refused = changed(APART, Options::default(), |c, frames| {
        share(c, frames);
        start_at_a_sub(c, 4, "idle");
    });
    assert_refused_because(refused, "row 4 has no start");
}

#[test]
fn an_ownword_without_a_job_s_row_is_refused() {
    let refused = changed(PROGRAM, Options::default(), |c, _| {
        let items = items(c, "settle");
        let at = find(items, |op, operand| {
            op == Op::Tc && *operand == Operand::Runtime(Symbol::Ownword)
        });
        items[at + 1] = Item::Data(Word::from_bits(0o7777));
    });
    assert_refused(refused, "`TC OWNWORD` that isn't followed by a job's row");
}

const TWO_PROGRAMS: &str = "
task TICK (every: 1cs) {
    sub run() {
        let t: int = 1;
        $tests::set_raw(slot: 1, value: t);
        $tests::set_raw(slot: 2, value: t);
    }
}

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
        goto wait(for: 1cs) then goto hold(t: wrap(t + 1));
    }
}

program P63(number: 63) { A }

program P64(number: 64) { B }

state main () {
    $core::arm(TICK, at: $clock::now());
    goto $program::select(next: P63);
}
";

#[test]
fn a_program_listing_no_job_s_row_is_refused() {
    let refused = changed(TWO_PROGRAMS, Options::default(), |c, _| {
        c.lir.as_mut().unwrap().programs[0].jobs.push(Row::of(40));
    });
    assert_refused(refused, "which is no job's");
}

#[test]
fn a_word_another_context_touches_makes_its_job_run_with_any() {
    // A and B are apart, until the task reads A's `t`.
    let refused = changed(TWO_PROGRAMS, Options::default(), |c, frames| {
        let (a, b) = (instance(c, "A.hold"), instance(c, "B.hold"));
        let items = items(c, "TICK.run");
        let at = find(items, |_, operand| matches!(operand, Operand::Slot(_)));
        let Item::Insn { operand, .. } = &mut items[at] else {
            unreachable!()
        };
        *operand = Operand::Slot(SlotRef {
            instance: a,
            slot: slot(0),
            word: 0,
        });
        let to = frames.workspaces[a].offset(slot(0));
        frames.workspaces[b].move_part(slot(0), to);
    });
    assert_refused_because(refused, "row 3 and row 4 can run at once");
}

#[test]
fn jobs_that_run_together_share_no_word_live_across_a_switch() {
    let c = compiled(
        "
job A(priority: 12) {
    state start () {
        goto hold(t: 1);
    }

    state hold (t: int) {
        goto wait(for: 1cs) then goto hold(t: wrap(t + 1));
    }
}

job B(priority: 12) {
    state start () {
        goto hold(t: 2);
    }

    state hold (t: int) {
        goto wait(for: 1cs) then goto hold(t: wrap(t + 1));
    }
}

state main () {
    $core::start(A);
    $core::start(B);
    done;
}
",
    );
    assert_refused_because(
        shared(&c, ("B.hold", slot(0)), ("A.hold", slot(0))),
        "row 3 and row 4 can run at once, and i14.s0 is live across a switch",
    );
}

fn spread_ebanks() -> Options {
    Options {
        spread_ebanks: true,
        ..Options::default()
    }
}

#[test]
fn words_in_different_banks_may_share_an_address() {
    // A and B run together, but with each in a bank of its own, their words never meet.
    let c = compiled_with(TWO_PROGRAMS, spread_ebanks());
    let (a, b) = (instance(&c, "A.hold"), instance(&c, "B.hold"));
    let frames = c.frames().unwrap();
    assert!(frames.workspaces[a].ebank.is_some() && frames.workspaces[b].ebank.is_some());
    assert_ne!(frames.workspaces[a].ebank, frames.workspaces[b].ebank);
    shared(&c, ("B.hold", slot(0)), ("A.hold", slot(0))).unwrap();
}

#[test]
fn a_workspace_outside_its_job_s_bank_is_refused() {
    let refused = changed(PROGRAM, spread_ebanks(), |c, frames| {
        let twice = instance(c, "twice");
        assert_eq!(frames.workspaces[twice].ebank, Some(3));
        frames.workspaces[twice].ebank = Some(4);
    });
    assert_refused(refused, "its workspace is in FRAMES4, but its context's are in FRAMES3");
}

#[test]
fn a_switched_word_another_context_names_is_refused() {
    let refused = changed(TWO_PROGRAMS, spread_ebanks(), |c, _| {
        let a = instance(c, "A.hold");
        let items = items(c, "TICK.run");
        let at = find(items, |_, operand| matches!(operand, Operand::Slot(_)));
        let Item::Insn { operand, .. } = &mut items[at] else {
            unreachable!()
        };
        *operand = Operand::Slot(SlotRef {
            instance: a,
            slot: slot(0),
            word: 0,
        });
    });
    assert_refused(refused, "from another context");
}

// `f` copies `R` into its workspace (`s3`, 18 words) and `v` into its scratch (6 words), and
// `MXV` reads every word of the copy.
const MAT_VAR_IN_SUB: &str = "
var R: mat<dp<B1>> = [[0.0, 0.5, 0.0], [-0.5, 0.0, 0.0], [0.0, 0.0, 0.5]];

sub f(v: vec<dp<B24, m>>) -> vec<dp<B24, m>> {
    return saturate(R * v);
}

state main () {
    let s = f(v: [1.0m, 2.0m, 3.0m]);
    done;
}
";

#[test]
fn an_interpretive_op_reads_every_word_at_its_address() {
    let c = compiled(MAT_VAR_IN_SUB);
    check(c.lir().unwrap(), c.frames().unwrap()).unwrap();
    // The scratch onto the copy's last row: writing `v` there clobbers words only `MXV` reads.
    let mut frames = c.frames().unwrap().clone();
    let f = instance(&c, "f");
    let to = frames.workspaces[f].offset(slot(3)) + 12;
    frames.workspaces[f].move_part(FrameSlot::Scratch, to);
    assert_refused(check(c.lir().unwrap(), &frames), "i0.s3+12");
}

/// Poison doesn't count as a use of the words it writes, so the poisoned build shares the words
/// the flight build shares: `first`'s `a` and its temporary one word (rule 1b), and `second`'s
/// frame `first`'s words.
#[test]
fn poison_keeps_the_flight_build_s_overlay() {
    const SIBLINGS: &str = "
sub first(n: int) -> int {
    let a = n + 1;
    return a + a;
}

sub second(n: int) -> int {
    let b = n + 1;
    return b;
}

state main () {
    let x = first(n: 4);
    let y = second(n: 4);
    $tests::exit_with(value: x + y);
    done;
}
";
    let flight = compiled(SIBLINGS);
    let c = compiled_with(
        SIBLINGS,
        Options {
            poison: true,
            ..Options::default()
        },
    );
    assert_eq!(c.frames(), flight.frames());
    let frames = c.frames().unwrap();
    let at = |name: &str, slot| frames.workspaces[instance(&c, name)].offset(slot);
    assert_eq!(at("first", self::slot(1)), at("first", self::slot(2)));
    assert_eq!(at("first", self::slot(1)), at("second", self::slot(1)));
    assert_eq!(poisoned(&c, "first"), ["i0.rv", "i0.s1", "i0.s2"]);
}
