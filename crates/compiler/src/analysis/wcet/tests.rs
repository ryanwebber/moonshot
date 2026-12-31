//! WCET on small programs, each number counted by hand from `--dump=lir`, and the loop checks
//! failing on LIR whose bounds or counters are made wrong.

use agc::isa::Op;
use syntax::SourceMap;

use super::*;
use crate::{Compilation, Options, compile, interface::interface, lir::LirBody, report};

fn compiled(source: &str) -> Compilation {
    let mut sources = SourceMap::new();
    let entry = sources.add("main.moon", source);
    let c = compile(sources, entry, Options::default());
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

/// The segment that starts at the entry of the state or sub `name`.
fn segment<'c>(c: &'c Compilation, name: &str) -> &'c Segment {
    let i = instance(c, name);
    c.timing()
        .unwrap()
        .segments
        .iter()
        .find(|s| {
            s.start.instance == i
                && !matches!(
                    s.kind,
                    SegmentKind::State {
                        how: Start::Woken(_),
                        ..
                    }
                )
        })
        .unwrap_or_else(|| panic!("no segment at {name}"))
}

fn code(n: u64) -> WorstStep {
    WorstStep::Code(Mct::new(n))
}

fn call(s: Symbol, n: u64) -> WorstStep {
    WorstStep::Call(s, Mct::new(n))
}

/// MAIN is the only job: dispatch is 203 + 60.
const DISPATCH: WorstStep = WorstStep::Dispatch(Mct::new(263));

/// The worst path without each loop's round, which the tests check on their own.
fn outline(steps: &[WorstStep]) -> Vec<WorstStep> {
    steps
        .iter()
        .map(|step| match step {
            WorstStep::Loop { back_edges, each, .. } => WorstStep::Loop {
                back_edges: *back_edges,
                each: *each,
                round: Vec::new(),
            },
            step => step.clone(),
        })
        .collect()
}

fn looped(back_edges: u32, each: u64) -> WorstStep {
    WorstStep::Loop {
        back_edges,
        each: Mct::new(each),
        round: Vec::new(),
    }
}

const WHILE: &str = "
state main () {
    var n: int = 0;
    while n < 5 bound 3 {
        n = n + 1;
    }
    $tests::exit_with(value: n);
    done;
}
";

/// `CAF; XCH; CAF; XCH` is 8. A round: `CAF k2` 2, `EXTEND SU` 3, `EXTEND BZMF` falling through
/// 2 + 1, `CAE` 2, `EXTEND BZF` falling through 3, `CAF; ADS; CAE; AD; TS` 10 (the `TS` fits),
/// `TCF` 1: 24, 3 times. The last head run is worst when the bound runs out: 2 + 3 + 3 + 2, the
/// `BZF` taken 2, then `CHKFAIL`, which ends MAIN, whose `on_error` aborts.
#[test]
fn a_while_runs_its_bound_and_its_test_falls_through() {
    let c = compiled(WHILE);
    let main = segment(&c, "main");
    assert_eq!(main.wcet, Mct::new(263 + 8 + 3 * 24 + 12 + 60));
    assert_eq!(
        outline(&main.worst),
        [DISPATCH, code(8), looped(3, 24), code(12), call(Symbol::Chkfail, 60)]
    );
    let WorstStep::Loop { round, .. } = &main.worst[2] else {
        panic!()
    };
    assert_eq!(round, &[code(24)]);
}

const FOR: &str = "
state main () {
    var sum: int = 0;
    for i in 2..5 {
        sum = sum + i;
    }
    $tests::exit_with(value: sum);
    done;
}
";

/// `for i in 2..5` goes round 3 times, and its body runs 4: `CAE; AD; TS; TCF` 7, then the test
/// `CAE; AD; EXTEND BZF` 2 + 2 + 3, `CAF; ADS; TCF` 5: 19 a round. The last body's add is worst
/// when it overflows: 6, the `TS` skipping onto `TC LIMIT`, `XCH` 2, then `CHKFAIL`.
#[test]
fn a_for_goes_round_hi_less_lo_times() {
    let c = compiled(FOR);
    let main = segment(&c, "main");
    assert_eq!(main.wcet, Mct::new(263 + 8 + 3 * 19 + 6 + 13 + 2 + 60));
    assert_eq!(
        outline(&main.worst),
        [
            DISPATCH,
            code(8),
            looped(3, 19),
            code(6),
            call(Symbol::Limit, 13),
            code(2),
            call(Symbol::Chkfail, 60)
        ]
    );
}

/// `--poison` writes the counter's frame word at the state's entry too, before its start: the
/// start is the nearest write every way in passes, so the loop still has its bound.
#[test]
fn a_poisoned_frame_word_before_the_start_doesnt_count() {
    let mut sources = SourceMap::new();
    let entry = sources.add("main.moon", FOR);
    let c = compile(
        sources,
        entry,
        Options {
            poison: true,
            ..Options::default()
        },
    );
    assert!(!c.has_errors(), "{}", c.render_diagnostics());
    assert_eq!(c.timing_errors(), [] as [String; 0]);
    let main = segment(&c, "main");
    assert!(main.worst.iter().any(|s| matches!(s, WorstStep::Loop { back_edges: 3, .. })));
}

const NESTED: &str = "
state main () {
    $core::start(WORKER);
    done;
}

job WORKER (priority: 10) {
    state start () {
        var sum: int = 0;
        for i in 1..3 {
            for j in 1..2 {
                sum = sum + 1;
            }
        }
        $tests::exit_with(value: sum);
        done;
    }
}
";

/// With two jobs, dispatch is 203 + 2 × 60 = 323, and a yield, `CCS NEWJOB; TC CHANG1`, 2 + 114 +
/// 323 = 439. The inner loop's round: its yield, `CAE; AD; TS; TCF` 7, the test 12: 458, once.
/// Its last head run, taken out by the `BZF`: 439 + 7 + 6 + `TCF` 1 = 453. The outer round: its
/// yield, `CAF; XCH; TCF` 5, the inner loop 458 + 453, the test 12: 1367, twice. The yields run
/// 1 + 3 + 3 × 2 = 10 times.
#[test]
fn nested_loops_multiply_and_each_head_yields() {
    let c = compiled(NESTED);
    let start = segment(&c, "WORKER.start");
    let yield_ = 2 + 114 + 323;
    let inner = yield_ + 7 + 12;
    let outer = yield_ + 5 + inner + (yield_ + 7 + 6 + 1) + 12;
    assert_eq!((inner, outer), (458, 1367));
    let last = yield_ + 5 + inner + yield_ + 6 + 13 + 2 + 60;
    assert_eq!(start.wcet, Mct::new(323 + yield_ + 8 + 2 * outer + last));
    let WorstStep::Loop { round, .. } = &start.worst[5] else {
        panic!("{:?}", start.worst)
    };
    assert_eq!(
        outline(round),
        [
            code(2),
            call(Symbol::Chang1, 114),
            WorstStep::Dispatch(Mct::new(323)),
            code(5),
            looped(1, 458),
            code(2),
            call(Symbol::Chang1, 114),
            WorstStep::Dispatch(Mct::new(323)),
            code(7 + 6 + 1 + 12)
        ]
    );
    assert!(report::worst(&start.worst).ends_with("(10 CHANG1, 1 LIMIT, 1 CHKFAIL)"));
}

const SUB: &str = "
state main () {
    let a: int = 3;
    goto second(n: a);
}

state second (n: int) {
    $tests::exit_with(value: twice(n: n));
    done;
}

sub twice(n: int) -> int {
    return n + n;
}
";

/// `second`: `TC` 1 into `twice`'s copy, which reads `n` by reference, whose `EXTEND QXCH; CAE; AD; TS` 9 can
/// overflow onto `LIMIT` and `CHKFAIL`, which ends MAIN: the sub's entry isn't the end of the
/// segment. On its own, the sub's `CHKFAIL` comes back: `CAE; XCH; EXTEND QXCH; RETURN` 9 more.
#[test]
fn a_sub_is_part_of_its_caller() {
    let c = compiled(SUB);
    let second = segment(&c, "second");
    assert_eq!(second.wcet, Mct::new(263 + 10 + 13 + 2 + 60));
    let twice = segment(&c, "twice");
    assert_eq!(twice.kind, SegmentKind::Sub);
    assert_eq!(twice.wcet, Mct::new(9 + 13 + 2 + 60 + 9));
}

/// `main`'s goto: `CAF; XCH; INHINT` 5, `OWNWORD`, `CAF` 2 and `SAVE`, its routine `CAE; XCH;
/// CAF; TS` 8, `SWRETURN`, `OWNWORD` again, `RELINT; TCF` 2. The stretch from the `INHINT` is
/// worst where the second `OWNWORD` leaves the job, 22, which the dispatch lets an interrupt in.
#[test]
fn a_goto_saves_and_ownword_s_leave_ends_its_stretch() {
    let c = compiled(SUB);
    let main = segment(&c, "main");
    let path = [
        DISPATCH,
        code(5),
        call(Symbol::Ownword, 21),
        code(2),
        call(Symbol::Save, 47),
        code(8),
        call(Symbol::Swreturn, 37),
        call(Symbol::Ownword, 21),
        code(2),
    ];
    assert_eq!(main.worst, path);
    assert_eq!(main.wcet, Mct::new(263 + 5 + 21 + 2 + 47 + 8 + 37 + 21 + 2));
    let timing = c.timing().unwrap();
    let i = instance(&c, "main");
    let stretch = timing.stretches.iter().find(|s| s.start.instance == i).unwrap();
    assert_eq!(stretch.wcet, Some(Mct::new(1 + 21 + 2 + 47 + 8 + 37 + 22 + 263)));
    assert_eq!(
        stretch.worst[stretch.worst.len() - 2..],
        [call(Symbol::Ownword, 22), DISPATCH]
    );
}

/// A state that goes to itself goes through its save to its own entry, where the segment ends: no
/// loop.
#[test]
fn a_goto_to_its_own_state_ends_the_segment() {
    let c = compiled(
        "
        state main () {
            goto count(n: 0);
        }

        state count (n: int) {
            if n < 3 {
                goto count(n: n + 1);
            }
            $tests::exit_with(value: n);
            done;
        }
        ",
    );
    let count = segment(&c, "count");
    assert!(!count.worst.iter().any(|s| matches!(s, WorstStep::Loop { .. })));
    assert!(count.worst.contains(&call(Symbol::Save, 47)));
}

/// A sleep in a loop wakes inside it. From the wake, the rest of the round to the head: `CAE; AD`
/// 4, `EXTEND BZF` falling through 3, `CAF; ADS; TCF` 5. Then the loop from its head, which goes
/// round only by sleeping, so its worst is the body's `CAE; AD; TS; TCF` 7 to the sleep again,
/// `TC CLOCKNOW` for its due time and `TC SLEEPJOB`. Each `TC`'s 1 MCT is in its call's cost.
#[test]
fn a_sleep_in_a_loop_wakes_into_the_rest_of_the_loop() {
    let c = compiled(
        "
        state main () {
            var sum: int = 0;
            for i in 2..5 {
                sum = sum + i;
                @asm(effect: repeatable) TC CLOCKNOW;
                @asm(effect: repeatable) TC SLEEPJOB;
            }
            $tests::exit_with(value: sum);
            done;
        }
        ",
    );
    let woken = c
        .timing()
        .unwrap()
        .segments
        .iter()
        .find(|s| {
            s.kind
                == SegmentKind::State {
                    job: c.lir().unwrap().jobs[0].row,
                    how: Start::Woken(Symbol::Sleepjob),
                }
        })
        .unwrap();
    assert_eq!(
        woken.worst,
        [DISPATCH, code(12 + 7), call(Symbol::Clocknow, 7), call(Symbol::Sleepjob, 274)]
    );
    assert_eq!(woken.wcet, Mct::new(263 + 19 + 7 + 274));
}

/// `goto abort`: `INHINT` 1, `ABTSTAGE` 49 with its code word, `TCF ABTGO` 1. `ABTGO` leaves with no
/// cost, so the stretch ends at its `TCF`, and counts.
#[test]
fn a_leave_with_no_cost_ends_its_stretch() {
    let c = compiled(
        "
        state main () {
            goto abort(alarm: 0o4001);
        }
        ",
    );
    let i = instance(&c, "main");
    let stretch = c.timing().unwrap().stretches.iter().find(|s| s.start.instance == i).unwrap();
    assert_eq!(stretch.wcet, Some(Mct::new(1 + 49 + 1)));
    assert_eq!(stretch.worst, [code(1), call(Symbol::Abtstage, 49), code(1)]);
}

/// The graph is built with the interface the analysis is given: with `SLEEPJOB` one that leaves,
/// main's segment ends there, and nothing wakes past it.
#[test]
fn the_graph_follows_the_interface_it_is_given() {
    let c = compiled(
        "
        state main () {
            @asm(effect: repeatable) TC CLOCKNOW;
            @asm(effect: repeatable) TC SLEEPJOB;
            $tests::exit_with(value: 1);
            done;
        }
        ",
    );
    let sleeps = "interrupts: releases, pass: { t: AL }, sleeps, writes: [A, L],";
    assert!(crate::interface::SOURCE.contains(sleeps));
    let leaving = crate::interface::parse(&crate::interface::SOURCE.replace(sleeps, "pass: { t: AL }, leaves,")).unwrap();
    let woken = |timing: &Timing| {
        timing
            .segments
            .iter()
            .filter(|s| {
                matches!(
                    s.kind,
                    SegmentKind::State {
                        how: Start::Woken(_),
                        ..
                    }
                )
            })
            .count()
    };
    assert_eq!(woken(c.timing().unwrap()), 1);
    let timing = analyse(c.lir().unwrap(), &leaving, None).unwrap();
    assert_eq!(woken(&timing), 0);
    let main = timing
        .segments
        .iter()
        .find(|s| s.start.instance == instance(&c, "main"))
        .unwrap();
    assert!(
        matches!(main.worst.last(), Some(WorstStep::Call(Symbol::Sleepjob, _))),
        "{:?}",
        main.worst
    );
}

/// The LIR of `source`, with `change` made to `main`, analysed again.
fn mutated(source: &str, change: impl FnOnce(&mut LirBody)) -> Vec<String> {
    let mut c = compiled(source);
    let i = instance(&c, "main");
    let lir = c.lir.as_mut().unwrap();
    change(&mut lir.instances[i]);
    match analyse(lir, interface(), None) {
        Ok(_) => panic!("the change wasn't caught"),
        Err(errors) => errors.iter().map(ToString::to_string).collect(),
    }
}

#[test]
fn a_bound_one_short_of_the_code_is_a_compiler_bug() {
    for source in [WHILE, FOR] {
        let errors = mutated(source, |main| main.loops[0].back_edges -= 1);
        assert_eq!(
            errors,
            ["LIR i0: the loop at i0.bb1: its code allows 3 back edges, and its bound 2"]
        );
    }
}

#[test]
fn two_bounds_for_one_loop_is_a_compiler_bug() {
    let errors = mutated(FOR, |main| main.loops.push(main.loops[0]));
    assert_eq!(errors, ["LIR i0: two loops have their head at i0.bb1"]);
}

#[test]
fn a_back_edge_with_no_bound_is_a_compiler_bug() {
    let errors = mutated(FOR, |main| main.loops.clear());
    assert_eq!(errors.len(), 1);
    assert!(errors[0].contains("which no loop's bound is for"), "{errors:?}");
}

#[test]
fn a_counter_that_doesnt_step_is_a_compiler_bug() {
    let errors = mutated(WHILE, |main| {
        for item in &mut main.items {
            if let Item::Insn { op, .. } = item
                && *op == Op::Ads
            {
                *op = Op::Ts;
            }
        }
    });
    assert_eq!(
        errors,
        ["LIR i0: the loop at i0.bb1: no counter's step that every way round passes"]
    );
}

/// A loop whose test isn't its step's own `BZF`: a `BZMF` leaves it on a negative count too.
#[test]
fn a_test_that_isn_t_the_step_s_bzf_is_a_compiler_bug() {
    let errors = mutated(FOR, |main| {
        for item in &mut main.items {
            if let Item::Insn { op, .. } = item
                && *op == Op::Bzf
            {
                *op = Op::Bzmf;
            }
        }
    });
    assert_eq!(
        errors,
        ["LIR i0: the loop at i0.bb1: no counter's step that every way round passes"]
    );
}

#[test]
fn a_counter_written_in_the_loop_is_a_compiler_bug() {
    let errors = mutated(FOR, |main| {
        // The body's `TS i0.s0` stores the sum: make it store the counter instead.
        let counter = main
            .items
            .iter()
            .find_map(|item| match item {
                Item::Insn {
                    op: Op::Ads,
                    operand: Operand::Slot(s),
                    ..
                } => Some(*s),
                _ => None,
            })
            .unwrap();
        for item in &mut main.items {
            if let Item::Insn { op: Op::Ts, operand, .. } = item
                && matches!(operand, Operand::Slot(_))
            {
                *operand = Operand::Slot(counter);
                break;
            }
        }
    });
    assert_eq!(
        errors,
        ["LIR i0: the loop at i0.bb1: its counter is written at item 8 inside it"]
    );
}

/// The marks in the instance `name`, in the order of its code, with their kinds.
fn marks_in(c: &Compilation, name: &str) -> Vec<(MarkId, Vec<MarkKind>)> {
    let i = instance(c, name);
    let timing = c.timing().unwrap();
    timing
        .marks
        .iter_enumerated()
        .filter(|(_, m)| m.at.instance == i)
        .map(|(id, m)| (id, m.kinds.clone()))
        .collect()
}

fn piece(c: &Compilation, from: MarkId, to: MarkId) -> Option<u64> {
    c.timing().unwrap().pieces.get(&(from, to)).map(|m| m.get())
}

/// `main`'s goto, cut at its marks: the start, its stretch's `INHINT` and `RELINT`, each runtime
/// call and where each comes back. The pieces are its segment's path, counted as in the test
/// above, without the dispatch: `CAF; XCH` 4, `INHINT` 1, `OWNWORD` 21, `CAF` 2, `SAVE` and its
/// routine 47 + 8, `SWRETURN` 37 back to the second `OWNWORD`, 21, then `RELINT; TCF` 2 to
/// `second`'s start.
#[test]
fn marks_cut_a_goto_into_pieces() {
    use MarkKind::{Call, Inhibit, Relint, Return, Start};
    let c = compiled(SUB);
    let marks = marks_in(&c, "main");
    let kinds: Vec<_> = marks.iter().map(|(_, k)| k.clone()).collect();
    assert_eq!(
        kinds,
        [
            vec![Start],
            vec![Inhibit],
            vec![Call(Symbol::Ownword)],
            vec![Return(Symbol::Ownword)],
            vec![Call(Symbol::Save)],
            vec![Call(Symbol::Ownword)],
            vec![Return(Symbol::Ownword), Relint],
            vec![Call(Symbol::Swreturn)],
        ]
    );
    let m: Vec<MarkId> = marks.iter().map(|(id, _)| *id).collect();
    let second = marks_in(&c, "second")[0].0;
    let chain = [
        (m[0], m[1], 4),
        (m[1], m[2], 1),
        (m[2], m[3], 21),
        (m[3], m[4], 2),
        (m[4], m[7], 47 + 8),
        (m[7], m[5], 37),
        (m[5], m[6], 21),
        (m[6], second, 2),
    ];
    for (from, to, mct) in chain {
        assert_eq!(piece(&c, from, to), Some(mct), "{from:?} to {to:?}");
    }
    let total: u64 = chain.iter().map(|(_, _, mct)| mct).sum();
    assert_eq!(segment(&c, "main").wcet, Mct::new(263 + total));
    // Each piece is between neighbours: none passes a mark.
    let pieces = &c.timing().unwrap().pieces;
    assert_eq!(pieces.keys().filter(|(from, _)| m.contains(from)).count(), chain.len());
}

/// A loop's head is a mark, so a round is a piece from it to itself: `while`'s 24, after 8 from
/// the start, and 12 from the head to `CHKFAIL` when the bound runs out.
#[test]
fn a_loop_s_head_is_a_mark_and_its_round_a_piece() {
    let c = compiled(WHILE);
    let marks = marks_in(&c, "main");
    let at = |kind: MarkKind| marks.iter().find(|(_, k)| k.contains(&kind)).unwrap().0;
    let (start, head, chkfail) = (at(MarkKind::Start), at(MarkKind::Head), at(MarkKind::Call(Symbol::Chkfail)));
    assert_eq!(piece(&c, start, head), Some(8));
    assert_eq!(piece(&c, head, head), Some(24));
    assert_eq!(piece(&c, head, chkfail), Some(12));
    assert_eq!(piece(&c, chkfail, at(MarkKind::Return(Symbol::Chkfail))), Some(60));
}

/// Each mark is an `EQUALS` in the assembly, named as in the mark file, before the instruction
/// and its `EXTEND`, if it has one.
#[test]
fn each_mark_is_an_equals_before_its_instruction() {
    let c = compiled(WHILE);
    let assembly = c.assembly().unwrap();
    let file = c.mark_file();
    assert_eq!(file.lines().count(), c.timing().unwrap().marks.len());
    for line in file.lines() {
        let (label, _) = line.split_once(' ').unwrap();
        let at = assembly
            .find(&format!("\n{label}\tEQUALS\n"))
            .unwrap_or_else(|| panic!("no {label}"));
        let next = assembly[at + 1..].lines().nth(1).unwrap();
        assert!(!next.contains("EQUALS"), "{label} is before {next}");
    }
}

/// An analysis error is an `@asm`'s (E0306) only in code that has the `@asm` in it: one in
/// other code is the compiler's, however many `@asm`s the program has.
#[test]
fn only_code_with_an_asm_in_it_blames_the_asm() {
    let c = compiled(
        "
state main () {
    $tests::exit_with(value: noted());
    done;
}

sub noted() -> int {
    @asm(effect: repeatable) CA FAILREG;
    return 1;
}
",
    );
    let (mir, lir) = (c.mir.as_ref().unwrap(), c.lir().unwrap());
    let error = |name: &str| crate::verify::VerifyError::new(crate::verify::Where::Lir(Some(instance(&c, name))), "fails");
    let noted = [error("noted")];
    assert_eq!(crate::asm_blamed(mir, lir, &noted).map(|b| b.len()), Some(1));
    assert!(crate::asm_blamed(mir, lir, &[error("main")]).is_none());
    assert!(crate::asm_blamed(mir, lir, &[error("noted"), error("main")]).is_none());
}
