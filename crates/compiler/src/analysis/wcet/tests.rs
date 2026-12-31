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

/// MAIN and DSKY, which every program has: dispatch is 140 + 2 × 60.
const DISPATCH: WorstStep = WorstStep::Dispatch(Mct::new(260));

/// A yield, `CCS NEWJOB; TC CHANG1`, at each state's entry and loop's head: the segment's cost is
/// the `CCS`, 2, as the switch is the released job's (see the nested loops below).
const YIELD: u64 = 2;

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

/// The entry's yield, then `CAF; XCH; CAF; XCH` 8. A round: the head's yield, `CAF k2` 2, `EXTEND SU` 3, `EXTEND BZMF` falling through
/// 2 + 1, `CAE` 2, `EXTEND BZF` falling through 3, `CAF; ADS; CAE; AD; TS` 10 (the `TS` fits),
/// `TCF` 1: 24, 3 times. The last head run is worst when the bound runs out: its yield, 2 + 3 + 3 + 2, the
/// `BZF` taken 2, then `CHKFAIL`, which ends MAIN, whose `on_error` aborts.
#[test]
fn a_while_runs_its_bound_and_its_test_falls_through() {
    let c = compiled(WHILE);
    let main = segment(&c, "main");
    assert_eq!(main.wcet, Mct::new(260 + YIELD + 8 + 3 * (YIELD + 24) + YIELD + 12 + 60));
    assert_eq!(
        outline(&main.worst),
        [
            DISPATCH,
            code(YIELD + 8),
            looped(3, YIELD + 24),
            code(YIELD + 12),
            call(Symbol::Chkfail, 60)
        ]
    );
    let WorstStep::Loop { round, .. } = &main.worst[2] else {
        panic!()
    };
    assert_eq!(round, &[code(YIELD + 24)]);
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

/// `for i in 2..5` goes round 3 times, and its body runs 4: each round's head yields, then `CAE; AD; TS; TCF` 7, then the test
/// `CAE; AD; EXTEND BZF` 2 + 2 + 3, `CAF; ADS; TCF` 5: 19 a round. The last body's add is worst
/// when it overflows: 6, the `TS` skipping onto `TC LIMIT`, `XCH` 2, then `CHKFAIL`.
#[test]
fn a_for_goes_round_hi_less_lo_times() {
    let c = compiled(FOR);
    let main = segment(&c, "main");
    assert_eq!(
        main.wcet,
        Mct::new(260 + YIELD + 8 + 3 * (YIELD + 19) + YIELD + 6 + 13 + 2 + 60)
    );
    assert_eq!(
        outline(&main.worst),
        [
            DISPATCH,
            code(YIELD + 8),
            looped(3, YIELD + 19),
            code(YIELD + 6),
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

/// With three jobs, MAIN, DSKY and WORKER, dispatch is 140 + 3 × 60 = 320. A yield costs the
/// segment its `CCS`, 2: when it switches, the switch, `CHANG1` 69 and the dispatch 320, is the
/// released job's. The inner loop's round: its yield, `CAE; AD; TS; TCF` 7, the test 12: 21, once.
/// Its last head run, taken out by the `BZF`: 2 + 7 + 6 + `TCF` 1 = 16. The outer round: its
/// yield, `CAF; XCH; TCF` 5, the inner loop 21 + 16, the test 12: 56, twice.
#[test]
fn nested_loops_multiply_and_each_head_yields() {
    let c = compiled(NESTED);
    let start = segment(&c, "WORKER.start");
    assert_eq!(c.timing().unwrap().switch, Mct::new(69 + 320));
    let yield_ = YIELD;
    let inner = yield_ + 7 + 12;
    let outer = yield_ + 5 + inner + (yield_ + 7 + 6 + 1) + 12;
    assert_eq!((inner, outer), (21, 56));
    let last = yield_ + 5 + inner + yield_ + 6 + 13 + 2 + 60;
    assert_eq!(start.wcet, Mct::new(320 + yield_ + 8 + 2 * outer + last));
    let WorstStep::Loop { round, .. } = &start.worst[2] else {
        panic!("{:?}", start.worst)
    };
    assert_eq!(outline(round), [code(2 + 5), looped(1, 21), code(2 + 7 + 6 + 1 + 12)]);
    assert!(report::worst(&start.worst).ends_with("(1 LIMIT, 1 CHKFAIL)"));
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

/// `second`: its yield, `TC` 1 into `twice`'s copy, which reads `n` by reference, whose `EXTEND QXCH; CAE; AD; TS` 9 can
/// overflow onto `LIMIT` and `CHKFAIL`, which ends MAIN: the sub's entry isn't the end of the
/// segment. On its own, the sub's `CHKFAIL` comes back: `CAE; XCH; EXTEND QXCH; RETURN` 9 more.
#[test]
fn a_sub_is_part_of_its_caller() {
    let c = compiled(SUB);
    let second = segment(&c, "second");
    assert_eq!(second.wcet, Mct::new(260 + YIELD + 10 + 13 + 2 + 60));
    let twice = segment(&c, "twice");
    assert_eq!(twice.kind, SegmentKind::Sub);
    assert_eq!(twice.wcet, Mct::new(9 + 13 + 2 + 60 + 9));
}

/// `main`'s goto, after its yield: `CAF; XCH; INHINT` 5, `OWNWORD`, `CAF` 2 and `SAVE`, its routine `CAE; XCH;
/// CAF; TS` 8, `SWRETURN`, `OWNWORD` again, worst where it leaves the job: 29 to `CHJREL`, where
/// the dispatch lets interrupts in, so the stretch from the `INHINT` ends there too.
#[test]
fn a_goto_saves_and_ownword_s_leave_ends_its_stretch() {
    let c = compiled(SUB);
    let main = segment(&c, "main");
    let path = [
        DISPATCH,
        code(YIELD + 5),
        call(Symbol::Ownword, 21),
        code(2),
        call(Symbol::Save, 47),
        code(8),
        call(Symbol::Swreturn, 37),
        call(Symbol::Ownword, 29),
    ];
    assert_eq!(main.worst, path);
    assert_eq!(main.wcet, Mct::new(260 + YIELD + 5 + 21 + 2 + 47 + 8 + 37 + 29));
    let timing = c.timing().unwrap();
    let i = instance(&c, "main");
    let stretch = timing.stretches.iter().find(|s| s.start.instance == i).unwrap();
    assert_eq!(stretch.wcet, Some(Mct::new(1 + 21 + 2 + 47 + 8 + 37 + 29)));
    assert_eq!(stretch.worst.last(), Some(&call(Symbol::Ownword, 29)));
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
/// round only by sleeping, so its worst is the head's yield and the body's `CAE; AD; TS; TCF` 7 to
/// the sleep again, `TC CLOCKNOW` for its due time and `TC SLEEPJOB`, 162 + 67 for MAIN's timer
/// (DSKY's never sleeps). Each `TC`'s 1 MCT is in its call's cost.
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
        [
            DISPATCH,
            code(12 + YIELD + 7),
            call(Symbol::Clocknow, 7),
            call(Symbol::Sleepjob, 229)
        ]
    );
    assert_eq!(woken.wcet, Mct::new(260 + 12 + YIELD + 7 + 7 + 229));
}

/// `goto abort`: `INHINT` 1, `ABTSTAGE` 49 with its code word, then `ABTGO`, which leaves with its
/// cost, 516 + 3 a job + 46 a timer with MAIN and DSKY, so the stretch ends there and counts it.
#[test]
fn a_leave_with_a_cost_ends_its_stretch_and_counts_it() {
    let c = compiled(
        "
        state main () {
            goto abort(alarm: 0o4001);
        }
        ",
    );
    let i = instance(&c, "main");
    let stretch = c.timing().unwrap().stretches.iter().find(|s| s.start.instance == i).unwrap();
    assert_eq!(stretch.wcet, Some(Mct::new(1 + 49 + 568)));
    assert_eq!(stretch.worst, [code(1), call(Symbol::Abtstage, 49), call(Symbol::Abtgo, 568)]);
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
        ["LIR i0: the loop at i0.bb1: its counter is written at item 12 inside it"]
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

/// `main`'s goto, cut at its marks: the start, its yield's call and return, its stretch's `INHINT`
/// and `RELINT`, each runtime call and where each comes back. The pieces are its segment's path,
/// counted as in the test above, without the dispatch: the yield's `CCS` 2, to its `TC CHANG1` or
/// past it, `CAF; XCH` 4, `INHINT` 1, `OWNWORD` 21, `CAF` 2, `SAVE` and its routine 47 + 8,
/// `SWRETURN` 37 back to the second `OWNWORD`, 21, then `RELINT; TCF` 2 to `second`'s start.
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
            vec![Call(Symbol::Chang1)],
            vec![Return(Symbol::Chang1)],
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
    // The worst path, past the yield's `TC`.
    let chain = [
        (m[0], m[2], YIELD),
        (m[2], m[3], 4),
        (m[3], m[4], 1),
        (m[4], m[5], 21),
        (m[5], m[6], 2),
        (m[6], m[9], 47 + 8),
        (m[9], m[7], 37),
        (m[7], m[8], 21),
        (m[8], second, 2),
    ];
    // Into `CHANG1`, whose switch is the released job's, and out of it.
    let switch = [(m[0], m[1], YIELD), (m[1], m[2], 0)];
    for (from, to, mct) in chain.into_iter().chain(switch) {
        assert_eq!(piece(&c, from, to), Some(mct), "{from:?} to {to:?}");
    }
    let total: u64 = chain.iter().map(|(_, _, mct)| mct).sum();
    // The worst path takes the second OWNWORD's leave, 29, not its return and the `RELINT; TCF`.
    assert_eq!(segment(&c, "main").wcet, Mct::new(260 + total - 21 - 2 + 29));
    // Each piece is between neighbours: none passes a mark.
    let pieces = &c.timing().unwrap().pieces;
    assert_eq!(
        pieces.keys().filter(|(from, _)| m.contains(from)).count(),
        chain.len() + switch.len()
    );
}

/// A loop's head is a mark, so a round is a piece from it to itself, through the head's yield:
/// `while`'s 24 after the yield's 2, after 8 from the entry's yield, and 12 from the head's yield
/// to `CHKFAIL` when the bound runs out.
#[test]
fn a_loop_s_head_is_a_mark_and_its_round_a_piece() {
    let c = compiled(WHILE);
    let marks = marks_in(&c, "main");
    let at = |kind: MarkKind| marks.iter().find(|(_, k)| k.contains(&kind)).unwrap().0;
    let (start, head, chkfail) = (at(MarkKind::Start), at(MarkKind::Head), at(MarkKind::Call(Symbol::Chkfail)));
    let yielded: Vec<MarkId> = marks
        .iter()
        .filter(|(_, k)| k.contains(&MarkKind::Return(Symbol::Chang1)))
        .map(|(id, _)| *id)
        .collect();
    let [entry, round] = yielded[..] else { panic!("{marks:?}") };
    assert_eq!(piece(&c, start, entry), Some(YIELD));
    assert_eq!(piece(&c, entry, head), Some(8));
    assert_eq!(piece(&c, head, round), Some(YIELD));
    assert_eq!(piece(&c, round, head), Some(24));
    assert_eq!(piece(&c, round, chkfail), Some(12));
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

/// WORKER's runs (load.md 8.3), each after the dispatch 320, end at the next yield's call and
/// start past it: from the entry to its yield, `CCS` 2; on to the outer head's, `CAF; XCH` twice
/// and `CCS`, 10; on to the inner head's, `CAF; XCH; TCF; CCS` 7; and the longest, from the inner
/// head's on: `CAE; AD; TS` 6, overflowing onto `LIMIT` 13, `XCH` 2 and `CHKFAIL` 60, which ends
/// the job. However often the loops go round, a run is one stretch between two yields.
#[test]
fn a_job_s_longest_run_is_from_one_yield_to_the_next() {
    let worker = |c: &Compilation| {
        let row = c.lir().unwrap().jobs.iter().position(|j| j.priority == 10).unwrap();
        c.timing().unwrap().runs[row]
    };
    let c = compiled(NESTED);
    assert_eq!(worker(&c), Some(Mct::new(320 + 6 + 13 + 2 + 60)));
    assert!(segment(&c, "WORKER.start").wcet > Mct::new(320 + 81));
    let more = compiled(&NESTED.replace("1..3", "1..30").replace("1..2", "1..20"));
    assert_eq!(worker(&more), worker(&c));
    assert!(segment(&more, "WORKER.start").wcet > segment(&c, "WORKER.start").wcet);
}

/// MAIN's run goes on through its `goto`'s save into `main`, which yields at its entry: a state's
/// entry isn't a switch point.
#[test]
fn a_run_goes_on_into_the_next_state() {
    let c = compiled(NESTED);
    let (timing, main) = (c.timing().unwrap(), segment(&c, "MAIN.start"));
    assert!(timing.runs[0].unwrap() > main.wcet, "{:?} {:?}", timing.runs, main.wcet);
}

/// WORKER's one activation is its start, which never sleeps: its segment, as it ends the job in
/// the state it starts in.
#[test]
fn an_activation_without_a_sleep_is_its_start() {
    let c = compiled(NESTED);
    let row = c.lir().unwrap().jobs.iter().position(|j| j.priority == 10).unwrap();
    let worker = c.timing().unwrap().activations[row];
    assert_eq!(worker.start, Some(segment(&c, "WORKER.start").wcet));
    assert_eq!(worker.wake, Some(Mct::new(0)));
}

const TICKER: &str = "
state main () {
    $core::start(TICKER);
    $core::start(SPINNER);
    done;
}

job TICKER (priority: 10) {
    state start () {
        goto work();
    }
    state work () {
        $tests::set_raw(slot: 0, value: 1);
        goto wait(for: 5cs) then goto work;
    }
}

job SPINNER (priority: 9) {
    state start () {
        goto b();
    }
    state b () {
        goto start();
    }
}
";

/// TICKER's start goes on into `work` and through its `goto` into `wait`, whose entry sleeps; its
/// wakes go on round through `work` to the sleep again. SPINNER's states go round with no sleep,
/// so its activation has no bound, though each segment has one.
#[test]
fn an_activation_goes_on_to_the_next_sleep_and_a_sleepless_one_has_no_bound() {
    let c = compiled(TICKER);
    let lir = c.lir().unwrap();
    let at = |priority: u16| c.timing().unwrap().activations[lir.jobs.iter().position(|j| j.priority == priority).unwrap()];
    let ticker = at(10);
    let (start, work) = (segment(&c, "TICKER.start").wcet, segment(&c, "TICKER.work").wcet);
    assert!(
        ticker.start.unwrap().get() > start.get() + work.get() - 320,
        "{ticker:?} {start:?} {work:?}"
    );
    assert!(ticker.wake.unwrap().get() > work.get() - 320, "{ticker:?} {work:?}");
    assert_eq!(at(9).start, None);
    assert!(segment(&c, "SPINNER.start").wcet > Mct::new(0));
}

/// A save tests only the requests its own state's code can have staged: its entry cleared the
/// rest. `main` arms `T`, so its save's stretch has the one `TASKARM`; `quiet` makes none, so its
/// stretch is a plain save's, its routine `CAF; TS` 4, though its job arms `T`. (tasks.moon's `MAIN.start` was 2015 mct with
/// every test of its job's requests, against 157 measured; it's now 141 against 133.)
#[test]
fn a_save_tests_only_what_its_state_staged() {
    let c = compiled(
        "
        task T {
            sub run() {}
        }

        state main () {
            $core::arm(T, at: $clock::now() + 1cs);
            goto quiet();
        }

        state quiet () {
            goto end();
        }

        state end () {
            goto $tests::pass;
        }
        ",
    );
    let timing = c.timing().unwrap();
    let stretch = |name| {
        let i = instance(&c, name);
        let s = timing.stretches.iter().find(|s| s.start.instance == i).unwrap();
        let calls: Vec<Symbol> = s
            .worst
            .iter()
            .filter_map(|w| match w {
                WorstStep::Call(s, _) => Some(*s),
                _ => None,
            })
            .collect();
        (s.wcet.unwrap(), calls)
    };
    let (_, main) = stretch("main");
    assert_eq!(main.iter().filter(|&&s| s == Symbol::Taskarm).count(), 1, "{main:?}");
    let (quiet, calls) = stretch("quiet");
    assert_eq!(calls, [Symbol::Ownword, Symbol::Save, Symbol::Swreturn, Symbol::Ownword]);
    assert_eq!(quiet, Mct::new(1 + 21 + 2 + 47 + 4 + 37 + 29));
}
