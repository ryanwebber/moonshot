//! The build report: what it lists for one program that has each kind of check, read from the
//! struct, then one snapshot of each rendering. When the wording changes on purpose, update the
//! expected text here.

use compiler::{
    Options,
    alarm::Check,
    analysis::ranges::Doubt,
    compile,
    hir::Guard,
    report::{Fails, Location, Report, json},
};
use indoc::indoc;
use syntax::SourceMap;

/// Line 6's add can't overflow and line 7's division can't be by zero, so both are removed;
/// every other check stays, for the reason in its comment.
const PROGRAM: &str = indoc! {"
    type Small = int in 0..100;

    sub f(a: int, b: int, s: Small) -> int {
        let big: int = 16000;
        let x = a + b;                     // any two ints can overflow
        let y = s + s;                     // removed: 0..200
        let q = (a / (s + 1)) as int;      // removed: the divisor is 1..101
        let r = (a / b) as int;            // b may be 0
        let w = saturate(big + big);       // always past `int`, but it saturates
        let n = a as Small;                // a may be outside 0..100
        check(a > 0, alarm: 0o4001);       // a may be 0 or less
        return x + y + q + r + w + n;      // any of these can overflow
    }

    state main () {
        $tests::exit_with(value: f(a: 1, b: 2, s: 3));
        done;
    }
"};

fn report() -> Report {
    let mut sources = SourceMap::new();
    let entry = sources.add("main.moon", PROGRAM);
    let c = compile(sources, entry, Options::default());
    assert!(!c.has_errors(), "{}", c.render_diagnostics());
    c.report().expect("the analyses ran")
}

#[test]
fn lists_each_check_that_stays_and_why() {
    let report = report();
    assert_eq!(report.removed, 5);
    let lines: Vec<(&str, Check, Guard, Fails)> = report
        .checks
        .iter()
        .map(|c| (c.source.as_str(), c.check, c.guard, c.fails))
        .collect();
    let user = report.checks[4].check;
    assert!(matches!(user, Check::User(_)));
    assert_eq!(
        lines,
        [
            ("a + b", Check::Overflow, Guard::Checked, Fails::Maybe),
            ("(a / b) as int", Check::DivideByZero, Guard::Checked, Fails::Maybe),
            ("saturate(big + big)", Check::Overflow, Guard::Saturate, Fails::Always),
            // Both ends of the range, as one check.
            ("a as Small", Check::Narrowing, Guard::Checked, Fails::Maybe),
            ("check(a > 0, alarm: 0o4001)", user, Guard::Checked, Fails::Maybe),
            ("x + y", Check::Overflow, Guard::Checked, Fails::Maybe),
            ("x + y + q", Check::Overflow, Guard::Checked, Fails::Maybe),
            ("x + y + q + r", Check::Overflow, Guard::Checked, Fails::Maybe),
            ("x + y + q + r + w", Check::Overflow, Guard::Checked, Fails::Maybe),
            ("x + y + q + r + w + n", Check::Overflow, Guard::Checked, Fails::Maybe),
        ]
    );
    let first = &report.checks[0];
    assert_eq!(
        first.at,
        Location {
            file: "main.moon".to_string(),
            line: 5,
            column: 13,
        }
    );
    assert_eq!(first.body, "f");
    let Doubt::OutOfRange { values, holds } = first.why else {
        panic!("an add is kept for its values, not {:?}", first.why)
    };
    assert_eq!(
        (values.text(), holds.text()),
        ("-32766..32766".to_string(), "-16383..16383".to_string())
    );
    assert!(matches!(report.checks[1].why, Doubt::ZeroDivisor(_)));
    assert!(matches!(report.checks[3].why, Doubt::Reached));
}

#[test]
fn summary() {
    assert_eq!(
        report().summary(),
        indoc! {"
            Checks: 10 remain, 5 removed by range analysis
              7 overflow, 1 divide-by-zero, 1 narrowing, 1 check
              fails every time: main.moon:9:13 overflow in `saturate(big + big)`
        "}
    );
}

#[test]
fn text() {
    assert_eq!(
        report().text(),
        indoc! {r#"
        Checks remaining: 10 (5 removed)
          main.moon:5:13 in f: overflow in `a + b` (alarm 03001)
            it can be -32766..32766, and `int` holds -16383..16383
          main.moon:8:13 in f: divide-by-zero in `(a / b) as int` (alarm 03003)
            the divisor can be -16383..16383, which includes 0
          main.moon:9:13 in f: overflow in `saturate(big + big)` (saturates), fails every time
            it can be 32000, and `int` holds -16383..16383
          main.moon:10:13 in f: narrowing in `a as Small` (alarm 03004)
            range analysis can't prove the value is in the range
          main.moon:11:5 in f: check in `check(a > 0, alarm: 0o4001)` (alarm 04001)
            range analysis can't prove the condition holds
          main.moon:12:12 in f: overflow in `x + y` (alarm 03001)
            it can be -16383..16583, and `int` holds -16383..16383
          main.moon:12:12 in f: overflow in `x + y + q` (alarm 03001)
            it can be -32766..32766, and `int` holds -16383..16383
          main.moon:12:12 in f: overflow in `x + y + q + r` (alarm 03001)
            it can be -32766..32766, and `int` holds -16383..16383
          main.moon:12:12 in f: overflow in `x + y + q + r + w` (alarm 03001)
            it can be 0..32766, and `int` holds -16383..16383
          main.moon:12:12 in f: overflow in `x + y + q + r + w + n` (alarm 03001)
            it can be 0..16483, and `int` holds -16383..16383
        Erasable: 36 of 592 words, 44 before overlay (−18%): 14 in workspaces, 21 for the scheduler, 0 for vars and their working copies, 1 for tests
          MAIN: 23 words: 14 in workspaces (states 1 of 1, subs 13 of 21), 9 for the scheduler, 0 for working copies
          DSKY: 9 words: 0 in workspaces, 9 for the scheduler, 0 for working copies
        Fixed: 190 of 28053 words of code, in 1 bank (05 190); 20 in bank 03 for the tables, 38 in bank 02
          bank 05: 190 of 1023: the fresh start 1, MAIN 166 (2 states, 2 subs), DSKY 18 (1 state), constants 3, CADRs 2
        Timing (MCT; 1 MCT = 11.72 µs):
          job MAIN
            state main, dispatched           538 mct (6.30 ms)  dispatch 257 + 54 + AGREE 20 + 25 + AGREE 20 + 15 + LIMIT 13 + 59 + LIMIT 13 + 2 + CHKFAIL 60
            state MAIN.start, dispatched     400 mct (4.69 ms)  dispatch 257 + 3 + OWNWORD 21 + 2 + SAVE 47 + 4 + SWRETURN 37 + OWNWORD 29
          job DSKY
            state DSKY.start, dispatched    3400 mct (39.8 ms)  dispatch 257 + 2 + PINJKEY 3000 + 1 + OWNWORD 21 + 2 + SAVE 47 + 4 + SWRETURN 37 + OWNWORD 29
          sub f                              868 mct (10.2 ms)  13 + LIMIT 13 + 2 + CHKFAIL 60 + 25 + AGREE 20 + 16 + LIMIT 13 + 2 + CHKFAIL 60 + 7 + LIMIT 13 + 14 + CHKFAIL 60 + 12 + CHKFAIL 60 + 4 + CHKFAIL 60 + 6 + LIMIT 13 + 2 + CHKFAIL 60 + 6 + LIMIT 13 + 2 + CHKFAIL 60 + 6 + LIMIT 13 + 2 + CHKFAIL 60 + 6 + LIMIT 13 + 2 + CHKFAIL 60 + 6 + LIMIT 13 + 2 + CHKFAIL 60 + 9
          sub $tests::exit_with                8 mct (0.094 ms)  8
          longest inhibited                  141 mct (1.65 ms), in DSKY.start  1 + OWNWORD 21 + 2 + SAVE 47 + 4 + SWRETURN 37 + OWNWORD 29
          inhibited, the longest in each:
            in MAIN.start    141 mct (1.65 ms), 138 ms under the rupt lock
            in DSKY.start    141 mct (1.65 ms), 138 ms under the rupt lock
        Load (worst case, of the CPU):
          P00: 15.4% of its load_limit 100%
            MAIN        job    675 mct a start                  0.0%
            DSKY        job    3398 mct a second (trusted)      4.0%
            interrupts         T4RUPT, T5RUPT, counters        11.4%
            at interrupt level: 11.4%, busy period 601 mct
          responses: blocking 257 mct
            MAIN  start       5618 mct
        Trusted (semantics 12.5):
          from Luminary 099: 8 files copied (TAGS_FOR_RELATIVE_SETLOC_AND_BLANK_BANK_CARDS, INTERRUPT_LEAD_INS, T4RUPT_PROGRAM, INTER-BANK_COMMUNICATION, FIXED-FIXED_CONSTANT_POOL, ALARM_AND_ABORT, DAPIDLER_PROGRAM, INTERPRETER), 3 adapted (pinball, t5disp, latch)
          runtime calls, each repeatable, in mct: dispatch 137 + 60 × jobs + 67 × interpreting = 257 · EXIT, leaves · AGREE 20 · LIMIT 13 · SAVE 47 · SWRETURN 37 · OWNWORD 21, leaves 29 · CHANG1 69 + 52 × interpreting = 69 · ENDOFJOB 83 · PINJKEY 3000, leaves 127 · CHKFAIL 60
          @asm: 2 blocks
            <stdlib>/tests.moon:3:5 in $tests::exit_with: CAE value, XCH ASSRTVAL, TC EXIT; repeatable
            <stdlib>/job.moon:18:9 in DSKY.start: TC PINJKEY; repeatable
          ranges: 2 TS skips pruned (Fits)
        "#}
    );
}

#[test]
fn json() {
    assert_eq!(
        report().json(),
        indoc! {r#"
        {
          "checks": [
            {"file": "main.moon", "line": 5, "column": 13, "body": "f", "source": "a + b", "check": "overflow", "alarm": "03001", "fails": "maybe", "why": {"kind": "out-of-range", "type": "int", "values": {"lo": -32766, "hi": 32766}, "holds": {"lo": -16383, "hi": 16383}}},
            {"file": "main.moon", "line": 8, "column": 13, "body": "f", "source": "(a / b) as int", "check": "divide-by-zero", "alarm": "03003", "fails": "maybe", "why": {"kind": "zero-divisor", "type": "int", "values": {"lo": -16383, "hi": 16383}}},
            {"file": "main.moon", "line": 9, "column": 13, "body": "f", "source": "saturate(big + big)", "check": "overflow", "alarm": null, "fails": "always", "why": {"kind": "out-of-range", "type": "int", "values": {"lo": 32000, "hi": 32000}, "holds": {"lo": -16383, "hi": 16383}}},
            {"file": "main.moon", "line": 10, "column": 13, "body": "f", "source": "a as Small", "check": "narrowing", "alarm": "03004", "fails": "maybe", "why": {"kind": "reached"}},
            {"file": "main.moon", "line": 11, "column": 5, "body": "f", "source": "check(a > 0, alarm: 0o4001)", "check": "check", "alarm": "04001", "fails": "maybe", "why": {"kind": "reached"}},
            {"file": "main.moon", "line": 12, "column": 12, "body": "f", "source": "x + y", "check": "overflow", "alarm": "03001", "fails": "maybe", "why": {"kind": "out-of-range", "type": "int", "values": {"lo": -16383, "hi": 16583}, "holds": {"lo": -16383, "hi": 16383}}},
            {"file": "main.moon", "line": 12, "column": 12, "body": "f", "source": "x + y + q", "check": "overflow", "alarm": "03001", "fails": "maybe", "why": {"kind": "out-of-range", "type": "int", "values": {"lo": -32766, "hi": 32766}, "holds": {"lo": -16383, "hi": 16383}}},
            {"file": "main.moon", "line": 12, "column": 12, "body": "f", "source": "x + y + q + r", "check": "overflow", "alarm": "03001", "fails": "maybe", "why": {"kind": "out-of-range", "type": "int", "values": {"lo": -32766, "hi": 32766}, "holds": {"lo": -16383, "hi": 16383}}},
            {"file": "main.moon", "line": 12, "column": 12, "body": "f", "source": "x + y + q + r + w", "check": "overflow", "alarm": "03001", "fails": "maybe", "why": {"kind": "out-of-range", "type": "int", "values": {"lo": 0, "hi": 32766}, "holds": {"lo": -16383, "hi": 16383}}},
            {"file": "main.moon", "line": 12, "column": 12, "body": "f", "source": "x + y + q + r + w + n", "check": "overflow", "alarm": "03001", "fails": "maybe", "why": {"kind": "out-of-range", "type": "int", "values": {"lo": 0, "hi": 16483}, "holds": {"lo": -16383, "hi": 16383}}}
          ],
          "removed": 5,
          "returns": [],
          "quiet_loops": [],
          "erasable": {"workspaces": 14, "before_overlay": 22, "scheduler": 21, "vars": 0, "tests": 1, "available": 592, "switched": [], "by_root": [{"root": "MAIN", "ebank": null, "workspaces": 14, "states": {"words": 1, "before_overlay": 1}, "subs": {"words": 13, "before_overlay": 21}, "scheduler": 9, "copies": 0}, {"root": "DSKY", "ebank": null, "workspaces": 0, "states": {"words": 0, "before_overlay": 0}, "subs": {"words": 0, "before_overlay": 0}, "scheduler": 9, "copies": 0}], "by_program": []},
          "fixed": {"banks": [{"bank": "05", "words": 190, "room": 1023, "parts": [{"part": "the fresh start", "words": 1, "states": 0, "subs": 0}, {"part": "MAIN", "words": 166, "states": 2, "subs": 2}, {"part": "DSKY", "words": 18, "states": 1, "subs": 0}], "constants": 3, "cadrs": 2, "far_pairs": 0}], "far_calls": 0, "far_gotos": 0, "tables": 20, "bank02": 38, "available": 28053},
          "interpreter": {"regions": 0, "deepest": 0, "limit": 34, "at": null},
          "timing": {"jobs": [{"job": "MAIN", "segments": [{"what": "state main, dispatched", "wcet": 538, "worst": "dispatch 257 + 54 + AGREE 20 + 25 + AGREE 20 + 15 + LIMIT 13 + 59 + LIMIT 13 + 2 + CHKFAIL 60"}, {"what": "state MAIN.start, dispatched", "wcet": 400, "worst": "dispatch 257 + 3 + OWNWORD 21 + 2 + SAVE 47 + 4 + SWRETURN 37 + OWNWORD 29"}]}, {"job": "DSKY", "segments": [{"what": "state DSKY.start, dispatched", "wcet": 3400, "worst": "dispatch 257 + 2 + PINJKEY 3000 + 1 + OWNWORD 21 + 2 + SAVE 47 + 4 + SWRETURN 37 + OWNWORD 29"}]}], "tasks": [], "subs": [{"what": "sub f", "wcet": 868, "worst": "13 + LIMIT 13 + 2 + CHKFAIL 60 + 25 + AGREE 20 + 16 + LIMIT 13 + 2 + CHKFAIL 60 + 7 + LIMIT 13 + 14 + CHKFAIL 60 + 12 + CHKFAIL 60 + 4 + CHKFAIL 60 + 6 + LIMIT 13 + 2 + CHKFAIL 60 + 6 + LIMIT 13 + 2 + CHKFAIL 60 + 6 + LIMIT 13 + 2 + CHKFAIL 60 + 6 + LIMIT 13 + 2 + CHKFAIL 60 + 6 + LIMIT 13 + 2 + CHKFAIL 60 + 9"}, {"what": "sub $tests::exit_with", "wcet": 8, "worst": "8"}], "longest_inhibited": {"what": "in DSKY.start", "wcet": 141, "worst": "1 + OWNWORD 21 + 2 + SAVE 47 + 4 + SWRETURN 37 + OWNWORD 29"}, "inhibited": [{"what": "in MAIN.start", "wcet": 141, "worst": "1 + OWNWORD 21 + 2 + SAVE 47 + 4 + SWRETURN 37 + OWNWORD 29", "rupt_lock_margin": 11805}, {"what": "in DSKY.start", "wcet": 141, "worst": "1 + OWNWORD 21 + 2 + SAVE 47 + 4 + SWRETURN 37 + OWNWORD 29", "rupt_lock_margin": 11805}], "over_rupt_lock": [], "never_released": []},
          "load": {"programs": [{"name": "P00", "limit": 100, "background": 0, "total": 15.4, "interrupt": 11.4, "interrupts": 11.4, "busy": 601, "roots": [{"name": "MAIN", "kind": "job", "how": "675 mct a start", "share": 0.0}, {"name": "DSKY", "kind": "job", "how": "3398 mct a second (trusted)", "share": 4.0}]}], "blocking": 257, "responses": [{"name": "MAIN", "release": "start", "mct": 5618, "over": false, "limit": null, "steps": null}], "findings": []},
          "trusted": {"luminary": [{"file": "runtime/luminary/TAGS_FOR_RELATIVE_SETLOC_AND_BLANK_BANK_CARDS.agc", "copied": true}, {"file": "runtime/luminary/INTERRUPT_LEAD_INS.agc", "copied": true}, {"file": "runtime/luminary/T4RUPT_PROGRAM.agc", "copied": true}, {"file": "runtime/luminary/INTER-BANK_COMMUNICATION.agc", "copied": true}, {"file": "runtime/luminary/FIXED-FIXED_CONSTANT_POOL.agc", "copied": true}, {"file": "runtime/luminary/ALARM_AND_ABORT.agc", "copied": true}, {"file": "runtime/luminary/DAPIDLER_PROGRAM.agc", "copied": true}, {"file": "runtime/pinball/pinball.agc", "copied": false}, {"file": "runtime/adapted/t5disp.agc", "copied": false}, {"file": "runtime/adapted/latch.agc", "copied": false}, {"file": "runtime/luminary/INTERPRETER.agc", "copied": true}], "dispatch": {"cost": "137 + 60 × jobs + 67 × interpreting", "mct": 257}, "runtime": [{"call": "EXIT", "name": "$runtime::exit", "effect": "repeatable", "cost": null, "leave": null}, {"call": "AGREE", "name": "$runtime::agree", "effect": "repeatable", "cost": {"cost": "20", "mct": 20}, "leave": null}, {"call": "LIMIT", "name": "$runtime::limit", "effect": "repeatable", "cost": {"cost": "13", "mct": 13}, "leave": null}, {"call": "SAVE", "name": "$runtime::save", "effect": "repeatable", "cost": {"cost": "47", "mct": 47}, "leave": null}, {"call": "SWRETURN", "name": "$runtime::save_return", "effect": "repeatable", "cost": {"cost": "37", "mct": 37}, "leave": null}, {"call": "OWNWORD", "name": "$runtime::own_word", "effect": "repeatable", "cost": {"cost": "21", "mct": 21}, "leave": {"cost": "29", "mct": 29}}, {"call": "CHANG1", "name": "$runtime::yield", "effect": "repeatable", "cost": {"cost": "69 + 52 × interpreting", "mct": 69}, "leave": null}, {"call": "ENDOFJOB", "name": "$runtime::end_job", "effect": "repeatable", "cost": {"cost": "83", "mct": 83}, "leave": null}, {"call": "PINJKEY", "name": "$runtime::dsky_work", "effect": "repeatable", "cost": {"cost": "3000", "mct": 3000}, "leave": {"cost": "127", "mct": 127}}, {"call": "CHKFAIL", "name": "$runtime::check_failed", "effect": "repeatable", "cost": {"cost": "60", "mct": 60}, "leave": null}], "asm": [{"file": "<stdlib>/tests.moon", "line": 3, "column": 5, "body": "$tests::exit_with", "instructions": ["CAE value", "XCH ASSRTVAL", "TC EXIT"], "effect": "repeatable"}, {"file": "<stdlib>/job.moon", "line": 18, "column": 9, "body": "DSKY.start", "instructions": ["TC PINJKEY"], "effect": "repeatable"}], "fits": 2}
        }
        "#}
    );
}

/// Example 16.1 of docs/semantics.md, as examples/time_to_ground.moon has it. The division by
/// zero is removed (`hdot` is negative past the `if`) and so is `(e * 0.5) as Rate` (half a Rate
/// is always a Rate); the saturated quotient is all that stays.
#[test]
fn example_16_1() {
    let mut sources = SourceMap::new();
    let entry = sources.add("time_to_ground.moon", include_str!("../../../examples/time_to_ground.moon"));
    let c = compile(sources, entry, Options::default());
    assert!(!c.has_errors(), "{}", c.render_diagnostics());
    assert_eq!(
        c.report().expect("the analyses ran").text(),
        indoc! {"
        Checks remaining: 1 (2 removed)
          time_to_ground.moon:21:12 in time_to_ground: quotient in `saturate(h / -hdot)` (saturates)
            it can be -536870910..536870910, and `int` holds -16383..16383
        Erasable: 35 of 592 words, 41 before overlay (−15%): 13 in workspaces, 21 for the scheduler, 0 for vars and their working copies, 1 for tests
          MAIN: 22 words: 13 in workspaces (states 2 of 2, subs 11 of 17), 9 for the scheduler, 0 for working copies
          DSKY: 9 words: 0 in workspaces, 9 for the scheduler, 0 for working copies
        Fixed: 185 of 28053 words of code, in 1 bank (05 185); 20 in bank 03 for the tables, 38 in bank 02
          bank 05: 185 of 1023: the fresh start 1, MAIN 159 (2 states, 3 subs), DSKY 18 (1 state), constants 5, CADRs 2
        Timing (MCT; 1 MCT = 11.72 µs):
          job MAIN
            state main, dispatched           456 mct (5.34 ms)  dispatch 257 + 62 + AGREE 20 + 21 + LIMIT 13 + 83
            state MAIN.start, dispatched     400 mct (4.69 ms)  dispatch 257 + 3 + OWNWORD 21 + 2 + SAVE 47 + 4 + SWRETURN 37 + OWNWORD 29
          job DSKY
            state DSKY.start, dispatched    3400 mct (39.8 ms)  dispatch 257 + 2 + PINJKEY 3000 + 1 + OWNWORD 21 + 2 + SAVE 47 + 4 + SWRETURN 37 + OWNWORD 29
          sub time_to_ground                 113 mct (1.32 ms)  48 + AGREE 20 + 21 + LIMIT 13 + 11
          sub classify                        35 mct (0.410 ms)  35
          sub $tests::exit_with                8 mct (0.094 ms)  8
          longest inhibited                  141 mct (1.65 ms), in DSKY.start  1 + OWNWORD 21 + 2 + SAVE 47 + 4 + SWRETURN 37 + OWNWORD 29
          inhibited, the longest in each:
            in MAIN.start    141 mct (1.65 ms), 138 ms under the rupt lock
            in DSKY.start    141 mct (1.65 ms), 138 ms under the rupt lock
        Load (worst case, of the CPU):
          P00: 15.4% of its load_limit 100%
            MAIN        job    593 mct a start                  0.0%
            DSKY        job    3398 mct a second (trusted)      4.0%
            interrupts         T4RUPT, T5RUPT, counters        11.4%
            at interrupt level: 11.4%, busy period 601 mct
          responses: blocking 257 mct
            MAIN  start       5536 mct
        Trusted (semantics 12.5):
          from Luminary 099: 8 files copied (TAGS_FOR_RELATIVE_SETLOC_AND_BLANK_BANK_CARDS, INTERRUPT_LEAD_INS, T4RUPT_PROGRAM, INTER-BANK_COMMUNICATION, FIXED-FIXED_CONSTANT_POOL, ALARM_AND_ABORT, DAPIDLER_PROGRAM, INTERPRETER), 3 adapted (pinball, t5disp, latch)
          runtime calls, each repeatable, in mct: dispatch 137 + 60 × jobs + 67 × interpreting = 257 · EXIT, leaves · AGREE 20 · LIMIT 13 · SAVE 47 · SWRETURN 37 · OWNWORD 21, leaves 29 · CHANG1 69 + 52 × interpreting = 69 · ENDOFJOB 83 · PINJKEY 3000, leaves 127
          @asm: 2 blocks
            <stdlib>/tests.moon:3:5 in $tests::exit_with: CAE value, XCH ASSRTVAL, TC EXIT; repeatable
            <stdlib>/job.moon:18:9 in DSKY.start: TC PINJKEY; repeatable
          ranges: 2 TS skips pruned (Fits)
        "}
    );
}

/// An arm reads what it captures in place, so range analysis starts it with what the caller
/// knew at its `goto`: past the `if`, `n` is at least 1, and `n - 1` in the arm can't overflow.
/// `m`, captured where it may be anything, keeps its check.
#[test]
fn an_arm_knows_its_captures_as_the_caller_did() {
    const ARM: &str = indoc! {"
        state main () {
            goto count(n: 5, m: 0);
        }

        state count (n: int, m: int) {
            if n <= 0 {
                $tests::exit_with(value: m);
                done;
            }
            goto wait(for: 2cs) then goto count(n: n - 1, m: m - 1);
        }
    "};
    let mut sources = SourceMap::new();
    let entry = sources.add("main.moon", ARM);
    let c = compile(sources, entry, Options::default());
    assert!(!c.has_errors(), "{}", c.render_diagnostics());
    let report = c.report().expect("the analyses ran");
    let in_arm: Vec<&str> = report
        .checks
        .iter()
        .filter(|c| c.body == "count.then.elapsed")
        .map(|c| c.source.as_str())
        .collect();
    assert_eq!(in_arm, ["m - 1"]);
}

/// A loop after a committed action in a job that another job can restart has no yield, and the
/// report lists it with its job; a loop before the action yields and isn't listed.
#[test]
fn lists_each_loop_without_a_yield() {
    const JOBS: &str = indoc! {"
        job FIRE (priority: 5) {
            state start () {
                var n: int = 0;
                for i in 1..3 {
                    n = wrap(n + i);
                }
                commit pulse();
                for i in 1..3 {
                    n = wrap(n + i);
                }
                done;
            }
        }

        job RETRY (priority: 9, on_error: OnError::Restart) {
            state start () {
                done;
            }
        }

        state main () {
            $core::start(FIRE);
            $core::start(RETRY);
            done;
        }

        sub pulse () once {
            var x: int = 0;
            commit {
                @asm CA (x);
                @asm TS (x);
            }
        }
    "};
    let mut sources = SourceMap::new();
    let entry = sources.add("main.moon", JOBS);
    let c = compile(sources, entry, Options::default());
    assert!(!c.has_errors(), "{}", c.render_diagnostics());
    let report = c.report().expect("the analyses ran");
    let quiet: Vec<(usize, &str, &str)> = report
        .quiet_loops
        .iter()
        .map(|l| (l.at.line, l.body.as_str(), l.job.as_str()))
        .collect();
    assert_eq!(quiet, [(8, "FIRE.start", "FIRE")]);
    let json = json::parse(&report.json()).expect("the report's JSON");
    let loops: Vec<(Option<&str>, Option<u64>, Option<&str>)> = json["quiet_loops"]
        .iter()
        .map(|l| (l["file"].as_str(), l["line"].as_u64(), l["job"].as_str()))
        .collect();
    assert_eq!(loops, [(Some("main.moon"), Some(8), Some("FIRE"))]);
}

/// The trusted list: the Luminary files every program links, each runtime routine the program
/// calls with its effect and cost, and each `@asm` block with what it declares, a plain one
/// `once` and a marked one `repeatable`.
#[test]
fn lists_what_the_compiler_trusts() {
    const ASM: &str = indoc! {"
        state main () {
            commit pulse();
            $tests::exit_with(value: bit());
            done;
        }

        sub pulse () once {
            var x: int = 0;
            commit {
                @asm CA (x);
                @asm TS (x);
            }
        }

        sub bit () -> int {
            var b: int = 1;
            @asm(effect: repeatable) CA (b);
            return b;
        }
    "};
    let mut sources = SourceMap::new();
    let entry = sources.add("main.moon", ASM);
    let c = compile(sources, entry, Options::default());
    assert!(!c.has_errors(), "{}", c.render_diagnostics());
    let json = json::parse(&c.report().expect("the analyses ran").json()).expect("the report's JSON");
    let trusted = &json["trusted"];

    let luminary: Vec<(&str, bool)> = trusted["luminary"]
        .iter()
        .map(|f| (f["file"].as_str().unwrap(), f["copied"] == json::Value::Bool(true)))
        .collect();
    assert!(luminary.contains(&("runtime/luminary/INTERPRETER.agc", true)), "{luminary:?}");
    assert!(luminary.contains(&("runtime/adapted/latch.agc", false)), "{luminary:?}");

    let call = |name: &str| trusted["runtime"].iter().find(|c| c["call"].as_str() == Some(name)).cloned();
    let exit = call("EXIT").expect("exit_with calls EXIT");
    assert_eq!(exit["effect"].as_str(), Some("repeatable"));
    assert_eq!(exit["cost"], json::Value::Null, "EXIT leaves and doesn't come back");
    assert_eq!(call("SAVE").expect("main's done saves")["cost"]["mct"].as_u64(), Some(47));
    assert!(call("SLEEPJOB").is_none(), "nothing waits");
    assert_eq!(trusted["dispatch"]["mct"].as_u64(), Some(257));

    let asm: Vec<(&str, u64, Vec<&str>, &str)> = trusted["asm"]
        .iter()
        .filter(|a| a["file"].as_str() == Some("main.moon"))
        .map(|a| {
            let instructions = a["instructions"].iter().map(|i| i.as_str().unwrap()).collect();
            (
                a["body"].as_str().unwrap(),
                a["line"].as_u64().unwrap(),
                instructions,
                a["effect"].as_str().unwrap(),
            )
        })
        .collect();
    assert_eq!(
        asm,
        [
            ("pulse", 10, vec!["CA x", "TS x"], "once"),
            ("bit", 17, vec!["CA b"], "repeatable")
        ]
    );
}

/// P63's two jobs run together and P64's one never runs with them, so it takes their words:
/// the report says, for each program, how many of its jobs' words the others take too.
#[test]
fn shows_what_each_program_shares() {
    const PROGRAMS: &str = indoc! {"
        job A (priority: 12) {
            state start () {
                goto hold(t: 1);
            }

            state hold (t: int) {
                goto wait(for: 1cs) then goto $program::select(next: P64);
            }
        }

        job B (priority: 12) {
            state start () {
                goto hold(t: 2);
            }

            state hold (t: int) {
                goto wait(for: 1cs) then goto hold(t: t);
            }
        }

        job C (priority: 12) {
            state start () {
                goto hold(t: 3);
            }

            state hold (t: int) {
                goto wait(for: 1cs) then goto hold(t: t);
            }
        }

        program P63(number: 63) { A, B }

        program P64(number: 64) { C }

        state main () {
            goto $program::select(next: P63);
        }
    "};
    let mut sources = SourceMap::new();
    let entry = sources.add("main.moon", PROGRAMS);
    let c = compile(sources, entry, Options::default());
    assert!(!c.has_errors(), "{}", c.render_diagnostics());
    let report = c.report().expect("the analyses ran");
    let json = json::parse(&report.json()).expect("the report's JSON");
    let programs: Vec<(&str, Vec<&str>, u64, u64, u64)> = json["erasable"]["by_program"]
        .iter()
        .map(|p| {
            (
                p["program"].as_str().unwrap(),
                p["jobs"].iter().map(|j| j.as_str().unwrap()).collect(),
                p["workspaces"].as_u64().unwrap(),
                p["before_overlay"].as_u64().unwrap(),
                p["shared"].as_u64().unwrap(),
            )
        })
        .collect();
    assert_eq!(
        programs,
        [("P63", vec!["A", "B"], 16, 17, 7), ("P64", vec!["C"], 8, 8, 7)],
        "{}",
        report.json()
    );
}

/// Each task's run and each instance's longest inhibited stretch show how far under the 140 ms
/// rupt lock they are, in the text and in the JSON.
#[test]
fn shows_each_task_and_stretch_margin_to_the_rupt_lock() {
    let mut sources = SourceMap::new();
    let entry = sources.add("tasks.moon", include_str!("../../../examples/tasks.moon"));
    let c = compile(sources, entry, Options::default());
    assert!(!c.has_errors(), "{}", c.render_diagnostics());
    let report = c.report().expect("the analyses ran");
    let timing = &report.timing;
    let instances: Vec<&str> = timing.inhibited.iter().map(|s| s.what.as_str()).collect();
    assert_eq!(
        instances,
        [
            "in main",
            "in check",
            "in MAIN.start",
            "in wait",
            "in main.then.elapsed",
            "in DSKY.start"
        ]
    );
    let longest = timing.longest_inhibited.as_ref().expect("a stretch ends");
    assert!(
        timing
            .inhibited
            .iter()
            .any(|s| s.what == longest.what && s.wcet == longest.wcet)
    );
    // In the JSON, as a tool reads it: 1092 mct is 127 ms under the rupt lock's 11946.
    let json = json::parse(&report.json()).expect("the report's JSON");
    let timing = &json["timing"];
    let sample = timing["tasks"].iter().find(|t| t["what"].as_str() == Some("task SAMPLE"));
    let sample = sample.expect("SAMPLE's run");
    assert_eq!(
        (sample["wcet"].as_u64(), sample["rupt_lock_margin"].as_u64()),
        (Some(1092), Some(10854))
    );
    let stretches: Vec<(&str, u64, u64)> = timing["inhibited"]
        .iter()
        .map(|s| {
            (
                s["what"].as_str().unwrap(),
                s["wcet"].as_u64().unwrap(),
                s["rupt_lock_margin"].as_u64().unwrap(),
            )
        })
        .collect();
    assert_eq!(stretches[..2], [("in main", 2026, 9920), ("in check", 434, 11512)]);
}

/// Range analysis bounds a conversion between units with the factor it multiplies by, rounded:
/// 1/100 is a little over, so 100 cs is just over 1 s before it's truncated. To an `sp<B2>` that
/// truncates to 1 s, inside `Step`; a `dp` keeps the excess, so its check stays.
#[test]
fn a_unit_conversion_is_bounded_with_its_rounded_factor() {
    const CONVERT: &str = indoc! {"
        type Ticks = sp<B14, cs> in 0cs .. 100cs;
        type Step  = sp<B2, s> in 0.0s .. 1.0s;
        type Fine  = dp<B2, s> in 0.0s .. 1.0s;

        sub step(t: Ticks) -> Step {
            return t as Step;
        }

        sub fine(t: Ticks) -> Fine {
            return t as Fine;
        }

        state main () {
            $tests::set_raw(slot: 0, value: step(t: 50cs));
            $tests::set_raw(slot: 1, value: fine(t: 50cs));
            done;
        }
    "};
    let mut sources = SourceMap::new();
    let entry = sources.add("main.moon", CONVERT);
    let c = compile(sources, entry, Options::default());
    assert!(!c.has_errors(), "{}", c.render_diagnostics());
    let report = c.report().expect("the analyses ran");
    let kept: Vec<(&str, &str)> = report.checks.iter().map(|c| (c.body.as_str(), c.source.as_str())).collect();
    assert_eq!(kept, [("fine", "t as Fine")]);
}
