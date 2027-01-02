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
        Erasable: 41 of 584 words, 75 before overlay (−45%): 19 in workspaces, 21 for the scheduler, 0 for vars and their working copies, 1 for tests
          MAIN: 23 words: 14 in workspaces (states 1 of 1, subs 13 of 21), 9 for the scheduler, 0 for working copies
          DSKY: 17 words: 8 in workspaces (states 5 of 9, subs 7 of 22), 9 for the scheduler, 0 for working copies
        Fixed: 424 of 27789 words of code, in 1 bank (05 424); 22 in bank 03 for the tables (111 left), 43 in bank 02 (20 left)
          bank 05: 424 of 1023: the fresh start 1, MAIN 166 (2 states, 2 subs), DSKY 246 (4 states, 7 subs), constants 4, CADRs 7
        Timing (MCT; 1 MCT = 11.72 µs):
          job MAIN
            state main, dispatched               547 mct (6.41 ms)  dispatch 266 + 54 + AGREE 20 + 25 + AGREE 20 + 15 + LIMIT 13 + 59 + LIMIT 13 + 2 + CHKFAIL 60
            state MAIN.start, dispatched         421 mct (4.93 ms)  dispatch 266 + 3 + OWNWORD 21 + 2 + SAVE 54 + 4 + SWRETURN 42 + OWNWORD 29
          job DSKY
            state DSKY.start, dispatched        1189 mct (13.9 ms)  dispatch 266 + 16 + PINJKEY 700 + 48 + OWNWORD 21 + 2 + SAVE 54 + 11 + SWRETURN 42 + OWNWORD 29
            state DSKY.show, dispatched         3462 mct (40.6 ms)  dispatch 266 + 20 + PINSTD 164 + 53 + PINSHOW 2800 + 7 + OWNWORD 21 + 2 + SAVE 54 + 4 + SWRETURN 42 + OWNWORD 29
            state DSKY.answer, dispatched        562 mct (6.59 ms)  dispatch 266 + 47 + OPERERR 90 + 7 + OWNWORD 21 + 2 + SAVE 54 + 4 + SWRETURN 42 + OWNWORD 29
            state change_program, dispatched     456 mct (5.34 ms)  dispatch 266 + 12 + OPERERR 90 + 5 + ENDOFJOB 83
          sub f                                  868 mct (10.2 ms)  13 + LIMIT 13 + 2 + CHKFAIL 60 + 25 + AGREE 20 + 16 + LIMIT 13 + 2 + CHKFAIL 60 + 7 + LIMIT 13 + 14 + CHKFAIL 60 + 12 + CHKFAIL 60 + 4 + CHKFAIL 60 + 6 + LIMIT 13 + 2 + CHKFAIL 60 + 6 + LIMIT 13 + 2 + CHKFAIL 60 + 6 + LIMIT 13 + 2 + CHKFAIL 60 + 6 + LIMIT 13 + 2 + CHKFAIL 60 + 6 + LIMIT 13 + 2 + CHKFAIL 60 + 9
          sub $tests::exit_with                    8 mct (0.094 ms)  8
          sub $dsky::standard                    198 mct (2.32 ms)  13 + PINSTD 164 + 21
          sub $dsky::oper_err                    104 mct (1.22 ms)  9 + OPERERR 90 + 5
          sub $pinball::next                     739 mct (8.66 ms)  13 + PINJKEY 700 + 26
          sub $pinball::show                    2820 mct (33.0 ms)  14 + PINSHOW 2800 + 6
          sub noun                               215 mct (2.52 ms)  17 + PINSTD 164 + 34
          sub load                                12 mct (0.141 ms)  12
          sub verb                                12 mct (0.141 ms)  12
          longest inhibited                      160 mct (1.88 ms), in DSKY.start  1 + OWNWORD 21 + 2 + SAVE 54 + 11 + SWRETURN 42 + OWNWORD 29
          inhibited, the longest in each:
            in MAIN.start     153 mct (1.79 ms), 27.1 ms under the rupt lock
            in DSKY.start     160 mct (1.88 ms), 27.0 ms under the rupt lock
            in DSKY.show      153 mct (1.79 ms), 27.1 ms under the rupt lock
            in DSKY.answer    157 mct (1.84 ms), 27.0 ms under the rupt lock
        Load (worst case, of the CPU):
          P00: 23.1% of its load_limit 100%
            MAIN        job    696 mct a start                                                                             0.0%
            DSKY        job    1296 mct a key each 100 cs (8 at 20 cs) or lights each 500 cs, 4492 a round each 96 cs      9.1%
            interrupts         T4RUPT, T5RUPT, DOWNRUPT, counters                                                         14.0%
            at interrupt level: 14.0%, busy period 799 mct
          responses: blocking 266 mct
            MAIN  start      11761 mct
          rupt lock: longest stretch 266 mct of 2464, longest interrupt 263 mct of 11861
          night watchman: longest run 4418 mct of 54527 (DSKY)
          latency: T5RUPT 396 mct, T3RUPT 450 mct of 10240, T4RUPT 625 mct of 10240, DOWNRUPT 892 mct
        Trusted (semantics 12.5):
          from Luminary 099: 8 files copied (TAGS_FOR_RELATIVE_SETLOC_AND_BLANK_BANK_CARDS, INTERRUPT_LEAD_INS, T4RUPT_PROGRAM, INTER-BANK_COMMUNICATION, FIXED-FIXED_CONSTANT_POOL, ALARM_AND_ABORT, DAPIDLER_PROGRAM, INTERPRETER), 3 adapted (pinball, t5disp, latch)
          runtime calls, each repeatable, in mct: dispatch 146 + 60 × jobs + 67 × interpreting = 266 · EXIT, leaves · AGREE 20 · LIMIT 13 · SAVE 54 · SWRETURN 42 · OWNWORD 21, leaves 29 · CHANG1 72 + 52 × interpreting = 72 · ENDOFJOB 83 · PINJKEY 700, leaves 150 · PINSHOW 2800 · PINNOSHW 800 · PINSTD 164 · OPERERR 90 · CHKFAIL 60
          @asm: 6 blocks
            <stdlib>/tests.moon:3:5 in $tests::exit_with: CAE value, XCH ASSRTVAL, TC EXIT; repeatable
            <stdlib>/dsky.moon:65:5 in $dsky::standard: CA number, TS PINARG, CA found, TC PINSTD, TS found; repeatable
            <stdlib>/dsky.moon:76:5 in $dsky::oper_err: CA zero, TC OPERERR; repeatable
            <stdlib>/pinball.moon:18:5 in $pinball::next: CA key, TC PINJKEY, TS key, CA PINARG, TS number; repeatable
            <stdlib>/pinball.moon:31:9 in $pinball::show: CA zero, TC PINSHOW; repeatable
            <stdlib>/pinball.moon:34:9 in $pinball::show: CA zero, TC PINNOSHW; repeatable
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
          "erasable": {"workspaces": 19, "before_overlay": 53, "scheduler": 21, "vars": 0, "tests": 1, "spsin": 0, "available": 584, "switched": [], "by_root": [{"root": "MAIN", "ebank": null, "workspaces": 14, "states": {"words": 1, "before_overlay": 1}, "subs": {"words": 13, "before_overlay": 21}, "scheduler": 9, "copies": 0}, {"root": "DSKY", "ebank": null, "workspaces": 8, "states": {"words": 5, "before_overlay": 9}, "subs": {"words": 7, "before_overlay": 22}, "scheduler": 9, "copies": 0}], "by_program": []},
          "pad": [],
          "fixed": {"banks": [{"bank": "05", "words": 424, "room": 1023, "parts": [{"part": "the fresh start", "words": 1, "states": 0, "subs": 0}, {"part": "MAIN", "words": 166, "states": 2, "subs": 2}, {"part": "DSKY", "words": 246, "states": 4, "subs": 7}], "constants": 4, "cadrs": 7, "far_pairs": 0}], "far_calls": 0, "far_gotos": 0, "tables": 22, "tables_left": 111, "bank02": 43, "bank02_left": 20, "available": 27789},
          "interpreter": {"regions": 0, "deepest": 0, "limit": 34, "at": null},
          "timing": {"jobs": [{"job": "MAIN", "segments": [{"what": "state main, dispatched", "wcet": 547, "worst": "dispatch 266 + 54 + AGREE 20 + 25 + AGREE 20 + 15 + LIMIT 13 + 59 + LIMIT 13 + 2 + CHKFAIL 60"}, {"what": "state MAIN.start, dispatched", "wcet": 421, "worst": "dispatch 266 + 3 + OWNWORD 21 + 2 + SAVE 54 + 4 + SWRETURN 42 + OWNWORD 29"}]}, {"job": "DSKY", "segments": [{"what": "state DSKY.start, dispatched", "wcet": 1189, "worst": "dispatch 266 + 16 + PINJKEY 700 + 48 + OWNWORD 21 + 2 + SAVE 54 + 11 + SWRETURN 42 + OWNWORD 29"}, {"what": "state DSKY.show, dispatched", "wcet": 3462, "worst": "dispatch 266 + 20 + PINSTD 164 + 53 + PINSHOW 2800 + 7 + OWNWORD 21 + 2 + SAVE 54 + 4 + SWRETURN 42 + OWNWORD 29"}, {"what": "state DSKY.answer, dispatched", "wcet": 562, "worst": "dispatch 266 + 47 + OPERERR 90 + 7 + OWNWORD 21 + 2 + SAVE 54 + 4 + SWRETURN 42 + OWNWORD 29"}, {"what": "state change_program, dispatched", "wcet": 456, "worst": "dispatch 266 + 12 + OPERERR 90 + 5 + ENDOFJOB 83"}]}], "tasks": [], "subs": [{"what": "sub f", "wcet": 868, "worst": "13 + LIMIT 13 + 2 + CHKFAIL 60 + 25 + AGREE 20 + 16 + LIMIT 13 + 2 + CHKFAIL 60 + 7 + LIMIT 13 + 14 + CHKFAIL 60 + 12 + CHKFAIL 60 + 4 + CHKFAIL 60 + 6 + LIMIT 13 + 2 + CHKFAIL 60 + 6 + LIMIT 13 + 2 + CHKFAIL 60 + 6 + LIMIT 13 + 2 + CHKFAIL 60 + 6 + LIMIT 13 + 2 + CHKFAIL 60 + 6 + LIMIT 13 + 2 + CHKFAIL 60 + 9"}, {"what": "sub $tests::exit_with", "wcet": 8, "worst": "8"}, {"what": "sub $dsky::standard", "wcet": 198, "worst": "13 + PINSTD 164 + 21"}, {"what": "sub $dsky::oper_err", "wcet": 104, "worst": "9 + OPERERR 90 + 5"}, {"what": "sub $pinball::next", "wcet": 739, "worst": "13 + PINJKEY 700 + 26"}, {"what": "sub $pinball::show", "wcet": 2820, "worst": "14 + PINSHOW 2800 + 6"}, {"what": "sub noun", "wcet": 215, "worst": "17 + PINSTD 164 + 34"}, {"what": "sub load", "wcet": 12, "worst": "12"}, {"what": "sub verb", "wcet": 12, "worst": "12"}], "longest_inhibited": {"what": "in DSKY.start", "wcet": 160, "worst": "1 + OWNWORD 21 + 2 + SAVE 54 + 11 + SWRETURN 42 + OWNWORD 29"}, "inhibited": [{"what": "in MAIN.start", "wcet": 153, "worst": "1 + OWNWORD 21 + 2 + SAVE 54 + 4 + SWRETURN 42 + OWNWORD 29", "rupt_lock_margin": 2311}, {"what": "in DSKY.start", "wcet": 160, "worst": "1 + OWNWORD 21 + 2 + SAVE 54 + 11 + SWRETURN 42 + OWNWORD 29", "rupt_lock_margin": 2304}, {"what": "in DSKY.show", "wcet": 153, "worst": "1 + OWNWORD 21 + 2 + SAVE 54 + 4 + SWRETURN 42 + OWNWORD 29", "rupt_lock_margin": 2311}, {"what": "in DSKY.answer", "wcet": 157, "worst": "1 + OWNWORD 21 + 2 + SAVE 54 + 8 + SWRETURN 42 + OWNWORD 29", "rupt_lock_margin": 2307}], "never_released": []},
          "load": {"programs": [{"name": "P00", "limit": 100, "background": 0, "total": 23.1, "interrupt": 14.0, "interrupts": 14.0, "busy": 799, "roots": [{"name": "MAIN", "kind": "job", "how": "696 mct a start", "share": 0.0}, {"name": "DSKY", "kind": "job", "how": "1296 mct a key each 100 cs (8 at 20 cs) or lights each 500 cs, 4492 a round each 96 cs", "share": 9.1}]}], "blocking": 266, "responses": [{"name": "MAIN", "release": "start", "mct": 11761, "over": false, "limit": null, "steps": null}], "stretch": 266, "handler": 263, "watch": {"job": "DSKY", "mct": 4418}, "latency": [{"name": "T5RUPT", "mct": 396, "over": false, "late": null, "drops": null}, {"name": "T3RUPT", "mct": 450, "over": false, "late": 10240, "drops": null}, {"name": "T4RUPT", "mct": 625, "over": false, "late": 10240, "drops": null}, {"name": "DOWNRUPT", "mct": 892, "over": false, "late": null, "drops": 1706}], "findings": []},
          "trusted": {"luminary": [{"file": "runtime/luminary/TAGS_FOR_RELATIVE_SETLOC_AND_BLANK_BANK_CARDS.agc", "copied": true}, {"file": "runtime/luminary/INTERRUPT_LEAD_INS.agc", "copied": true}, {"file": "runtime/luminary/T4RUPT_PROGRAM.agc", "copied": true}, {"file": "runtime/luminary/INTER-BANK_COMMUNICATION.agc", "copied": true}, {"file": "runtime/luminary/FIXED-FIXED_CONSTANT_POOL.agc", "copied": true}, {"file": "runtime/luminary/ALARM_AND_ABORT.agc", "copied": true}, {"file": "runtime/luminary/DAPIDLER_PROGRAM.agc", "copied": true}, {"file": "runtime/pinball/pinball.agc", "copied": false}, {"file": "runtime/adapted/t5disp.agc", "copied": false}, {"file": "runtime/adapted/latch.agc", "copied": false}, {"file": "runtime/luminary/INTERPRETER.agc", "copied": true}], "dispatch": {"cost": "146 + 60 × jobs + 67 × interpreting", "mct": 266}, "runtime": [{"call": "EXIT", "name": "$runtime::exit", "effect": "repeatable", "cost": null, "leave": null}, {"call": "AGREE", "name": "$runtime::agree", "effect": "repeatable", "cost": {"cost": "20", "mct": 20}, "leave": null}, {"call": "LIMIT", "name": "$runtime::limit", "effect": "repeatable", "cost": {"cost": "13", "mct": 13}, "leave": null}, {"call": "SAVE", "name": "$runtime::save", "effect": "repeatable", "cost": {"cost": "54", "mct": 54}, "leave": null}, {"call": "SWRETURN", "name": "$runtime::save_return", "effect": "repeatable", "cost": {"cost": "42", "mct": 42}, "leave": null}, {"call": "OWNWORD", "name": "$runtime::own_word", "effect": "repeatable", "cost": {"cost": "21", "mct": 21}, "leave": {"cost": "29", "mct": 29}}, {"call": "CHANG1", "name": "$runtime::yield", "effect": "repeatable", "cost": {"cost": "72 + 52 × interpreting", "mct": 72}, "leave": null}, {"call": "ENDOFJOB", "name": "$runtime::end_job", "effect": "repeatable", "cost": {"cost": "83", "mct": 83}, "leave": null}, {"call": "PINJKEY", "name": "$runtime::dsky_work", "effect": "repeatable", "cost": {"cost": "700", "mct": 700}, "leave": {"cost": "150", "mct": 150}}, {"call": "PINSHOW", "name": "$runtime::dsky_show", "effect": "repeatable", "cost": {"cost": "2800", "mct": 2800}, "leave": null}, {"call": "PINNOSHW", "name": "$runtime::dsky_refuse", "effect": "repeatable", "cost": {"cost": "800", "mct": 800}, "leave": null}, {"call": "PINSTD", "name": "$runtime::dsky_standard", "effect": "repeatable", "cost": {"cost": "164", "mct": 164}, "leave": null}, {"call": "OPERERR", "name": "$runtime::oper_err", "effect": "repeatable", "cost": {"cost": "90", "mct": 90}, "leave": null}, {"call": "CHKFAIL", "name": "$runtime::check_failed", "effect": "repeatable", "cost": {"cost": "60", "mct": 60}, "leave": null}], "asm": [{"file": "<stdlib>/tests.moon", "line": 3, "column": 5, "body": "$tests::exit_with", "instructions": ["CAE value", "XCH ASSRTVAL", "TC EXIT"], "effect": "repeatable"}, {"file": "<stdlib>/dsky.moon", "line": 65, "column": 5, "body": "$dsky::standard", "instructions": ["CA number", "TS PINARG", "CA found", "TC PINSTD", "TS found"], "effect": "repeatable"}, {"file": "<stdlib>/dsky.moon", "line": 76, "column": 5, "body": "$dsky::oper_err", "instructions": ["CA zero", "TC OPERERR"], "effect": "repeatable"}, {"file": "<stdlib>/pinball.moon", "line": 18, "column": 5, "body": "$pinball::next", "instructions": ["CA key", "TC PINJKEY", "TS key", "CA PINARG", "TS number"], "effect": "repeatable"}, {"file": "<stdlib>/pinball.moon", "line": 31, "column": 9, "body": "$pinball::show", "instructions": ["CA zero", "TC PINSHOW"], "effect": "repeatable"}, {"file": "<stdlib>/pinball.moon", "line": 34, "column": 9, "body": "$pinball::show", "instructions": ["CA zero", "TC PINNOSHW"], "effect": "repeatable"}], "fits": 2}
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
        Erasable: 40 of 584 words, 72 before overlay (−44%): 18 in workspaces, 21 for the scheduler, 0 for vars and their working copies, 1 for tests
          MAIN: 22 words: 13 in workspaces (states 2 of 2, subs 11 of 17), 9 for the scheduler, 0 for working copies
          DSKY: 17 words: 8 in workspaces (states 5 of 9, subs 7 of 22), 9 for the scheduler, 0 for working copies
        Fixed: 420 of 27789 words of code, in 1 bank (05 420); 22 in bank 03 for the tables (111 left), 43 in bank 02 (20 left)
          bank 05: 420 of 1023: the fresh start 1, MAIN 159 (2 states, 3 subs), DSKY 246 (4 states, 7 subs), constants 7, CADRs 7
        Timing (MCT; 1 MCT = 11.72 µs):
          job MAIN
            state main, dispatched               465 mct (5.45 ms)  dispatch 266 + 62 + AGREE 20 + 21 + LIMIT 13 + 83
            state MAIN.start, dispatched         421 mct (4.93 ms)  dispatch 266 + 3 + OWNWORD 21 + 2 + SAVE 54 + 4 + SWRETURN 42 + OWNWORD 29
          job DSKY
            state DSKY.start, dispatched        1189 mct (13.9 ms)  dispatch 266 + 16 + PINJKEY 700 + 48 + OWNWORD 21 + 2 + SAVE 54 + 11 + SWRETURN 42 + OWNWORD 29
            state DSKY.show, dispatched         3462 mct (40.6 ms)  dispatch 266 + 20 + PINSTD 164 + 53 + PINSHOW 2800 + 7 + OWNWORD 21 + 2 + SAVE 54 + 4 + SWRETURN 42 + OWNWORD 29
            state DSKY.answer, dispatched        562 mct (6.59 ms)  dispatch 266 + 47 + OPERERR 90 + 7 + OWNWORD 21 + 2 + SAVE 54 + 4 + SWRETURN 42 + OWNWORD 29
            state change_program, dispatched     456 mct (5.34 ms)  dispatch 266 + 12 + OPERERR 90 + 5 + ENDOFJOB 83
          sub time_to_ground                     113 mct (1.32 ms)  48 + AGREE 20 + 21 + LIMIT 13 + 11
          sub classify                            35 mct (0.410 ms)  35
          sub $tests::exit_with                    8 mct (0.094 ms)  8
          sub $dsky::standard                    198 mct (2.32 ms)  13 + PINSTD 164 + 21
          sub $dsky::oper_err                    104 mct (1.22 ms)  9 + OPERERR 90 + 5
          sub $pinball::next                     739 mct (8.66 ms)  13 + PINJKEY 700 + 26
          sub $pinball::show                    2820 mct (33.0 ms)  14 + PINSHOW 2800 + 6
          sub noun                               215 mct (2.52 ms)  17 + PINSTD 164 + 34
          sub load                                12 mct (0.141 ms)  12
          sub verb                                12 mct (0.141 ms)  12
          longest inhibited                      160 mct (1.88 ms), in DSKY.start  1 + OWNWORD 21 + 2 + SAVE 54 + 11 + SWRETURN 42 + OWNWORD 29
          inhibited, the longest in each:
            in MAIN.start     153 mct (1.79 ms), 27.1 ms under the rupt lock
            in DSKY.start     160 mct (1.88 ms), 27.0 ms under the rupt lock
            in DSKY.show      153 mct (1.79 ms), 27.1 ms under the rupt lock
            in DSKY.answer    157 mct (1.84 ms), 27.0 ms under the rupt lock
        Load (worst case, of the CPU):
          P00: 23.1% of its load_limit 100%
            MAIN        job    614 mct a start                                                                             0.0%
            DSKY        job    1296 mct a key each 100 cs (8 at 20 cs) or lights each 500 cs, 4492 a round each 96 cs      9.1%
            interrupts         T4RUPT, T5RUPT, DOWNRUPT, counters                                                         14.0%
            at interrupt level: 14.0%, busy period 799 mct
          responses: blocking 266 mct
            MAIN  start      11679 mct
          rupt lock: longest stretch 266 mct of 2464, longest interrupt 263 mct of 11861
          night watchman: longest run 4418 mct of 54527 (DSKY)
          latency: T5RUPT 396 mct, T3RUPT 450 mct of 10240, T4RUPT 625 mct of 10240, DOWNRUPT 892 mct
        Trusted (semantics 12.5):
          from Luminary 099: 8 files copied (TAGS_FOR_RELATIVE_SETLOC_AND_BLANK_BANK_CARDS, INTERRUPT_LEAD_INS, T4RUPT_PROGRAM, INTER-BANK_COMMUNICATION, FIXED-FIXED_CONSTANT_POOL, ALARM_AND_ABORT, DAPIDLER_PROGRAM, INTERPRETER), 3 adapted (pinball, t5disp, latch)
          runtime calls, each repeatable, in mct: dispatch 146 + 60 × jobs + 67 × interpreting = 266 · EXIT, leaves · AGREE 20 · LIMIT 13 · SAVE 54 · SWRETURN 42 · OWNWORD 21, leaves 29 · CHANG1 72 + 52 × interpreting = 72 · ENDOFJOB 83 · PINJKEY 700, leaves 150 · PINSHOW 2800 · PINNOSHW 800 · PINSTD 164 · OPERERR 90
          @asm: 6 blocks
            <stdlib>/tests.moon:3:5 in $tests::exit_with: CAE value, XCH ASSRTVAL, TC EXIT; repeatable
            <stdlib>/dsky.moon:65:5 in $dsky::standard: CA number, TS PINARG, CA found, TC PINSTD, TS found; repeatable
            <stdlib>/dsky.moon:76:5 in $dsky::oper_err: CA zero, TC OPERERR; repeatable
            <stdlib>/pinball.moon:18:5 in $pinball::next: CA key, TC PINJKEY, TS key, CA PINARG, TS number; repeatable
            <stdlib>/pinball.moon:31:9 in $pinball::show: CA zero, TC PINSHOW; repeatable
            <stdlib>/pinball.moon:34:9 in $pinball::show: CA zero, TC PINNOSHW; repeatable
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
            goto wait(for: 10cs) then goto count(n: n - 1, m: m - 1);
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
    assert_eq!(call("SAVE").expect("main's done saves")["cost"]["mct"].as_u64(), Some(54));
    assert!(call("SLEEPJOB").is_none(), "nothing waits");
    assert_eq!(trusted["dispatch"]["mct"].as_u64(), Some(266));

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
                goto wait(for: 10cs) then goto $program::select(next: P64);
            }
        }

        job B (priority: 12) {
            state start () {
                goto hold(t: 2);
            }

            state hold (t: int) {
                goto wait(for: 10cs) then goto hold(t: t);
            }
        }

        job C (priority: 12) {
            state start () {
                goto hold(t: 3);
            }

            state hold (t: int) {
                goto wait(for: 10cs) then goto hold(t: t);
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

/// Each task's run and each instance's longest inhibited stretch show how far under their
/// Rupt Lock bounds they are (139 ms and 2464 mct), in the text and in the JSON.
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
            "in DSKY.start",
            "in DSKY.show",
            "in DSKY.answer"
        ]
    );
    let longest = timing.longest_inhibited.as_ref().expect("a stretch ends");
    assert!(
        timing
            .inhibited
            .iter()
            .any(|s| s.what == longest.what && s.wcet == longest.wcet)
    );
    // In the JSON, as a tool reads it: 631 mct is 131 ms under the 139 ms a task can run, 11861 mct; a stretch is held to 2464.
    let json = json::parse(&report.json()).expect("the report's JSON");
    let timing = &json["timing"];
    let sample = timing["tasks"].iter().find(|t| t["what"].as_str() == Some("task SAMPLE"));
    let sample = sample.expect("SAMPLE's run");
    assert_eq!(
        (sample["wcet"].as_u64(), sample["rupt_lock_margin"].as_u64()),
        (Some(631), Some(11230))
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
    assert_eq!(stretches[..2], [("in main", 1982, 482), ("in check", 470, 1994)]);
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

/// A pad var's words are the ground's, so range analysis takes nothing from its writer's stores:
/// a read of one is its type's full range, and `k + k` keeps its check though MAIN stores only 1.
/// The report lists each number with its address, first at `END-UE`, in declaration order.
#[test]
fn lists_each_pad_number_and_takes_its_range_from_its_type() {
    const PAD: &str = indoc! {"
        type Nav = { position: vec<dp<B24, m>>, at: time };
        pad var nav: Nav;
        pad var k: int;

        state main () {
            k = 1;
            let y = k + k;
            $tests::set_raw(slot: 0, value: y);
            $tests::set_raw(slot: 1, value: saturate((nav.at / 100) as int));
            done;
        }
    "};
    let mut sources = SourceMap::new();
    let entry = sources.add("main.moon", PAD);
    let c = compile(sources, entry, Options::default());
    assert!(!c.has_errors(), "{}", c.render_diagnostics());
    let report = c.report().expect("the analyses ran");
    let kept: Vec<&str> = report.checks.iter().map(|c| c.source.as_str()).collect();
    assert!(kept.contains(&"k + k"), "{kept:?}");
    let pad: Vec<String> = report
        .pad
        .iter()
        .map(|p| {
            let (name, ty, unit, writers) = (&p.name, &p.ty, &p.unit, p.writers.join(","));
            format!("{name} {:o} {} {ty} B{} {unit:?} [{writers}]", p.address, p.words, p.scale)
        })
        .collect();
    assert_eq!(
        pad,
        [
            "nav.position[0] 270 2 dp<B24, m> B24 \"m\" []",
            "nav.position[1] 272 2 dp<B24, m> B24 \"m\" []",
            "nav.position[2] 274 2 dp<B24, m> B24 \"m\" []",
            "nav.at 276 2 dp<B28, cs> B28 \"cs\" []",
            "k 300 1 int B14 \"\" [MAIN]",
        ]
    );
    assert_eq!(
        c.pad_addresses(),
        [("GV0001".to_string(), 0o270), ("GV0002".to_string(), 0o300)]
    );
    let text = report.text();
    let section = &text[text.find("Pad load").expect("a Pad load section")..];
    assert_eq!(
        section.lines().take(3).collect::<Vec<_>>(),
        [
            "Pad load: 9 words, unswitched; PROGINIT, fresh starts and restarts leave them",
            "  nav.position[0]  E0,1670 (EMEM 0270)  2 words  dp<B24, m>   read only",
            "  nav.position[1]  E0,1672 (EMEM 0272)  2 words  dp<B24, m>   read only",
        ]
    );
    json::parse(&report.json()).expect("the report's JSON parses");
    assert!(report.json().contains(
        r#"{"name": "k", "address": 192, "ebank": 0, "offset": 192, "words": 1, "type": "int", "scale": 14, "unit": "", "writers": ["MAIN"], "copy": "#
    ));
}

/// A pad load's words are what the value would be as the var's first value, at the pad var's
/// addresses. A pad var with no load, a load of no pad var and a value that isn't one are errors
/// that say which.
#[test]
fn a_pad_load_is_the_words_of_each_value_at_its_address() {
    const PAD: &str = indoc! {"
        type Site = { at: vec<dp<B24, m>>, time: time };
        pad var site: Site;
        pad var k: int;

        state main () {
            $tests::set_raw(slot: 0, value: k);
            done;
        }
    "};
    let mut sources = SourceMap::new();
    let entry = sources.add("main.moon", PAD);
    let c = compile(sources, entry, Options::default());
    assert!(!c.has_errors(), "{}", c.render_diagnostics());
    let load = |lines: &[(&str, &str)]| {
        let lines: Vec<(String, String)> = lines.iter().map(|&(n, v)| (n.to_string(), v.to_string())).collect();
        c.pad_load(&lines)
    };
    let site = ("site", "Site { at: [-1.5m, 1024.0m, 0.0m], time: 100cs }");
    // -1.5m at B24 is -24 sixteenths of a metre, all in the low word: the high one is −0.
    assert_eq!(
        load(&[site, ("k", "-2")]),
        Ok(vec![
            (0o270, 0o77777),
            (0o271, 0o77747),
            (0o272, 0o00001),
            (0o273, 0o00000),
            (0o274, 0),
            (0o275, 0),
            (0o276, 0),
            (0o277, 0o144),
            (0o300, 0o77775),
        ])
    );
    assert_eq!(
        load(&[site]),
        Err("pad var `k` isn't loaded: it needs a `// pad: k = …` line".into())
    );
    assert_eq!(
        load(&[site, ("k", "1"), ("K", "1")]),
        Err("`pad: K = …` loads no pad var of the program".into())
    );
    let wrong = load(&[site, ("k", "1.5")]).unwrap_err();
    assert!(wrong.starts_with("the pad values don't compile as first values:"), "{wrong}");
    assert!(wrong.contains("main.moon:3:"), "{wrong}");
}
