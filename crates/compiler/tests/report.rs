//! The build report: what it lists for one program that has each kind of check, read from the
//! struct, then one snapshot of each rendering. When the wording changes on purpose, update the
//! expected text here.

use compiler::{
    Options,
    alarm::Check,
    analysis::ranges::Doubt,
    compile,
    hir::Guard,
    report::{Fails, Location, Report},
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
        Erasable: 45 of 595 words, 53 before overlay (−15%): 14 in workspaces, 12 for the scheduler, 0 for vars and their working copies, 19 for tests
          MAIN: 23 words: 14 in workspaces (states 1 of 1, subs 13 of 21), 9 for the scheduler, 0 for working copies
        Fixed: 167 of 28300 words of code, in 1 bank (05 167); 12 in bank 03 for the tables, 38 in bank 02
          bank 05: 167 of 1023: the fresh start 1, MAIN 162 (2 states, 2 subs), constants 3, CADRs 1
        Timing (MCT; 1 MCT = 11.72 µs):
          job MAIN
            state main, dispatched           475 mct (5.57 ms)  dispatch 196 + 52 + AGREE 20 + 25 + AGREE 20 + 15 + LIMIT 13 + 59 + LIMIT 13 + 2 + CHKFAIL 60
            state MAIN.start, dispatched     331 mct (3.88 ms)  dispatch 196 + 1 + OWNWORD 21 + 2 + SAVE 47 + 4 + SWRETURN 37 + OWNWORD 21 + 2
          sub f                              868 mct (10.2 ms)  13 + LIMIT 13 + 2 + CHKFAIL 60 + 25 + AGREE 20 + 16 + LIMIT 13 + 2 + CHKFAIL 60 + 7 + LIMIT 13 + 14 + CHKFAIL 60 + 12 + CHKFAIL 60 + 4 + CHKFAIL 60 + 6 + LIMIT 13 + 2 + CHKFAIL 60 + 6 + LIMIT 13 + 2 + CHKFAIL 60 + 6 + LIMIT 13 + 2 + CHKFAIL 60 + 6 + LIMIT 13 + 2 + CHKFAIL 60 + 6 + LIMIT 13 + 2 + CHKFAIL 60 + 9
          sub $tests::exit_with                8 mct (0.094 ms)  8
          longest inhibited                  330 mct (3.87 ms), in MAIN.start  1 + OWNWORD 21 + 2 + SAVE 47 + 4 + SWRETURN 37 + OWNWORD 22 + dispatch 196
          inhibited, the longest in each:
            in MAIN.start    330 mct (3.87 ms), 136 ms under the rupt lock
          trusted:
            runtime: dispatch 136 + 60 × jobs + 67 × interpreting = 196 · AGREE 20 · LIMIT 13 · SAVE 47 · SWRETURN 37 · OWNWORD 21, leaves 22 · ENDOFJOB 76 · CHKFAIL 60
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
          "erasable": {"workspaces": 14, "before_overlay": 22, "scheduler": 12, "vars": 0, "tests": 19, "available": 595, "switched": [], "by_root": [{"root": "MAIN", "ebank": null, "workspaces": 14, "states": {"words": 1, "before_overlay": 1}, "subs": {"words": 13, "before_overlay": 21}, "scheduler": 9, "copies": 0}], "by_program": []},
          "fixed": {"banks": [{"bank": "05", "words": 167, "room": 1023, "parts": [{"part": "the fresh start", "words": 1, "states": 0, "subs": 0}, {"part": "MAIN", "words": 162, "states": 2, "subs": 2}], "constants": 3, "cadrs": 1, "far_pairs": 0}], "far_calls": 0, "far_gotos": 0, "tables": 12, "bank02": 38, "available": 28300},
          "interpreter": {"regions": 0, "deepest": 0, "limit": 34, "at": null},
          "timing": {"jobs": [{"job": "MAIN", "segments": [{"what": "state main, dispatched", "wcet": 475, "worst": "dispatch 196 + 52 + AGREE 20 + 25 + AGREE 20 + 15 + LIMIT 13 + 59 + LIMIT 13 + 2 + CHKFAIL 60"}, {"what": "state MAIN.start, dispatched", "wcet": 331, "worst": "dispatch 196 + 1 + OWNWORD 21 + 2 + SAVE 47 + 4 + SWRETURN 37 + OWNWORD 21 + 2"}]}], "tasks": [], "subs": [{"what": "sub f", "wcet": 868, "worst": "13 + LIMIT 13 + 2 + CHKFAIL 60 + 25 + AGREE 20 + 16 + LIMIT 13 + 2 + CHKFAIL 60 + 7 + LIMIT 13 + 14 + CHKFAIL 60 + 12 + CHKFAIL 60 + 4 + CHKFAIL 60 + 6 + LIMIT 13 + 2 + CHKFAIL 60 + 6 + LIMIT 13 + 2 + CHKFAIL 60 + 6 + LIMIT 13 + 2 + CHKFAIL 60 + 6 + LIMIT 13 + 2 + CHKFAIL 60 + 6 + LIMIT 13 + 2 + CHKFAIL 60 + 9"}, {"what": "sub $tests::exit_with", "wcet": 8, "worst": "8"}], "longest_inhibited": {"what": "in MAIN.start", "wcet": 330, "worst": "1 + OWNWORD 21 + 2 + SAVE 47 + 4 + SWRETURN 37 + OWNWORD 22 + dispatch 196"}, "inhibited": [{"what": "in MAIN.start", "wcet": 330, "worst": "1 + OWNWORD 21 + 2 + SAVE 47 + 4 + SWRETURN 37 + OWNWORD 22 + dispatch 196", "rupt_lock_margin": 11616}], "over_rupt_lock": [], "never_released": [], "dispatch": {"cost": "136 + 60 × jobs + 67 × interpreting", "mct": 196}, "runtime": [{"call": "AGREE", "cost": "20", "mct": 20, "leave": null}, {"call": "LIMIT", "cost": "13", "mct": 13, "leave": null}, {"call": "SAVE", "cost": "47", "mct": 47, "leave": null}, {"call": "SWRETURN", "cost": "37", "mct": 37, "leave": null}, {"call": "OWNWORD", "cost": "21", "mct": 21, "leave": {"cost": "22", "mct": 22}}, {"call": "ENDOFJOB", "cost": "76", "mct": 76, "leave": null}, {"call": "CHKFAIL", "cost": "60", "mct": 60, "leave": null}], "fits": 2}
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
        Erasable: 44 of 595 words, 50 before overlay (−12%): 13 in workspaces, 12 for the scheduler, 0 for vars and their working copies, 19 for tests
          MAIN: 22 words: 13 in workspaces (states 2 of 2, subs 11 of 17), 9 for the scheduler, 0 for working copies
        Fixed: 162 of 28300 words of code, in 1 bank (05 162); 12 in bank 03 for the tables, 38 in bank 02
          bank 05: 162 of 1023: the fresh start 1, MAIN 155 (2 states, 3 subs), constants 5, CADRs 1
        Timing (MCT; 1 MCT = 11.72 µs):
          job MAIN
            state main, dispatched           393 mct (4.61 ms)  dispatch 196 + 60 + AGREE 20 + 21 + LIMIT 13 + 83
            state MAIN.start, dispatched     331 mct (3.88 ms)  dispatch 196 + 1 + OWNWORD 21 + 2 + SAVE 47 + 4 + SWRETURN 37 + OWNWORD 21 + 2
          sub time_to_ground                 113 mct (1.32 ms)  48 + AGREE 20 + 21 + LIMIT 13 + 11
          sub classify                        35 mct (0.410 ms)  35
          sub $tests::exit_with                8 mct (0.094 ms)  8
          longest inhibited                  330 mct (3.87 ms), in MAIN.start  1 + OWNWORD 21 + 2 + SAVE 47 + 4 + SWRETURN 37 + OWNWORD 22 + dispatch 196
          inhibited, the longest in each:
            in MAIN.start    330 mct (3.87 ms), 136 ms under the rupt lock
          trusted:
            runtime: dispatch 136 + 60 × jobs + 67 × interpreting = 196 · AGREE 20 · LIMIT 13 · SAVE 47 · SWRETURN 37 · OWNWORD 21, leaves 22 · ENDOFJOB 76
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
    assert!(
        report.text().contains(
            "Loops without a yield: 1; no job of lower priority runs while one does\n  main.moon:8:9 in FIRE.start (FIRE)\n"
        ),
        "{}",
        report.text()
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
    let text = report.text();
    let programs: Vec<&str> = text.lines().filter(|l| l.starts_with("  program")).collect();
    assert_eq!(
        programs,
        [
            "  program P63 (A, B): 16 words in workspaces, 17 before overlay (−6%), 7 of them shared with other programs' jobs",
            "  program P64 (C): 8 words in workspaces, 8 before overlay (−0%), 7 of them shared with other programs' jobs",
        ],
        "{text}"
    );
    let json = report.json();
    assert!(
        json.contains(
            r#""by_program": [{"program": "P63", "jobs": ["A", "B"], "workspaces": 16, "before_overlay": 17, "shared": 7}, {"program": "P64", "jobs": ["C"], "workspaces": 8, "before_overlay": 8, "shared": 7}]"#
        ),
        "{json}"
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
        ["in main", "in check", "in MAIN.start", "in wait", "in main.then.elapsed"]
    );
    let longest = timing.longest_inhibited.as_ref().expect("a stretch ends");
    assert!(
        timing
            .inhibited
            .iter()
            .any(|s| s.what == longest.what && s.wcet == longest.wcet)
    );
    let text = report.text();
    assert!(
        text.contains("  task SAMPLE                              1092 mct (12.8 ms), 127 ms under the rupt lock  12 + "),
        "{text}"
    );
    assert!(
        text.contains("    in check               2067 mct (24.2 ms), 116 ms under the rupt lock\n"),
        "{text}"
    );
    let json = report.json();
    assert!(json.contains(r#""what": "task SAMPLE", "wcet": 1092, "#), "{json}");
    assert!(json.contains(r#""rupt_lock_margin": 10854}"#), "{json}");
    assert!(json.contains(r#""inhibited": [{"what": "in main", "wcet": 1785, "#), "{json}");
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
