//! The load check's findings, one program for each, and how the report shows them. The report
//! lists them as what would fail until the check's errors are turned on (load.md 17, commit 6).

use compiler::{Compilation, Options, compile};
use indoc::indoc;
use syntax::SourceMap;

fn compiled(text: &str) -> Compilation {
    let mut sources = SourceMap::new();
    let entry = sources.add("main.moon", text);
    let c = compile(sources, entry, Options::default());
    assert!(!c.has_errors(), "{}", c.render_diagnostics());
    c
}

/// Each finding, and that the report lists it.
fn findings(c: &Compilation) -> Vec<String> {
    let found: Vec<String> = c
        .load()
        .expect("checked")
        .findings
        .iter()
        .map(|d| format!("{}: {}", d.code.as_str(), d.message))
        .collect();
    let text = c.report().expect("a report").text();
    for f in &found {
        assert!(text.contains(&format!("would fail: {f}")), "{f} isn't in the report:\n{text}");
    }
    found
}

#[test]
fn a_cycle_through_an_untimed_sleep_needs_a_period() {
    let c = compiled(indoc! {"
        state main () { $core::start(UNTIL); done; }
        job UNTIL (priority: 10) {
            state start () { goto wait_until(time: $clock::now() + 3cs) then goto start(); }
        }
    "});
    assert_eq!(
        findings(&c),
        ["E1003: job UNTIL sleeps for a time the compiler can't bound, so it needs a `period:`"]
    );
}

#[test]
fn a_period_with_nothing_to_declare() {
    let c = compiled(indoc! {"
        state main () { $core::start(TIMED); done; }
        job TIMED (priority: 10, period: 40cs) {
            state start () { goto wait(for: 30cs) then goto start(); }
        }
    "});
    assert_eq!(
        findings(&c),
        ["E1004: job TIMED's `period:` declares nothing: the compiler times its every release"]
    );
}

#[test]
fn a_job_that_never_sleeps_above_another() {
    let c = compiled(indoc! {"
        state main () { $core::start(SPIN); $core::start(LOW); done; }
        job SPIN (priority: 10) {
            state start () { goto start(); }
        }
        job LOW (priority: 2) {
            state start () { goto start(); }
        }
    "});
    assert_eq!(findings(&c), ["E1005: job SPIN can go round its code without sleeping"]);
}

#[test]
fn an_overload_says_by_how_much() {
    // 1 cs is 853 mct: a task every 1 cs whose run is over 1 cs can't fit.
    let c = compiled(indoc! {"
        state main () { goto $program::select(next: P10); }
        program P10 (number: 10, load_limit: 50) { BUSY }
        task BUSY (every: 1cs) {
            sub run () {
                for i in 1..40 { $tests::set_raw(slot: 0, value: i); }
            }
        }
    "});
    let found = findings(&c);
    assert_eq!(found.len(), 2, "{found:?}");
    assert!(found[0].starts_with("E1006: program P10's load is "), "{found:?}");
    assert!(found[0].contains("over its load_limit of 50% by "), "{found:?}");
    assert!(found[1].starts_with("E1006: program P10's interrupts take "), "{found:?}");
}
