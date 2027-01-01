//! The load check's findings, one program for each: each is an error, and the report lists it.

use compiler::{Compilation, Options, compile};
use indoc::indoc;
use syntax::SourceMap;

fn compiled(text: &str) -> Compilation {
    let mut sources = SourceMap::new();
    let entry = sources.add("main.moon", text);
    compile(sources, entry, Options::default())
}

/// Each finding, and that it's an error, the only ones, and that the report lists it.
fn findings(c: &Compilation) -> Vec<String> {
    let found: Vec<String> = c
        .load()
        .expect("checked")
        .findings
        .iter()
        .map(|d| format!("{}: {}", d.code.as_str(), d.message))
        .collect();
    let errors: Vec<String> = c
        .diagnostics()
        .iter()
        .filter(|d| d.is_error())
        .map(|d| format!("{}: {}", d.code.as_str(), d.message))
        .collect();
    assert_eq!(errors, found, "{}", c.render_diagnostics());
    let text = c.report().expect("a report").text();
    for f in &found {
        assert!(text.contains(&format!("finding: {f}")), "{f} isn't in the report:\n{text}");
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
    // At 100% or more the interrupt-level busy period has no bound, nor the task's response: E1006
    // is the cause, so E1008 isn't reported too.
    assert!(
        responses(&c)
            .iter()
            .any(|l| l == "BUSY run no bound within every 1 cs TASKNEXT k=4"),
        "{:?}",
        responses(&c)
    );
}

/// The report's response lines, as `name release mct…`.
fn responses(c: &Compilation) -> Vec<String> {
    let text = c.report().expect("a report").text();
    text.lines()
        .skip_while(|l| !l.starts_with("  responses:"))
        .skip(1)
        .take_while(|l| l.starts_with("    "))
        .map(|l| l.split_whitespace().collect::<Vec<_>>().join(" "))
        .collect()
}

#[test]
fn a_deadline_a_higher_job_holds_up() {
    // Each activation of MID runs about 12 cs before it sleeps, and HI waits for all of it: MID's
    // loop yields, but only to a higher job. HI also waits for DSKY's run, about 8 cs, and the
    // interrupts. With MID's loop 1 round, HI is within 40 cs.
    let c = compiled(&deadline_program(500));
    let found = findings(&c);
    assert_eq!(found.len(), 2, "{found:?}");
    for (f, release) in found.iter().zip(["start", "wake"]) {
        assert!(
            f.starts_with(&format!("E1007: job HI's response to a {release} is ")),
            "{found:?}"
        );
        assert!(f.contains("over its deadline of 40 cs by "), "{found:?}");
    }
    assert_eq!(findings(&compiled(&deadline_program(1))), Vec::<String>::new());
}

fn deadline_program(rounds: u32) -> String {
    format!(
        "state main () {{ $core::start(HI); $core::start(MID); done; }}
job HI (priority: 20, deadline: 40cs) {{
    state start () {{ goto wait(for: 50cs) then goto start(); }}
}}
job MID (priority: 30) {{
    state start () {{
        for i in 1..{} {{ $tests::set_raw(slot: 0, value: i); }}
        goto wait(for: 100cs) then goto start();
    }}
}}
",
        rounds + 1
    )
}

#[test]
fn a_task_another_task_holds_up() {
    // Tasks run one at a time: SHORT, due every 4 cs, can wait for LONG's run of about 4 cs.
    let c = compiled(indoc! {"
        state main () { goto $program::select(next: P10); }
        program P10 (number: 10) { SHORT, LONG }
        task SHORT (every: 4cs) {
            sub run () { $tests::set_raw(slot: 0, value: 1); }
        }
        task LONG (every: 20cs) {
            sub run () {
                for i in 1..120 { $tests::set_raw(slot: 1, value: i); }
            }
        }
    "});
    let found = findings(&c);
    assert_eq!(found.len(), 1, "{found:?}");
    assert!(found[0].starts_with("E1008: task SHORT's response is "), "{found:?}");
    assert!(found[0].contains("over its every of 4 cs by "), "{found:?}");
}

#[test]
fn a_period_jobs_and_interrupts_hold_up() {
    let c = compiled(indoc! {"
        state main () { $core::start(UNTIL); $core::start(LO); done; }
        job UNTIL (priority: 20, period: 15cs) {
            state start () { goto wait_until(time: $clock::now() + 3cs) then goto start(); }
        }
        job LO (priority: 2) {
            state start () {
                for i in 1..1500 { $tests::set_raw(slot: 0, value: i); }
                goto wait(for: 100cs) then goto start();
            }
        }
    "});
    let found = findings(&c);
    assert_eq!(found.len(), 1, "{found:?}");
    assert!(found[0].starts_with("E1008: job UNTIL's response to a wake is "), "{found:?}");
    assert!(found[0].contains("over its period of 15 cs by "), "{found:?}");
}

#[test]
fn responses_within_their_limits() {
    let c = compiled(indoc! {"
        state main () { goto $program::select(next: P10); }
        program P10 (number: 10) { TICK, HI, LO }
        task TICK (every: 10cs) {
            sub run () { $tests::set_raw(slot: 0, value: 1); }
        }
        job HI (priority: 20, deadline: 50cs) {
            state start () { goto wait(for: 10cs) then goto start(); }
        }
        job LO (priority: 2) {
            state start () {
                for i in 1..10 { $tests::set_raw(slot: 1, value: i); }
                goto wait(for: 20cs) then goto start();
            }
        }
    "});
    assert_eq!(findings(&c), Vec::<String>::new());
    // Each line is `name release N mct`, then its limit: none is over.
    let lines: Vec<Vec<String>> = responses(&c)
        .iter()
        .map(|l| l.split(' ').map(str::to_string).collect())
        .collect();
    let shape: Vec<String> = lines
        .iter()
        .map(|w| format!("{} {} {}", w[0], w[1], w[3..].join(" ")))
        .collect();
    assert_eq!(
        shape,
        [
            "TICK run mct within every 10 cs TASKNEXT k=1",
            "MAIN start mct",
            "HI start mct within deadline 50 cs",
            "HI wake mct within deadline 50 cs",
            "LO start mct",
            "LO wake mct",
        ]
    );
}
