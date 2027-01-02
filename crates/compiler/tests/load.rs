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
    // loop yields, but only to a higher job. HI also waits for a DSKY round, about 6 cs, and the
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
            state start () { goto wait(for: 50cs) then goto start(); }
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

/// The report's load lines for `root` (one a program it's in), as `name kind what… share`.
fn load_lines(c: &Compilation, root: &str) -> Vec<String> {
    let text = c.report().expect("a report").text();
    text.lines()
        .skip_while(|l| !l.starts_with("Load"))
        .take_while(|l| !l.starts_with("  responses:"))
        .filter(|l| l.split_whitespace().next() == Some(root))
        .map(|l| l.split_whitespace().collect::<Vec<_>>().join(" "))
        .collect()
}

#[test]
fn the_dsky_job_is_charged_a_key_each_gap_and_a_round_each_slot() {
    // No job asks the DSKY anything: its keys at the key bucket's rate and the lights test's end
    // are items, the monitor's and the keys' answers one round each display slot.
    let c = compiled("state main () { done; }\n");
    assert_eq!(findings(&c), Vec::<String>::new());
    let lines = load_lines(&c, "DSKY");
    assert_eq!(lines.len(), 1, "{lines:?}");
    let line = &lines[0];
    assert!(line.starts_with("DSKY job "), "{line}");
    assert!(
        line.contains(" mct a key each 100 cs (8 at 20 cs) or lights each 500 cs, "),
        "{line}"
    );
    assert!(line.contains(" a round each 96 cs "), "{line}");
    assert!(!line.contains("trusted"), "{line}");
}

#[test]
fn a_job_s_displays_are_more_dsky_rounds() {
    // SHOW's display every 50 cs is one more round each.
    let c = compiled(indoc! {"
        state main () { $core::start(SHOW); done; }
        job SHOW (priority: 10) {
            state start () {
                $dsky::display(verb: 6, noun: 36);
                goto wait(for: 50cs) then goto start();
            }
        }
    "});
    assert_eq!(findings(&c), Vec::<String>::new());
    let lines = load_lines(&c, "DSKY");
    assert_eq!(lines.len(), 1, "{lines:?}");
    assert!(
        lines[0].contains(" a round each 96 cs, a round asked each 50 cs "),
        "{}",
        lines[0]
    );
}

#[test]
fn a_select_is_one_more_dsky_item() {
    // Each of PICK's selects, one each 16 cs, is an item: the PROG it shows.
    let c = compiled(indoc! {"
        state main () { $core::arm(PICK, at: $clock::now() + 1cs); done; }
        task PICK (every: 16cs) {
            sub run () { $core::select(P1); }
        }
        job SHOW (priority: 10) {
            state start () { $core::disarm(PICK); done; }
        }
        program P1 (number: 1) { SHOW }
    "});
    assert_eq!(findings(&c), Vec::<String>::new());
    let lines = load_lines(&c, "DSKY");
    assert_eq!(lines.len(), 2, "{lines:?}");
    for line in &lines {
        assert!(line.contains(" lights each 500 cs, a select each 16 cs, "), "{line}");
    }
}

#[test]
fn a_v37_that_selects_is_one_select_each_30_s() {
    // change_program selects P1: the crew's V37 is an item, and a walk, at most once each 30 s
    // (pinball's gap, which every select starts), not once each key.
    let c = compiled(indoc! {"
        sub noun(number: $dsky::NounNumber) -> bool { return $dsky::standard(number: number); }
        sub load(number: $dsky::NounNumber) -> bool { return false; }
        sub verb(number: $dsky::VerbNumber) -> bool { return false; }
        state change_program (number: $dsky::ProgramNumber) {
            if number == 1 { goto $program::select(next: P1); }
            $dsky::oper_err();
            done;
        }
        job HI (priority: 20) {
            state start () { goto wait(for: 50cs) then goto start(); }
        }
        program P1 (number: 1) { HI }
        state main () { goto $program::select(next: P1); }
    "});
    assert_eq!(findings(&c), Vec::<String>::new());
    let lines = load_lines(&c, "DSKY");
    assert_eq!(lines.len(), 2, "{lines:?}");
    for line in &lines {
        assert!(line.contains(" lights each 500 cs, V37 each 3000 cs, "), "{line}");
        assert!(!line.contains("a select each"), "{line}");
    }
}

#[test]
fn a_select_that_stops_its_job_is_once_a_start() {
    // WATCH's select of P2, on its cycle, stops WATCH: it selects at most once each time it
    // starts, and only MAIN's select starts it, so its loop every 20 cs adds no select.
    let c = compiled(indoc! {"
        job WATCH (priority: 20) {
            state start () {
                if $clock::now() > 0cs { $core::select(P2); }
                goto wait(for: 20cs) then goto start();
            }
        }
        job IDLE (priority: 10) {
            state start () { done; }
        }
        program P1 (number: 1) { WATCH }
        program P2 (number: 2) { IDLE }
        state main () { goto $program::select(next: P1); }
    "});
    assert_eq!(findings(&c), Vec::<String>::new());
    let lines = load_lines(&c, "DSKY");
    assert_eq!(lines.len(), 3, "{lines:?}");
    for line in &lines {
        assert!(!line.contains("a select each"), "{line}");
    }
}

#[test]
fn a_crew_answer_wakes_a_job_at_most_once_a_key_gap() {
    // ASK flashes and sleeps for the crew's answer round a cycle with no other wait: the sleep's
    // declared gap (20 cs, the crew's least between two keys) bounds its wakes, so it needs no
    // `period:`.
    let c = compiled(indoc! {"
        state main () { $core::start(ASK); done; }
        job ASK (priority: 10) {
            state start () {
                goto $dsky::flash(verb: 37, noun: 0) then {
                    proceeded => { goto start(); },
                    terminated => { goto start(); },
                    entered(r1, r2, r3) => { goto start(); },
                }
            }
        }
    "});
    assert_eq!(findings(&c), Vec::<String>::new());
    let lines = load_lines(&c, "ASK");
    assert!(!lines.is_empty(), "{lines:?}");
    for line in &lines {
        assert!(line.contains(" mct a wake, every 20 cs "), "{line}");
    }
}

/// HI sleeps once a pass, in `sleep`, through `next` and `pass`; LO is below it.
fn looping_program(sleep: &str, period: &str) -> String {
    format!(
        indoc! {"
        state main () {{ $core::start(HI); $core::start(LO); done; }}
        job HI (priority: 20{}) {{
            state start () {{ goto next(due: $clock::now() + 200cs); }}
        }}
        state next (due: time) {{
            goto {} then goto pass(due: due);
        }}
        state pass (due: time) {{
            for i in 1..300 {{ $tests::set_raw(slot: 0, value: i); }}
            goto next(due: due + 200cs);
        }}
        job LO (priority: 2) {{
            state start () {{
                for i in 1..300 {{ $tests::set_raw(slot: 1, value: i); }}
                done;
            }}
        }}
    "},
        period, sleep
    )
}

/// The mct a report line gives after `word`.
fn mct_after(line: &str, word: &str) -> u64 {
    let words: Vec<&str> = line.split_whitespace().collect();
    let at = words.iter().position(|w| *w == word).expect(word);
    words[at + 1].parse().expect("mct")
}

#[test]
fn a_sleep_on_a_cycle_is_counted_once() {
    // HI's one sleep, on its cycle, wakes it once a start and once each 200 cs: a `wait_until`
    // counts no more than that, once where `next` goes into it and not again for its own code.
    // It may wake once more than a `wait` for 200 cs, whose wakes are 200 cs apart from the start.
    let until = compiled(&looping_program("wait_until(time: due)", ", period: 200cs"));
    let wait = compiled(&looping_program("wait(for: 200cs)", ""));
    assert_eq!(findings(&until), Vec::<String>::new());
    assert_eq!(findings(&wait), Vec::<String>::new());
    let lo = |c: &Compilation| {
        let line = responses(c)
            .into_iter()
            .find(|l| l.starts_with("LO start "))
            .expect("LO's start");
        mct_after(&line, "start")
    };
    let hi_wake = {
        let line = load_lines(&until, "HI").pop().expect("HI's load");
        let words: Vec<&str> = line.split_whitespace().collect();
        let at = words.iter().position(|w| *w == "wake,").expect("a wake");
        words[at - 3].parse::<u64>().expect("mct")
    };
    let (until, wait) = (lo(&until), lo(&wait));
    assert!(
        wait <= until && until - wait < 2 * hi_wake,
        "LO within {until} mct, with a wait {wait}, HI's wake {hi_wake}"
    );
}

/// A V37 selects P1 or P2, and P1's GUARD, which the V37 starts, selects P2 once a start with
/// `guard`. NAV is in both, so its starts are the V37's alone: GUARD's select comes while NAV
/// runs, and starts nothing of NAV's, unless NAV can end, as `nav` in its loop may make it.
fn beside_program(guard: &str, nav: &str) -> String {
    format!(
        "sub noun(number: $dsky::NounNumber) -> bool {{ return $dsky::standard(number: number); }}
sub load(number: $dsky::NounNumber) -> bool {{ return false; }}
sub verb(number: $dsky::VerbNumber) -> bool {{ return false; }}
state change_program (number: $dsky::ProgramNumber) {{
    if number == 1 {{ goto $program::select(next: P1); }}
    if number == 2 {{ goto $program::select(next: P2); }}
    $dsky::oper_err();
    done;
}}
job NAV (priority: 20) {{
    state start () {{
        for i in 1..400 {{ $tests::set_raw(slot: 0, value: i); }}
        goto pass();
    }}
}}
state pass () {{
    if $clock::now() > 9000cs {{ {nav} }}
    goto wait(for: 200cs) then goto pass();
}}
job GUARD (priority: 21) {{
    state start () {{
        if $clock::now() > 0cs {{ {guard} }}
        goto wait(for: 100cs) then goto start();
    }}
}}
job OTHER (priority: 22) {{
    state start () {{ goto wait(for: 100cs) then goto start(); }}
}}
program P1 (number: 1) {{ NAV, GUARD }}
program P2 (number: 2) {{ NAV, OTHER }}
state main () {{ goto $program::select(next: P1); }}
"
    )
}

#[test]
fn a_select_never_starts_a_job_that_runs_beside_the_selector() {
    let nav = |guard: &str, nav: &str| {
        let c = compiled(&beside_program(guard, nav));
        assert_eq!(findings(&c), Vec::<String>::new());
        load_lines(&c, "NAV")
    };
    let (select, watch) = ("$core::select(P2);", "$tests::set_raw(slot: 1, value: 1);");
    let idle = "$tests::set_raw(slot: 2, value: 1);";
    assert_eq!(nav(select, idle), nav(watch, idle));
    // A NAV that can end, or that GUARD can stop, may be started again by GUARD's select.
    assert_ne!(nav(select, "done;"), nav(watch, "done;"));
    let stop = "$core::stop(NAV); $core::select(P2);";
    assert_ne!(nav(stop, idle), nav("$core::stop(NAV);", idle));
}
