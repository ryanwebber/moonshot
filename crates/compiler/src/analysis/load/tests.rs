use syntax::SourceMap;

use crate::{Compilation, Options, analysis::load::RootKind, compile};

fn compiled(source: &str) -> Compilation {
    let mut sources = SourceMap::new();
    let entry = sources.add("main.moon", source);
    let c = compile(sources, entry, Options::default());
    assert!(!c.has_untimed_errors(), "{}", c.render_diagnostics());
    c
}

/// Each root's line, by name: its share, to a tenth of a percent.
fn shares(c: &Compilation) -> Vec<(String, RootKind, Option<String>)> {
    let load = c.load().expect("checked");
    load.roots
        .iter()
        .map(|r| (c.interner.get(r.name).to_string(), r.kind, r.share.map(super::percent)))
        .collect()
}

fn findings(c: &Compilation) -> Vec<String> {
    c.load()
        .expect("checked")
        .findings
        .iter()
        .map(|d| format!("{}: {}", d.code.as_str(), d.message))
        .collect()
}

#[test]
fn a_job_that_waits_takes_its_activations_over_its_gap() {
    let c = compiled(
        "state main () { $core::start(WORKER); done; }\n\
         job WORKER(priority: 10) {\n\
             state start () { goto work(); }\n\
             state work () { goto wait(for: 10cs) then goto work(); }\n\
         }\n",
    );
    assert!(findings(&c).is_empty(), "{:?}", findings(&c));
    let s = shares(&c);
    assert_eq!(s[0].1, RootKind::Job);
    assert_eq!(s[1].1, RootKind::Dsky);
}

/// The share of `job`, by hand: its start's and wake's activations from `Timing`, two switches
/// each, and each wake's T3RUPT run, over the rates. Each of its `sites` sleeps may wake once a
/// start, and its cycle once a `gap`.
fn by_hand(c: &Compilation, job: &str, starts: f64, sites: f64, gap: Option<f64>) -> f64 {
    let (lir, timing) = (c.lir().unwrap(), c.timing().unwrap());
    let j = lir.jobs.iter().position(|j| c.interner.get(j.name) == job).expect("a job");
    let a = timing.activations[j];
    // Two switches a release, the first carrying the dispatch its activation counts.
    let switches = 2.0 * (timing.switch.get() - timing.walk.get()) as f64;
    let dispatch = timing.dispatch.1.get() as f64;
    let wakes = sites * starts + gap.map_or(0.0, |g| 1.0 / g);
    let i = crate::interface::interface();
    let t3 = timing.at(&i.handler(crate::interface::Rupt::T3).cost).get() + timing.at(&i.per_due().wake).get();
    let mct = ((a.start.unwrap().get() as f64 - dispatch).max(0.0) + switches) * starts
        + ((a.wake.unwrap().get() as f64 - dispatch).max(0.0) + switches + t3 as f64) * wakes;
    mct * 3.0 / 2560.0
}

fn share(c: &Compilation, name: &str) -> f64 {
    let load = c.load().expect("checked");
    load.roots
        .iter()
        .find(|r| c.interner.get(r.name) == name)
        .and_then(|r| r.share)
        .expect("bounded")
}

#[test]
fn a_waiting_job_started_once_counts_its_wakes() {
    let c = compiled(
        "state main () { $core::start(WORKER); done; }\n\
         job WORKER(priority: 10) {\n\
             state start () { goto work(); }\n\
             state work () { goto wait(for: 10cs) then goto work(); }\n\
         }\n",
    );
    let expected = by_hand(&c, "WORKER", 0.0, 1.0, Some(10.0));
    assert!(
        (share(&c, "WORKER") - expected).abs() < 1e-9,
        "{} {expected}",
        share(&c, "WORKER")
    );
}

/// A periodic task that starts a job: the job's starts come every `every`, and each may bring
/// a short wake; the task pays its run, T3RUPT and its way in each time.
const STARTER: &str = "
state main () { done; }
program P10 (number: 10) { KICK, WORKER }
task KICK (every: 20cs) { sub run () { $core::start(WORKER); } }
job WORKER (priority: 10) {
    state start () { goto wait(for: 5cs) then goto finish(); }
    state finish () { done; }
}
";

#[test]
fn a_task_s_starts_come_at_its_rate_and_bring_a_wake_each() {
    let mut src = STARTER.to_string();
    src = src.replace(
        "state main () { done; }",
        "state main () { goto $program::select(next: P10); }",
    );
    let c = compiled(&src);
    assert!(findings(&c).is_empty(), "{:?}", findings(&c));
    let expected = by_hand(&c, "WORKER", 1.0 / 20.0, 1.0, None);
    assert!(
        (share(&c, "WORKER") - expected).abs() < 1e-9,
        "{} {expected}",
        share(&c, "WORKER")
    );
    let (lir, timing) = (c.lir().unwrap(), c.timing().unwrap());
    let i = crate::interface::interface();
    let run = timing
        .segments
        .iter()
        .find(|s| s.kind == crate::analysis::wcet::SegmentKind::Task(lir.tasks[0].row))
        .unwrap();
    // At the `TASKNEXT` steps its response gives it: one, as it's within its `every`.
    assert_eq!(c.load().unwrap().responses.steps, [Some(1)]);
    let each =
        run.wcet_at(1).get() + timing.at(&i.handler(crate::interface::Rupt::T3).cost).get() + timing.at(&i.per_due().task).get();
    assert!((share(&c, "KICK") - each as f64 * 3.0 / 2560.0 / 20.0).abs() < 1e-9);
    // P00 runs MAIN and DSKY; P10 KICK and WORKER with them.
    let load = c.load().unwrap();
    assert_eq!(load.programs.len(), 2);
    assert_eq!(load.programs[1].roots.len(), 4);
}

#[test]
fn a_job_that_never_sleeps_above_another_is_found_and_the_lowest_one_is_the_slack() {
    let c = compiled(
        "state main () { $core::start(SPIN); $core::start(LOW); done; }\n\
         job SPIN(priority: 10) { state start () { goto b(); } state b () { goto start(); } }\n\
         job LOW(priority: 5) { state start () { goto b(); } state b () { goto start(); } }\n",
    );
    let s = shares(&c);
    assert_eq!(s.iter().find(|r| r.0 == "SPIN").unwrap().2, None);
    assert_eq!(s.iter().find(|r| r.0 == "LOW").unwrap().1, RootKind::Slack);
    assert_eq!(findings(&c), ["E1005: job SPIN can go round its code without sleeping"]);
}

#[test]
fn two_lowest_jobs_at_one_priority_are_both_found() {
    let c = compiled(
        "state main () { $core::start(A); $core::start(B); done; }\n\
         job A(priority: 5) { state start () { goto start(); } }\n\
         job B(priority: 5) { state start () { goto start(); } }\n",
    );
    assert_eq!(findings(&c).len(), 2, "{:?}", findings(&c));
}

#[test]
fn an_untimed_sleep_needs_a_period_and_a_timed_one_has_none_to_declare() {
    let c = compiled(
        "state main () { $core::start(UNTIL); $core::start(TIMED); done; }\n\
         job UNTIL(priority: 10) { state start () { goto wait_until(time: $clock::now() + 3cs) then goto start(); } }\n\
         job TIMED(priority: 9, period: 40cs) { state start () { goto wait(for: 30cs) then goto start(); } }\n",
    );
    assert_eq!(
        findings(&c),
        [
            "E1003: job UNTIL sleeps for a time the compiler can't bound, so it needs a `period:`",
            "E1004: job TIMED's `period:` declares nothing: the compiler times its every release",
        ]
    );
}

#[test]
fn a_period_times_an_untimed_sleep() {
    let c = compiled(
        "state main () { $core::start(UNTIL); done; }\n\
         job UNTIL(priority: 10, period: 25cs) { state start () { goto wait_until(time: $clock::now() + 3cs) then goto start(); } }\n",
    );
    assert!(findings(&c).is_empty(), "{:?}", findings(&c));
    let expected = by_hand(&c, "UNTIL", 0.0, 1.0, Some(25.0));
    assert!((share(&c, "UNTIL") - expected).abs() < 1e-9);
}

#[test]
fn jobs_that_start_each_other_have_no_rate_without_a_period() {
    let c = compiled(
        "state main () { $core::start(A); done; }\n\
         job A(priority: 10) { state start () { $core::start(B); goto wait(for: 2cs) then goto finish(); } state finish () { done; } }\n\
         job B(priority: 9) { state start () { $core::start(A); goto wait(for: 2cs) then goto finish(); } state finish () { done; } }\n",
    );
    let f = findings(&c);
    assert_eq!(f.len(), 2, "{f:?}");
    assert!(
        f.iter().all(|f| f.starts_with("E1003") && f.contains("starts have no rate")),
        "{f:?}"
    );
}

#[test]
fn a_period_bounds_the_responses_of_jobs_that_start_each_other() {
    let c = compiled(
        "state main () { $core::start(A); done; }\n\
         job A(priority: 10, period: 100cs) { state start () { $core::start(B); goto wait(for: 2cs) then goto finish(); } state finish () { done; } }\n\
         job B(priority: 9, period: 100cs) { state start () { $core::start(A); goto wait(for: 2cs) then goto finish(); } state finish () { done; } }\n",
    );
    assert!(findings(&c).is_empty(), "{:?}", findings(&c));
    let load = c.load().unwrap();
    for r in &load.responses.of {
        assert!(matches!(r.bound, super::rta::Bound::Met(_)), "{r:?}");
    }
    assert!(load.responses.of.iter().any(|r| c.interner.get(r.name) == "B"));
}

#[test]
fn a_task_that_selects_charges_the_walk_per_run() {
    // PICK is a selector with no job row: its selects are its runs, not a job's commits.
    let c = compiled(
        "task PICK { sub run () { $core::select(P1); } }\n\
         job SHOW(priority: 10) { state start () { done; } }\n\
         program P1(number: 1) { SHOW }\n\
         state main () { $core::arm(PICK, at: $clock::now() + 2cs); done; }\n",
    );
    assert!(findings(&c).is_empty(), "{:?}", findings(&c));
    assert!(
        c.load()
            .unwrap()
            .responses
            .of
            .iter()
            .any(|r| c.interner.get(r.name) == "SHOW")
    );
}

#[test]
fn an_overload_says_by_how_much() {
    // 1 cs is 853 mct: a task every 1 cs whose run is over 1 cs can't fit.
    let c = compiled(
        "state main () { goto $program::select(next: P10); }\n\
         program P10 (number: 10, load_limit: 50) { BUSY }\n\
         task BUSY (every: 1cs) { sub run () { for i in 1..40 { $tests::set_raw(slot: 0, value: i); } } }\n",
    );
    let f = findings(&c);
    let load = c.load().unwrap();
    let total = load.programs[1].total.unwrap();
    assert!(total > 0.5, "{total}");
    assert_eq!(
        f[0],
        format!(
            "E1006: program P10's load is {}, over its load_limit of 50% by {}",
            super::percent(total),
            super::percent(total - 0.5)
        )
    );
}

#[test]
fn an_untimed_sleep_off_every_cycle_needs_no_period() {
    // FIRE goes round its timed wait, then leaves it through a `wait_until` it passes once a start.
    let c = compiled(
        "state main () { $core::start(FIRE); done; }\n\
         job FIRE(priority: 10) {\n\
             state start () { goto fire(n: 0); }\n\
             state fire (n: int) {\n\
                 if n == 3 { goto wait_until(time: $clock::now() + 1s) then goto last(); }\n\
                 goto wait(for: 10cs) then goto fire(n: n + 1);\n\
             }\n\
             state last () { done; }\n\
         }\n",
    );
    assert!(findings(&c).is_empty(), "{:?}", findings(&c));
}

#[test]
fn each_sleep_may_wake_once_a_start() {
    // A task starts TWICE every 20 cs, and each run sleeps twice: two wakes a start.
    let c = compiled(
        "state main () { goto $program::select(next: P10); }\n\
         program P10 (number: 10) { KICK, TWICE }\n\
         task KICK (every: 20cs) { sub run () { $core::start(TWICE); } }\n\
         job TWICE(priority: 10) {\n\
             state start () { goto wait(for: 5cs) then goto again(); }\n\
             state again () { goto wait(for: 5cs) then goto finish(); }\n\
             state finish () { done; }\n\
         }\n",
    );
    assert!(findings(&c).is_empty(), "{:?}", findings(&c));
    let expected = by_hand(&c, "TWICE", 1.0 / 20.0, 2.0, None);
    assert!(
        (share(&c, "TWICE") - expected).abs() < 1e-9,
        "{} {expected}",
        share(&c, "TWICE")
    );
}

#[test]
fn a_select_starts_only_the_jobs_its_programs_list() {
    // A's select starts B, not A: A isn't in a cycle of starts.
    let c = compiled(
        "state main () { goto $program::select(next: P1); }\n\
         program P1 (number: 1) { A }\n\
         program P2 (number: 2) { B }\n\
         job A(priority: 10) { state start () { goto wait(for: 2cs) then goto $program::select(next: P2); } }\n\
         job B(priority: 11) { state start () { goto wait(for: 2cs) then goto finish(); } state finish () { done; } }\n",
    );
    assert!(findings(&c).is_empty(), "{:?}", findings(&c));
}

#[test]
fn a_select_off_every_cycle_walks_once_a_start() {
    // WORKER's loop wakes every 10 cs, its one sleep, which the gap counts; the select that ends
    // it is off the loop, so its walk comes once a start, not once a wake.
    let c = compiled(
        "state main () { goto $program::select(next: P10); }\n\
         program P10 (number: 10) { KICK, WORKER }\n\
         program P11 (number: 11) { LAST }\n\
         task KICK (every: 100cs) { sub run () { $core::start(WORKER); } }\n\
         job WORKER (priority: 10) {\n\
             state start () { goto work(n: 0); }\n\
             state work (n: int) {\n\
                 if n > 3 { goto $program::select(next: P11); }\n\
                 goto wait(for: 10cs) then goto work(n: wrap(n + 1));\n\
             }\n\
         }\n\
         job LAST (priority: 10) { state start () { done; } }\n",
    );
    assert!(findings(&c).is_empty(), "{:?}", findings(&c));
    let walk = c.timing().unwrap().walk.get() as f64 * 3.0 / 2560.0;
    let starts = 1.0 / 100.0;
    let expected = by_hand(&c, "WORKER", starts, 0.0, Some(10.0)) + walk * starts;
    assert!(
        (share(&c, "WORKER") - expected).abs() < 1e-9,
        "{} {expected}",
        share(&c, "WORKER")
    );
}

#[test]
fn a_wake_is_not_charged_the_select_that_comes_before_its_first_start() {
    // MAIN's one select starts W, and nothing else does: its walk is in W's start, not its wakes.
    let c = compiled(
        "task T1 { sub run () { } }\n\
         task T2 { sub run () { } }\n\
         task T3 { sub run () { } }\n\
         task T4 { sub run () { } }\n\
         job W(priority: 30) { state start () { goto wait(for: 20cs) then goto start; } }\n\
         program P1(number: 1) { W, T1, T2, T3, T4 }\n\
         state main () { goto $program::select(next: P1); }\n",
    );
    let load = c.load().unwrap();
    let bound = |release| {
        let r = load
            .responses
            .of
            .iter()
            .find(|r| c.interner.get(r.name) == "W" && r.release == release)
            .unwrap();
        let super::rta::Bound::Met(v) = r.bound else { panic!("{r:?}") };
        v
    };
    let (start, wake) = (bound(super::rta::Release::Start), bound(super::rta::Release::Wake));
    let walk = 3 * c.timing().unwrap().walk.get();
    assert!(wake + walk <= start, "start {start}, wake {wake}, walk {walk}");
}

#[test]
fn a_job_restarted_by_every_select_still_wakes_once_a_least_sleep() {
    // MAIN selects P1 and P2 in turn, P1 stopping J and P2 starting it again, so J's starts in a
    // window widened by MAIN's response are many. J has one wake entry and sleeps 60 cs at least, so
    // it wakes at most once a 59 cs in A's window however often it starts: A's bound is its own
    // run and a wake or two, within half its 20 cs.
    let c = compiled(
        "type Count = int in 0 .. 100;\n\
         task A(every: 20cs) { sub run () { } }\n\
         job J(priority: 1) { state start () { goto wait(for: 60cs) then goto start; } }\n\
         program P1(number: 1) { A }\n\
         program P2(number: 2) { J, A }\n\
         state main () { goto to_two(n: 0); }\n\
         state to_two (n: Count) { $core::select(P2); goto wait(for: 73cs) then goto to_one(n: n); }\n\
         state to_one (n: Count) {\n\
             $core::select(P1);\n\
             if n < 3 { goto wait(for: 73cs) then goto to_two(n: saturate((n + 1) as Count)); }\n\
             done;\n\
         }\n",
    );
    assert!(findings(&c).is_empty(), "{:?}", findings(&c));
    let load = c.load().unwrap();
    let a = load.responses.of.iter().find(|r| c.interner.get(r.name) == "A").unwrap();
    let super::rta::Bound::Met(v) = a.bound else { panic!("{a:?}") };
    assert!(v < 20 * 2560 / 2, "A's response {} mct", v / 3);
}

#[test]
fn a_job_a_select_leaves_running_is_not_started_by_it() {
    // G selects P2 from a state that goes on, and P2 lists G too: G goes on undisturbed
    // (semantics 9.1), so the select starts nothing and G is the one start MAIN's select makes:
    // not a cycle of starts of its own.
    let c = compiled(
        "state main () { $core::select(P1); done; }\n\
         program P1 (number: 1) { G }\n\
         program P2 (number: 2) { G }\n\
         job G (priority: 10) {\n\
             state start () { goto pass(n: 0); }\n\
             state pass (n: int) {\n\
                 $core::select(P2);\n\
                 goto wait(for: 100cs) then goto pass(n: wrap(n + 1));\n\
             }\n\
         }\n",
    );
    assert!(findings(&c).is_empty(), "{:?}", findings(&c));
}

#[test]
fn a_select_that_ends_its_job_starts_it_again_if_listed() {
    // G's select is in the state that ends it: the select stops G and P2, which lists it, starts
    // it again, so G is in a cycle of starts of its own.
    let c = compiled(
        "state main () { $core::select(P1); done; }\n\
         program P1 (number: 1) { G }\n\
         program P2 (number: 2) { G }\n\
         job G (priority: 10) {\n\
             state start () { goto wait(for: 100cs) then goto again(); }\n\
             state again () { $core::select(P2); done; }\n\
         }\n",
    );
    assert!(!findings(&c).is_empty(), "G restarts itself");
}

#[test]
fn a_test_s_teardown_stop_leaves_a_job_persistent() {
    // CHECK stops W as it ends the test: W still runs from its one start to the end, so
    // MAIN's later select of P2, which lists it, starts it no more.
    let c = compiled(
        "state main () { $core::select(P1); $core::start(CHECK); goto later(); }\n\
         state later () { goto wait(for: 500cs) then goto to_two(); }\n\
         state to_two () { $core::select(P2); done; }\n\
         program P1 (number: 1) { W }\n\
         program P2 (number: 2) { W }\n\
         job W (priority: 10) { state start () { goto wait(for: 10cs) then goto start; } }\n\
         job CHECK (priority: 5) {\n\
             state start () { goto wait(for: 1000cs) then goto finish(); }\n\
             state finish () { $core::stop(W); goto $tests::pass; }\n\
         }\n",
    );
    assert!(findings(&c).is_empty(), "{:?}", findings(&c));
}

#[test]
fn a_wake_is_charged_only_the_selects_of_one_activation_of_its_own() {
    // G selects P2 in one activation and P3 in a later one, each ending in a sleep or `done`: a
    // wake of G runs at most one of them, and the earlier one's walk is over before the wake,
    // its releases a period apart and each response within it. So G's wake costs what it does
    // with the second select alone, not a walk more; but where the first goes on to the second
    // without a sleep, one activation runs both, and the wake takes both walks.
    let source = |gate: &str| {
        format!(
            "state main () {{ $core::select(P1); done; }}\n\
             program P1 (number: 1) {{ G }}\n\
             program P2 (number: 2) {{ G }}\n\
             program P3 (number: 3) {{ H }}\n\
             job H (priority: 5) {{ state start () {{ done; }} }}\n\
             job G (priority: 30, period: 400cs) {{\n\
                 state start () {{ let now = $clock::now(); goto wait_until(time: now + 400cs) then goto steer(due: now + 400cs, n: 0); }}\n\
                 state steer (due: time, n: int) {{\n\
                     if n > 3 {{ goto gate(due: due); }}\n\
                     goto wait_until(time: due + 400cs) then goto steer(due: due + 400cs, n: wrap(n + 1));\n\
                 }}\n\
                 state gate (due: time) {{ {gate} }}\n\
                 state approach (due: time, n: int) {{\n\
                     if n > 3 {{ goto last(); }}\n\
                     goto wait_until(time: due + 400cs) then goto approach(due: due + 400cs, n: wrap(n + 1));\n\
                 }}\n\
                 state last () {{ $core::select(P3); done; }}\n\
             }}\n"
        )
    };
    let wake = |c: &Compilation| {
        let load = c.load().unwrap();
        let r = load
            .responses
            .of
            .iter()
            .find(|r| c.interner.get(r.name) == "G" && r.release == super::rta::Release::Wake)
            .unwrap();
        let super::rta::Bound::Met(v) = r.bound else { panic!("{r:?}") };
        v
    };
    let on = "goto wait_until(time: due + 400cs) then goto approach(due: due + 400cs, n: 0);";
    let both = compiled(&source(&format!("$core::select(P2); {on}")));
    assert!(findings(&both).is_empty(), "{:?}", findings(&both));
    let walk = 3 * both.timing().unwrap().walk.get();
    let one = wake(&compiled(&source(on)));
    let same = wake(&compiled(&source("$core::select(P2); goto approach(due: due, n: 4);")));
    let both = wake(&both);
    assert!(both < one + walk / 2, "both {both}, one {one}, walk {walk}");
    assert!(same >= one + walk, "same {same}, one {one}, walk {walk}");
    // A sleep the compiler times at 2 cs lets the next wake come before the walk is over.
    let soon = wake(&compiled(&source(
        "$core::select(P2); goto wait(for: 2cs) then goto approach(due: due, n: 0);",
    )));
    assert!(soon >= one + walk, "soon {soon}, one {one}, walk {walk}");
}

#[test]
fn a_response_past_its_limit_reports_its_cut_with_the_rest_fitted() {
    // STEER is over its 2 cs deadline (the DSKY's job can run first for longer). It starts WORK,
    // so once STEER's response is past its limit WORK's starts, and the busy period with them,
    // have no bound. STEER's misses still say the cut they need, not 'at least' some round's:
    // that's taken with STEER counted at its limit, as it will be once cut to fit.
    let c = compiled(
        "state main () { $core::start(STEER); done; }\n\
         job STEER(priority: 15, deadline: 2cs) {\n\
             state start () { $core::start(WORK); goto wait(for: 40cs) then goto start; }\n\
         }\n\
         job WORK(priority: 12) { state start () { goto wait(for: 50cs) then goto last(); } }\n\
         state last () { done; }\n",
    );
    let f = findings(&c);
    assert_eq!(f.len(), 2, "{f:?}");
    for (f, release) in f.iter().zip(["start", "wake"]) {
        let over = format!("E1007: job STEER's response to a {release} is over its deadline of 2 cs by ");
        assert!(f.starts_with(&over) && !f.contains("at least"), "{f}");
    }
    let load = c.load().unwrap();
    let work = load.responses.of.iter().find(|r| c.interner.get(r.name) == "WORK").unwrap();
    assert_eq!(work.bound, super::rta::Bound::Unbounded);
}

#[test]
fn a_select_leaves_no_step_to_t5rupt_or_the_walk() {
    // MAIN's selects move DAP, the T5 task, in and out of the program. The select steps DAP's row
    // itself (T5SEL), so neither CHANJOB's walk nor T5RUPT's run holds a step for it: with DAP in
    // no program, the walk and DAP's response come out the same.
    let source = |p2: &str| {
        format!(
            "task DAP (every: 10cs, timer: Timer::T5) {{ sub run () {{ }} }}\n\
             task OTHER (every: 20cs) {{ sub run () {{ }} }}\n\
             task OTHER2 (every: 20cs) {{ sub run () {{ }} }}\n\
             program P1(number: 1) {{ OTHER }}\n\
             program P2(number: 2) {{ {p2} }}\n\
             state main () {{ $core::arm(DAP, at: $clock::now()); $core::arm(OTHER2, at: $clock::now()); $core::select(P2); goto wait(for: 50cs) then goto back(); }}\n\
             state back () {{ $core::select(P1); done; }}\n"
        )
    };
    let (listed, unlisted) = (compiled(&source("DAP")), compiled(&source("OTHER")));
    let (a, b) = (listed.timing().unwrap(), unlisted.timing().unwrap());
    assert_eq!(a.walk.get(), b.walk.get(), "the walk differs");
    let response = |c: &Compilation| {
        let lir = c.lir().unwrap();
        let t = lir.tasks.iter().position(|t| c.interner.get(t.name) == "DAP").unwrap();
        let responses = &c.load().unwrap().responses;
        let dap = responses
            .of
            .iter()
            .find(|r| r.root == lir.jobs.len() + t)
            .expect("DAP's response");
        let super::Bound::Met(bound) = dap.bound else {
            panic!("DAP's response: {dap:?}")
        };
        (bound, responses.blocking)
    };
    assert_eq!(response(&listed), response(&unlisted), "DAP's response differs");
}

/// Each interrupt's latency bound, in thirds, by name.
fn latency(c: &Compilation, rupt: &str) -> u64 {
    let l = &c.load().unwrap().responses.alarms.latency;
    let l = l.iter().find(|l| l.rupt.name() == rupt).expect("a latency");
    let super::Bound::Met(v) = l.bound else { panic!("{l:?}") };
    v
}

#[test]
fn a_t5_task_holds_every_lower_interrupt_for_its_whole_run() {
    // The T5 task runs in T5RUPT with interrupts off: T3RUPT, T4RUPT and DOWNRUPT each wait for
    // all of it, as descent's T3RUPT and T4RUPT did behind its DAP.
    let source = |n: u32| {
        format!(
            "task DAP (every: 10cs, timer: Timer::T5) {{ sub run () {{ for i in 1..{n} {{ $tests::set_raw(slot: 0, value: i); }} }} }}\n\
             state main () {{ $core::arm(DAP, at: $clock::now()); done; }}\n"
        )
    };
    let (short, long) = (compiled(&source(2)), compiled(&source(100)));
    let run = |c: &Compilation| {
        let (lir, timing) = (c.lir().unwrap(), c.timing().unwrap());
        let row = lir.tasks[0].row;
        let run = timing
            .segments
            .iter()
            .find(|s| s.kind == crate::analysis::wcet::SegmentKind::Task(row));
        3 * run.unwrap().wcet_at(1).get()
    };
    for rupt in ["T3RUPT", "T4RUPT", "DOWNRUPT"] {
        let grew = latency(&long, rupt) - latency(&short, rupt);
        assert!(grew >= run(&long) - run(&short), "{rupt}: {grew}");
        assert!(latency(&long, rupt) > run(&long), "{rupt} waits for all the run");
    }
    // Nothing runs above T5RUPT but the stub and the counters: its own task doesn't hold it.
    assert_eq!(latency(&long, "T5RUPT"), latency(&short, "T5RUPT"));
    assert!(findings(&long).is_empty(), "{:?}", findings(&long));
}

#[test]
fn an_interrupt_later_than_its_allowance_says_by_how_much() {
    // A T3 task's run holds T4RUPT, which is below it, for all of it: at 580 rounds, past
    // T4RUPT's 12 cs `late:`, where at 400 it isn't. T3RUPT has only T5RUPT above it.
    let source = |n: u32| {
        format!(
            "task LONG (every: 100cs) {{ sub run () {{ for i in 1..{n} {{ $tests::set_raw(slot: 0, value: i); }} }} }}\n\
             program P1 (number: 1) {{ LONG }}\n\
             state main () {{ $core::arm(LONG, at: $clock::now() + 1cs); goto $program::select(next: P1); }}\n"
        )
    };
    let ok = compiled(&source(400));
    assert!(findings(&ok).is_empty(), "{:?}", findings(&ok));
    let late = compiled(&source(580));
    let f = findings(&late);
    assert_eq!(f.len(), 1, "{f:?}");
    assert!(
        f[0].starts_with("E1011: T4RUPT can be taken up to ") && f[0].contains("over its `late:` of 12 cs by"),
        "{f:?}"
    );
    assert!(latency(&late, "T3RUPT") <= 12 * 2560);
}

#[test]
fn an_over_response_reports_the_least_cut_not_the_first_step_past() {
    // Work of 3000 once and 900 a release every 1000, against a limit of 10000: the iterates go
    // 3000, 5700, 8400 and then 11100, past the limit by 1100, but cutting 1100 leaves none that
    // fits. The least cut is 2000 (at 10000, 3000 + 10 * 900 = 12000), still under the true
    // response's 20000 past the limit.
    use super::rta::{Bound, solve_with};
    let f = |cut: u64| move |w: u64| Some((3000 + 900 * w.div_ceil(1000)).saturating_sub(cut));
    let limit = 10_000;
    assert_eq!(solve_with(3000, limit, true, f(0)), Bound::Over(limit + 2000));
    assert!(matches!(solve_with(3000, limit, true, f(2000)), Bound::Met(w) if w <= limit));
    assert!(matches!(solve_with(3000, limit, true, f(1999)), Bound::Over(_)));
    assert!(matches!(solve_with(3000, limit, true, f(1100)), Bound::Over(_)));
    assert_eq!(solve_with(3000, 100_000, true, f(0)), Bound::Met(30_000));
}

/// The bound on `name`'s response to `release`: panics unless it's met.
fn met(c: &Compilation, name: &str, release: super::rta::Release) -> u64 {
    let load = c.load().unwrap();
    let r = load
        .responses
        .of
        .iter()
        .find(|r| c.interner.get(r.name) == name && r.release == release)
        .unwrap();
    let super::rta::Bound::Met(v) = r.bound else { panic!("{r:?}") };
    v
}

/// tests/programs/select_held_starts.moon's jobs with a second selector, GO2, HELD's start made
/// long, and L below them waking every 10 s; `ends` goes in HELD's `watch`, before its wait.
fn held(ends: &str) -> String {
    format!(
        "sub noun(number: $dsky::NounNumber) -> bool {{ return $dsky::standard(number: number); }}\n\
         sub load(number: $dsky::NounNumber) -> bool {{ return false; }}\n\
         sub verb(number: $dsky::VerbNumber) -> bool {{ return false; }}\n\
         state change_program (number: $dsky::ProgramNumber) {{\n\
             if number == 1 {{ goto $program::select(next: P1); }}\n\
             $dsky::oper_err();\n\
             done;\n\
         }}\n\
         type Count = int in 0 .. 1000;\n\
         var n: Count = 0;\n\
         job GO(priority: 20) {{\n\
             state start () {{ goto wait(for: 1s) then goto select; }}\n\
             state select () {{ goto $program::select(next: P2); }}\n\
         }}\n\
         job GO2(priority: 19) {{\n\
             state start () {{ goto wait(for: 2s) then goto select; }}\n\
             state select () {{ goto $program::select(next: P2); }}\n\
         }}\n\
         job HELD(priority: 25) {{\n\
             state start () {{\n\
                 for i in 0 .. 200 {{ n = saturate((n + 1) as Count); }}\n\
                 goto watch();\n\
             }}\n\
         }}\n\
         state watch () {{ {ends} goto wait(for: 50cs) then goto watch(); }}\n\
         job L(priority: 5) {{ state start () {{ goto wait(for: 10s) then goto start; }} }}\n\
         program P1(number: 1) {{ GO, GO2, L }}\n\
         program P2(number: 2) {{ HELD, L }}\n\
         state main () {{ goto $program::select(next: P1); }}\n"
    )
}

#[test]
fn a_job_only_v37_stops_starts_once_in_a_window_under_its_gap() {
    // HELD starts only by P1's selects of P2, and only V37 (at least 30 s after the select that
    // started it) stops it, so its starts are 30 s apart less a walk (select_held_starts.moon
    // measures it on yaAGC): once in L's wake window, where GO's and GO2's selects counted two.
    // With a way to end, HELD isn't held and counts two again: L pays its long start twice.
    let wake = super::rta::Release::Wake;
    let (once, twice) = (compiled(&held("")), compiled(&held("if n == 999 { done; }")));
    let (once, twice) = (met(&once, "L", wake), met(&twice, "L", wake));
    let start = 200 * 3 * 10; // HELD's loop, under its cost
    assert!(once + start < twice, "held {once}, not held {twice}");
}

#[test]
fn a_wake_is_not_charged_main_s_run_or_its_select_before_any_release() {
    // MAIN's one select comes before anything in a program runs (the V37 waits 30 s from the fresh
    // start), so no wake of W's waits on MAIN or its walk, though G selects too.
    let c = compiled(
        "job G(priority: 20) { state start () { goto wait(for: 1s) then goto select; } \
             state select () { goto $program::select(next: P2); } }\n\
         job W(priority: 10) { state start () { goto wait(for: 20cs) then goto start; } }\n\
         program P1(number: 1) { G, W }\n\
         program P2(number: 2) { W }\n\
         state main () { goto $program::select(next: P1); }\n",
    );
    let (start, wake) = (
        met(&c, "W", super::rta::Release::Start),
        met(&c, "W", super::rta::Release::Wake),
    );
    let walk = 3 * c.timing().unwrap().walk.get();
    // W's start waits on MAIN's walk and G's, its wake only on G's.
    assert!(wake + walk <= start, "start {start}, wake {wake}, walk {walk}");
}
