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
    assert_eq!(s[1].1, RootKind::Trusted);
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
         job UNTIL(priority: 10, period: 20cs) { state start () { goto wait_until(time: $clock::now() + 3cs) then goto start(); } }\n",
    );
    assert!(findings(&c).is_empty(), "{:?}", findings(&c));
    let expected = by_hand(&c, "UNTIL", 0.0, 1.0, Some(20.0));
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
    // WORKER's loop wakes every 10 cs; the select that ends it is off the loop, so its walk
    // comes once a start, not once a wake.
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
    let expected = by_hand(&c, "WORKER", starts, 1.0, Some(10.0)) + walk * starts;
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
    // MAIN selects P1 and P2 in turn, each select starting J again, so J's starts in a window
    // widened by MAIN's response are many. J has one wake entry and sleeps 60 cs at least, so
    // it wakes at most once a 59 cs in A's window however often it starts: A's bound is its own
    // run and a wake or two, within half its 20 cs.
    let c = compiled(
        "type Count = int in 0 .. 100;\n\
         task A(every: 20cs) { sub run () { } }\n\
         job J(priority: 1) { state start () { goto wait(for: 60cs) then goto start; } }\n\
         program P1(number: 1) { J }\n\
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
