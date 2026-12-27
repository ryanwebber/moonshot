// semantics.md 16.6, Testing restarts, in its phase-3 form. Phase 3 has one implicit job and no
// shared data, so against 16.6 this:
//   - drops `shared ticks_seen: int = 0;` and makes the count a value of the state,
//     `ticks_seen: int = seen`, carried through the `goto` by a new parameter, `seen`. It's
//     transactional the same way (rule 3): the body's write is thrown away by a restart until the
//     `yield` or the `goto` commits it, so without rule 3 the test still reads 11.
//   - drops `job t { priority: 10, start: countdown(from: 10), on_error: restart }`, and adds the
//     state `main` that starts the job instead: `goto countdown(from: 10, seen: 0)`. Its error
//     policy is the test default, abort.
// Phases 4 (jobs, shared data) and 7 (`on_error: restart`) restore the rest line for line.
// (This is the countdown the sweep is shown to catch a broken commit with: programs.rs.)
// expect: ASSRTVAL = 10
// restart-at: countdown.yield#1, hit 3    # GOJAM the third time the job sleeps at the yield
// restart-at: countdown.body,    hit 5    # just after the fifth increment, before it commits
// restart-at: countdown.commit,  hit 7    # in the middle of the seventh goto's commit
// The rest aren't 16.6's: a GOJAM at each other kind of point, and inside the waits and commits.
// restart-at: countdown.yield#1, hit 3, after 200 cycles    # asleep: the wait is re-armed
// restart-at: WAKER, hit 4    # the wake is due, the job not run
// restart-at: countdown.commit, hit 7, after 6 cycles    # in the middle of its copying
// restart-at: countdown.yield#1.commit, hit 2, after 4 cycles
// restart-at: countdown.entry, hit 1
// restart-at: main.body, hit 1

state main () [] {
    goto countdown(from: 10, seen: 0);
}

state countdown (from: int, seen: int) [ remaining: int = from, ticks_seen: int = seen ] {
    ticks_seen = ticks_seen + 1;               // transactional (rule 3); the body reads its own write
    if remaining <= 0 {
        $tests::exit_with(value: ticks_seen - 1);
        done;
    }
    yield after 10ms;
    goto countdown(from: remaining - 1, seen: ticks_seen);
}
