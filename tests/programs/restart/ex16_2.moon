// semantics.md 16.2, States: values, self-goto and done, in its phase-3 form. Phase 3 has one
// implicit job, no shared data and no DSKY, so against 16.2 this:
//   - drops `shared display_value: int = 0;` and writes the count to test word 0 instead,
//     `$tests::set_raw(slot: 0, value: remaining)`, where 16.2 has `display_value = remaining`.
//     A test word isn't transactional, but the body only ever writes it the value it will commit.
//   - drops `noun N91 { … }` and `$dsky::show(verb: 16, noun: N91);` (pinball is phase 7).
//   - drops `job counter { priority: 10, start: start_countdown(), on_error: abort }`: the entry
//     state is named `main` instead of `start_countdown`, and starts the job.
//   - ticks every 2 cs, not every second (`+ 2cs` for `+ 1s`), so that the sweep, a run for every
//     cycle, stays short.
//   - leaves out the second form, `countdown_loop` (a loop with a `yield` in it is
//     tests/programs/restart/wait_rearmed.moon's and examples/states.moon's).
// Phases 4 (jobs, shared data) and 7 (nouns, the DSKY) restore the rest line for line.
// expect: TESTW0 = 0
// restart-at: countdown.yield#1, hit 4, after 1000 cycles    # suspended at the yield
// restart-at: countdown.body, hit 6    # during the goto's staging
// restart-at: countdown.commit, hit 8, after 6 cycles    # during the commit

state main () [] {
    goto countdown(from: 10);
}

state countdown (from: int) [
    remaining: int  = from,
    tick_at:   time = $clock::now() + 2cs,
] {
    $tests::set_raw(slot: 0, value: remaining);
    if remaining <= 0 {
        done;
    }
    yield at tick_at;                         // a fixed deadline: restarts don't stretch the second
    goto countdown(from: remaining - 1);      // range analysis: remaining >= 1 here, so no check
}
