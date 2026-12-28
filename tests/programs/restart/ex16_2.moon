// semantics.md 16.2, States: parameters, a self-goto that waits, and done, in its phase-3 form.
// Phase 3 has one implicit job, no shared data and no DSKY, so against 16.2 this:
//   - drops `shared display_value: int = 0;` and writes the count to test word 0 instead,
//     `$tests::set_raw(slot: 0, value: remaining)`, where 16.2 has `display_value = remaining`.
//     A test word isn't transactional, but the body only ever writes it the value it saves.
//   - drops `noun N91 { … }` and `$dsky::show(verb: 16, noun: N91);` (pinball is phase 7).
//   - drops `job counter { priority: 10, start: start_countdown(), on_error: abort }`: the entry
//     state is named `main` instead of `start_countdown`, and starts the job.
//   - ticks every 2 cs, not every second (`+ 2cs` for `+ 1s`), so that the sweep, a run for every
//     cycle, stays short.
// Phases 4 (jobs, shared data) and 7 (nouns, the DSKY) restore the rest line for line.
// expect: TESTW0 = 0
// restart-at: wait_until.entry, hit 4, after 1000 cycles    # waiting to enter
// restart-at: countdown.body, hit 6    # the goto's arguments worked out, not yet saved
// restart-at: countdown.save, hit 8, after 6 cycles    # during the save

state main () {
    goto countdown(remaining: 10, tick_at: $clock::now() + 2cs);
}

state countdown (remaining: int, tick_at: time) {
    $tests::set_raw(slot: 0, value: remaining);
    if remaining <= 0 {
        done;
    }
    // A fixed cadence: each wake time is the last one plus 2 cs, so restarts don't stretch it.
    // `remaining - 1` is worked out in the arm, which knows remaining only as an int: checked.
    goto wait_until(time: tick_at) then goto countdown(remaining: remaining - 1, tick_at: tick_at + 2cs);
}
