// semantics.md 16.2, States: parameters, a self-goto that waits, and done, in its phase-3 form.
// Only COUNTER runs, which MAIN starts, with no shared data and no DSKY, so against 16.2 this:
//   - drops `shared display_value: int = 0;` and writes the count to test word 0 instead,
//     `$tests::set_raw(slot: 0, value: remaining)`, where 16.2 has `display_value = remaining`.
//     A test word isn't transactional, but the body only ever writes it the value it saves.
//   - drops `noun N91 { … }` and `$dsky::show(verb: 16, noun: N91);` (pinball is phase 7).
//   - declares COUNTER's `period: 2cs`, the gap of its `wait_until` loop, which the load check
//     can't work out from `tick_at + 2cs`.
//   - counts down from 3, not 10, and ticks every 2 cs, not every second (`+ 2cs` for `+ 1s`), so
//     that the sweep, a run for every cycle, stays short. Three ticks are a first, a middle and a
//     last one: the others run the same code.
// Shared data and phase 7 (nouns, the DSKY) restore the rest
// line for line.
// expect: TESTW0 = 0
// restart-at: COUNTER::wait_until.entry, hit 2, after 1000 cycles    # waiting to enter
// restart-at: COUNTER.countdown.body, hit 3    # the goto's arguments worked out, not yet saved
// restart-at: COUNTER.countdown.save, hit 3, after 6 cycles    # during the save
// expect-timing: E1006 E1008

job COUNTER(priority: 10, period: 2cs) {
    state start () {
        goto countdown(remaining: 3, tick_at: $clock::now() + 2cs);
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
}

state main () {
    $core::start(COUNTER);
    done;
}
