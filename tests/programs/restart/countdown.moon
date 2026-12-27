// A restart at each kind of point still leaves the right answer: 16.6's countdown, in its
// phase-3 form (one implicit job, and the count a value passed through the `goto`, not shared).
// The body runs 11 times, for `remaining` from 10 down to 0, so the answer is 10 whatever the
// restarts did.
// expect: ASSRTVAL = 10
// restart-at: countdown.yield#1, hit 3    # committed, about to sleep
// restart-at: countdown.yield#1, hit 3, after 200 cycles    # asleep: the wait is re-armed
// restart-at: WAKER, hit 4    # the wake is due, the job not run
// restart-at: countdown.body, hit 5    # the increment, not yet committed
// restart-at: countdown.commit, hit 7    # a goto's commit, pending
// restart-at: countdown.commit, hit 7, after 6 cycles    # in the middle of its copying
// restart-at: countdown.yield#1.commit, hit 2, after 4 cycles
// restart-at: countdown.entry, hit 1
// restart-at: main.body, hit 1

state main () [] {
    goto countdown(from: 10, seen: 0);
}

state countdown (from: int, seen: int) [remaining: int = from, ticks: int = seen] {
    ticks = ticks + 1;
    if remaining <= 0 {
        $tests::exit_with(value: ticks - 1);
        done;
    }
    yield after 10ms;
    goto countdown(from: remaining - 1, seen: ticks);
}
