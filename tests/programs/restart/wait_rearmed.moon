// A restart while the job waits in `wait(for: 6cs)` arms the wait again against the deadline the
// goto saved, now + 6 cs, not from the restart: the job still gets to `woke` 6 cs after the goto
// (three centiseconds late at most: a GOJAM between the wake and the arm's save comes up to 300
// cycles after the T3 tick that woke the job, and the restart takes about 1700 more, 2 cs, to
// sleep it again, so it wakes up to three ticks on), where a wait armed afresh half way through
// would wake about 11 cs after. The same when the restart comes as the wait ends, with the wake
// due and the job not yet run, and when it comes after: then the arm runs and doesn't wait again.
// The wait is short so that the sweep, a run for every cycle, stays quick, and long enough that a
// wait armed afresh half way through is later than the 3 cs a restart may cost.
// restart-at: wait.entry, hit 1, after 2500 cycles    # asleep, about half way
// restart-at: T3WAKE, hit 1    # the wake is due
// restart-at: wait.body, hit 1    # woken, its exit not yet saved: the latest wake
// restart-at: main.then.elapsed.entry, hit 1    # the wait over, its arm entered
// restart-at: woke.body, hit 1    # awake, and about to finish

state main () {
    let start: time = $clock::now();
    goto wait(for: 6cs) then goto woke(start: start);
}

state woke (start: time) {
    let now: time = $clock::now();
    if now - start < 6cs or now - start > 9cs {
        goto $tests::fail(code: 1);
    }
    goto $tests::pass;
}
