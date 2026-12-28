// A restart while the job waits in `wait(for: 10cs)` arms the wait again against the deadline the
// goto saved, now + 10 cs, not from the restart: the job still gets to `woke` 10 cs after the goto
// (a centisecond late at most, for the restart's own work), where a wait armed afresh would wake
// about 15 cs after. The same when the restart comes as the wait ends, with the wake due and the
// job not yet run, and when it comes after: then the arm runs and doesn't wait again. The wait is
// short so that the sweep, a run for every cycle, stays quick.
// expect: TESTW0 = 1
// restart-at: wait.entry, hit 1, after 4000 cycles    # asleep, about half way
// restart-at: WAKER, hit 1    # the wake is due
// restart-at: main.then.elapsed.entry, hit 1    # the wait over, its arm entered
// restart-at: woke.body, hit 1    # awake, and about to finish

state main () {
    let start: time = $clock::now();
    goto wait(for: 10cs) then goto woke(start: start);
}

state woke (start: time) {
    let now: time = $clock::now();
    if now - start >= 10cs and now - start <= 11cs {
        $tests::set_raw(slot: 0, value: 1);
    }
    done;
}
