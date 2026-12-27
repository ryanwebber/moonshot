// A restart while the job sleeps in a `yield after` arms the wait again against the deadline the
// yield committed, not from the restart: the job still wakes 10 cs after it went to sleep (a
// centisecond late at most, for the restart's own work), where a wait armed afresh would wake
// about 15 cs after. The same when the restart comes as the wait ends, with the wake due and the
// job not yet run. The wait is short so that the sweep, a run for every cycle, stays quick.
// expect: TESTW0 = 1
// restart-at: main.yield#1, hit 1, after 4000 cycles    # asleep, about half way
// restart-at: WAKER, hit 1    # the wake is due
// restart-at: main.yield#1, hit 1    # just committed

state main () [] {
    let start: time = $clock::now();
    yield after 10cs;
    let woke: time = $clock::now();
    if woke - start >= 10cs and woke - start <= 11cs {
        $tests::set_raw(slot: 0, value: 1);
    }
    done;
}
