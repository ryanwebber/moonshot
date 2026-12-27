// A restart while the job sleeps in a `yield after` arms the wait again against the deadline the
// yield committed, not from the restart: the job still wakes a second after it went to sleep.
// The same when the restart comes as the wait ends, with the wake due and the job not yet run.
// expect: TESTW0 = 1
// restart-at: main.yield#1, hit 1, after 40000 cycles    # asleep, about half a second in
// restart-at: WAKER, hit 1    # the wake is due
// restart-at: main.yield#1, hit 1    # just committed

state main () [] {
    let start: time = $clock::now();
    yield after 1s;
    let woke: time = $clock::now();
    if woke - start >= 1s and woke - start <= 105cs {
        $tests::set_raw(slot: 0, value: 1);
    }
    done;
}
