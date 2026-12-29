// Under `on_error: OnError::Continue`, a `check` that fails records its code and the job goes
// on after it.
// expect-alarm: 05001 05002
// expect: TESTW0 = 1
// expect: TESTW1 = 2
// A job of its own, so that a failed check records its alarm and goes on.
job CHECKS (priority: 10, on_error: OnError::Continue) {
    state start () {
        let a: int = 3;
        check(a > 4, alarm: 0o5001);
        $tests::set_raw(slot: 0, value: 1);
        check(not (a == 3), alarm: 0o5002);
        $tests::set_raw(slot: 1, value: 2);
        done;
    }
}

state main () {
    $core::start(CHECKS);
    done;
}
