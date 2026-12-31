// A `dp` quotient's checks: a divisor of ±0, both words, fails 03003 and gives the largest `dp` of
// the dividend's sign, + for zero; one that doesn't fit fails 03002 and gives the largest of its
// sign, which is what `DDV` leaves. `saturate` gives the same without the alarm.
// expect-alarm: 03003 03003 43002
// expect: TESTW0 = 16383
// expect: TESTW1 = 16383
// expect: TESTW2 = -16383
// expect: TESTW3 = -16383
// expect: TESTW4 = 16383
// expect: TESTW5 = 16383
// expect: TESTW6 = 16383
// expect: TESTW7 = 16383
// expect: TESTW8 = -16383
// expect: TESTW9 = -16383
// expect: TESTW10 = -16383
// expect: TESTW11 = -16383
job CHECKS (priority: 10, on_error: OnError::Continue) {
    state start () {
        let a: dp<B3> = 2.5;
        let b: dp<B1> = 1.25;
        let z: dp<B1> = 0.0;
        $tests::set_raw(slot: 0, value: (a / z) as dp<B2>);
        $tests::set_raw(slot: 2, value: (-a / z) as dp<B2>);
        $tests::set_raw(slot: 4, value: (z / z) as dp<B2>);
        $tests::set_raw(slot: 6, value: (a / b) as dp<B0>);
        $tests::set_raw(slot: 8, value: (-a / b) as dp<B0>);
        $tests::set_raw(slot: 10, value: saturate((a / -b) as dp<B0>));
        done;
    }
}

state main () {
    $core::start(CHECKS);
    done;
}
