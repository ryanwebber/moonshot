// Under `on_error: OnError::Continue`, a failed check records its alarm and the operation gives what
// `saturate` would: the largest value of the result's sign. FAILREG keeps the first two codes
// and the most recent, with bit 15 set once there have been more than three.
// expect-alarm: 03001 03001 43002
// expect: TESTW0 = 16383
// expect: TESTW1 = -16383
// expect: TESTW2 = 16383
// expect: TESTW3 = 16383
// expect: TESTW4 = 16383
// expect: TESTW5 = -16383
// expect: TESTW6 = 16383
// expect: TESTW7 = 16383
// expect: TESTW8 = -16383
// expect: TESTW9 = 16383
// expect: TESTW10 = -16383
// expect: TESTW11 = 16383
// expect: TESTW12 = -16383
// expect: TESTW13 = 16383
// A job of its own, so that a failed check records its alarm and goes on.
job CHECKS (priority: 10, on_error: OnError::Continue) {
    state start () {
        let a: int = 16000;
        let b: int = 1000;
        let z: int = 0;
        let d: dp<B1> = 1.5;
        let big: int = 1000;
        // Overflow: 03001.
        $tests::set_raw(slot: 0, value: a + b);
        $tests::set_raw(slot: 1, value: -a - b);
        $tests::set_raw(slot: 2, value: d + d);
        // Division by zero, 03003: the dividend's sign, + for zero.
        $tests::set_raw(slot: 4, value: (b / z) as int);
        $tests::set_raw(slot: 5, value: (-b / z) as int);
        $tests::set_raw(slot: 6, value: (z / z) as int);
        // A quotient that doesn't fit, 03002.
        $tests::set_raw(slot: 7, value: (b / 3) as sp<B1>);
        $tests::set_raw(slot: 8, value: (-b / 3) as sp<B1>);
        // A narrowing `as` that loses range, 03004.
        $tests::set_raw(slot: 9, value: big as sp<B3>);
        $tests::set_raw(slot: 10, value: (-big) as sp<B3>);
        $tests::set_raw(slot: 11, value: d as sp<B0>);
        $tests::set_raw(slot: 12, value: (-d) as sp<B0>);
        // `saturate` reaches only the outer `as`, which can't fail: the division is still checked.
        $tests::set_raw(slot: 13, value: saturate(((b / 3) as sp<B1>) as sp<B1>));
        done;
    }
}

state main () {
    $core::start(CHECKS);
    done;
}
