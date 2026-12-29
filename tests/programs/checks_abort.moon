// Under `OnError::Abort`, the default, the first failed check ends the program: here a quotient
// that doesn't fit, alarm 03002, so nothing after it runs.
// expect-alarm: 03002
// expect: TESTW0 = 14
// expect: TESTW1 = 0
// expect: TESTW2 = 0
state main () {
    let n: int = 100;
    let d: int = 7;
    $tests::set_raw(slot: 0, value: (n / d) as int);
    $tests::set_raw(slot: 1, value: (n / d) as sp<B3>);
    $tests::set_raw(slot: 2, value: 1000);
    done;
}
