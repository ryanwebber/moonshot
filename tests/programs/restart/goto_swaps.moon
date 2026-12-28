// A `goto`'s arguments are all worked out from the old parameters before any is saved, so a
// state that goes to itself with two parameters swapped gets them swapped.
// expect: TESTW0 = 2
// expect: TESTW1 = 1
// expect: TESTW2 = 7
// A GOJAM in the middle of the swap's save redoes it from the old values, which it hasn't touched.
// restart-at: pair.save, hit 2
// restart-at: pair.save, hit 2, after 4 cycles
// restart-at: pair.save, hit 2, after 8 cycles
state main () {
    goto pair(a: 1, b: 2, c: 7, swapped: false);
}

state pair (a: int, b: int, c: int, swapped: bool) {
    if swapped {
        $tests::set_raw(slot: 0, value: a);
        $tests::set_raw(slot: 1, value: b);
        $tests::set_raw(slot: 2, value: c);
        done;
    }
    goto pair(a: b, b: a, swapped: true, ..);
}
