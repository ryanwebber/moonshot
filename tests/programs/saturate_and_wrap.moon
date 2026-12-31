// `saturate(e)` makes the outermost operation of `e` saturate, and `wrap(e)` its outermost `+`
// or `-` wrap, as ones' complement does: neither fails, so there is no alarm.
// expect: TESTW0 = 16383
// expect: TESTW1 = -16383
// expect: TESTW2 = 616
// expect: TESTW3 = -616
// expect: TESTW4 = 16383
// expect: TESTW5 = -16383
// expect: TESTW6 = 16383
// expect: TESTW7 = -16383
// expect: TESTW8 = 16383
// expect: TESTW9 = 16383
// expect: TESTW10 = 16383
// expect: TESTW11 = 16383
// expect: TESTW12 = 16383
// expect: TESTW13 = 16383
// expect: TESTW14 = -16383
// expect: TESTW15 = 100
state main () {
    let a: int = 16000;
    let b: int = 1000;
    let z: int = 0;
    let d: dp<B1> = 1.5;
    let big: int = 1000;
    $tests::set_raw(slot: 0, value: saturate(a + b));
    $tests::set_raw(slot: 1, value: saturate(-a - b));
    // 17000 loses the carry out of the top bit, 2^14: 616.
    $tests::set_raw(slot: 2, value: wrap(a + b));
    $tests::set_raw(slot: 3, value: wrap(-a - b));
    let q: int = saturate(b / z);
    $tests::set_raw(slot: 4, value: q);
    $tests::set_raw(slot: 5, value: saturate((-b / z) as int));
    $tests::set_raw(slot: 6, value: saturate((b / 3) as sp<B1>));
    $tests::set_raw(slot: 7, value: saturate((-big) as sp<B3>));
    $tests::set_raw(slot: 8, value: saturate(d + d));
    $tests::set_raw(slot: 10, value: saturate(d as sp<B0>));
    // Only the outermost operation: the inner sum still passes its check.
    $tests::set_raw(slot: 11, value: saturate(a + one() + b));
    $tests::set_raw(slot: 12, value: saturate(big as sp<B3>));
    // A product saturates into the type of its place.
    let p: int = saturate(a * b);
    $tests::set_raw(slot: 13, value: p);
    let n: int = saturate(-a * b);
    $tests::set_raw(slot: 14, value: n);
    let s: Small = saturate(b * b);
    $tests::set_raw(slot: 15, value: s);
    done;
}

type Small = int in 0..100;

sub one() -> int {
    return 1;
}
