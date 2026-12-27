// `clamp(x, lo: a, hi: b)` raises `x` to `a` and lowers it to `b`, in `x`'s type. Ends known only
// as the program runs may be out of order: then the result is `hi`.
// expect: TESTW0 = 10
// expect: TESTW1 = 7
// expect: TESTW2 = 20
// expect: TESTW3 = -5
// expect: TESTW4 = 8192
// expect: TESTW5 = -4096
// expect: TESTW6 = 0
// expect: TESTW7 = 0
// expect: TESTW8 = 3
// expect: TESTW9 = 4
// expect: TESTW10 = 9
// expect: TESTW11 = 2
// expect: TESTW12 = 0
// expect: TESTW13 = 12
state main () [] {
    let low: int = 3;
    let mid: int = 7;
    let high: int = 30;
    let neg: int = -100;
    $tests::set_raw(slot: 0, value: clamp(low, lo: 10, hi: 20));
    $tests::set_raw(slot: 1, value: clamp(mid, lo: 0, hi: 20));
    $tests::set_raw(slot: 2, value: clamp(high, lo: 10, hi: 20));
    $tests::set_raw(slot: 3, value: clamp(neg, lo: -5, hi: 5));
    // Literal ends take the value's type.
    let f: sp<B0> = 0.75;
    $tests::set_raw(slot: 4, value: clamp(f, lo: -0.25, hi: 0.5));
    $tests::set_raw(slot: 5, value: clamp(-f, lo: -0.25, hi: 0.5));
    // A dp, with an sp end that widens to it: both its words are 0.
    let d: dp<B1> = -1.5;
    let zero: sp<B1> = 0;
    $tests::set_raw(slot: 6, value: clamp(d, lo: zero, hi: 1));
    // Ends out of order at run time: the result is `hi`, whichever side `x` is on.
    $tests::set_raw(slot: 8, value: clamp(mid, lo: high, hi: low));
    $tests::set_raw(slot: 9, value: clamp(neg, lo: mid, hi: low + 1));
    // The result written back into an end it reads.
    var x: int = 9;
    x = clamp(high, lo: 0, hi: x);
    $tests::set_raw(slot: 10, value: x);
    var y: int = 2;
    y = clamp(neg, lo: y, hi: 50);
    $tests::set_raw(slot: 11, value: y);
    // Through a sub.
    $tests::set_raw(slot: 12, value: limit(v: -3));
    $tests::set_raw(slot: 13, value: limit(v: 12));
    done;
}

sub limit(v: int) -> int {
    return clamp(v, lo: 0, hi: 12);
}
