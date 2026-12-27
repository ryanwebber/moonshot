// sp arithmetic: a sum takes the larger scale, shifting the other operand; `-` and `abs` keep
// the type; `as` shifts, dropping bits towards zero. An sp<Bk>'s unit is 2^(k-14).
// expect: TESTW0 = -256
// expect: TESTW1 = 2816
// expect: TESTW2 = -5120
// expect: TESTW3 = 1536
// expect: TESTW4 = -12288
// expect: TESTW5 = 640
// expect: TESTW6 = -1
// expect: TESTW7 = 1
state main () [] {
    let a: sp<B3> = 2.5;
    let b: sp<B5> = -3.0;
    let c: sp<B0> = 0.375;
    $tests::set_raw(slot: 0, value: a + b);
    $tests::set_raw(slot: 1, value: a - b);
    $tests::set_raw(slot: 2, value: -a);
    $tests::set_raw(slot: 3, value: abs(b));
    $tests::set_raw(slot: 4, value: b as sp<B2>);
    $tests::set_raw(slot: 5, value: a as sp<B6>);
    $tests::set_raw(slot: 6, value: (-c) as sp<B12>);
    $tests::set_raw(slot: 7, value: c as sp<B12>);
    done;
}
