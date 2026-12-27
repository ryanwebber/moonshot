// Results that just fit pass their checks: no alarm, and the exact result.
// expect: TESTW0 = 16383
// expect: TESTW1 = -16383
// expect: TESTW2 = 16383
// expect: TESTW3 = 16382
// expect: TESTW4 = -16382
// expect: TESTW5 = 8191
// expect: TESTW6 = -8191
// expect: TESTW7 = 0
// expect: TESTW8 = 16383
state main () [] {
    let a: int = 16382;
    let one: int = 1;
    let z: int = 0;
    let d: int = 2;
    let h: dp<B1> = 0.99993896484375;
    $tests::set_raw(slot: 0, value: a + one);
    $tests::set_raw(slot: 1, value: -a - one);
    $tests::set_raw(slot: 2, value: (a + one) - z);
    // Dividends just under the divisor's magnitude after scaling: 16382 / 2 at B13.
    $tests::set_raw(slot: 3, value: (a / d) as sp<B13>);
    $tests::set_raw(slot: 4, value: (-a / d) as sp<B13>);
    $tests::set_raw(slot: 5, value: (a / d) as int);
    $tests::set_raw(slot: 6, value: (-a / d) as int);
    // A zero dividend fits any quotient, and a dp that fits its sp after a shift left passes.
    $tests::set_raw(slot: 7, value: (z / d) as sp<B0>);
    $tests::set_raw(slot: 8, value: h as sp<B0>);
    done;
}
