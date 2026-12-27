// dp sums, differences, negation, abs, shifts, and dp arguments and results. d is 9181953 units
// of dp<B7>, (560, 6913), and b as a dp<B7> is 3672064, (224, 2048). A dp's words always agree
// in sign.
// expect: TESTW0 = 336
// expect: TESTW1 = 4865
// expect: TESTW2 = -336
// expect: TESTW3 = -4865
// expect: TESTW4 = 336
// expect: TESTW5 = 4865
// expect: TESTW6 = -560
// expect: TESTW7 = -6913
// expect: TESTW8 = 17
// expect: TESTW9 = 8408
// expect: TESTW10 = 140
// expect: TESTW11 = 1728
// expect: TESTW12 = 392
// expect: TESTW13 = 4480
// expect: TESTW14 = 0
// expect: TESTW15 = 15384
state main () [] {
    let a: sp<B3> = 2.50048828125;
    let b: sp<B4> = 1.7509765625;
    let d: dp<B7> = a * b;
    let d2: dp<B7> = b as dp<B7>;
    $tests::set_raw(slot: 0, value: d - d2);
    $tests::set_raw(slot: 2, value: d2 - d);
    $tests::set_raw(slot: 4, value: abs(d2 - d));
    $tests::set_raw(slot: 6, value: -d);
    let e: dp<B12> = d as dp<B12>;
    $tests::set_raw(slot: 8, value: e);
    $tests::set_raw(slot: 10, value: e as dp<B9>);
    $tests::set_raw(slot: 12, value: half_sum(x: d, y: b));
    // (1, 5000) - (0, 6000) is (1, -1000) to DAS, and (0, 15384) once its words agree.
    let g: dp<B7> = 0.010196685791015625;
    let h: dp<B7> = 0.00286102294921875;
    $tests::set_raw(slot: 14, value: g - h);
    done;
}

sub half_sum(x: dp<B7>, y: sp<B4>) -> dp<B8> {
    return x + y;
}
