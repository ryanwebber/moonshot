// `as` between sp and dp shifts by the difference of the scales, dropping bits towards zero.
// d is 9181953 units of dp<B7> (560, 6913), a is 5121 units of sp<B3>, f is 0.75 at sp<B1>.
// expect: TESTW0 = 560
// expect: TESTW1 = 70
// expect: TESTW2 = 8966
// expect: TESTW3 = -8966
// expect: TESTW4 = 40
// expect: TESTW5 = 128
// expect: TESTW6 = 12288
// expect: TESTW7 = 0
// expect: TESTW8 = 0
// expect: TESTW9 = 560
// expect: TESTW10 = 140
// expect: TESTW11 = -35
// expect: TESTW12 = 0
// expect: TESTW13 = 35
// expect: TESTW14 = 400
// expect: TESTW15 = 0
state main () [] {
    let a: sp<B3> = 2.50048828125;
    let f: sp<B1> = 0.75;
    let d: dp<B7> = a * (1.7509765625 as sp<B4>);
    $tests::set_raw(slot: 0, value: d as sp<B7>);
    $tests::set_raw(slot: 1, value: d as sp<B10>);
    $tests::set_raw(slot: 2, value: d as sp<B3>);
    $tests::set_raw(slot: 3, value: (-d) as sp<B3>);
    $tests::set_raw(slot: 4, value: a as dp<B10>);
    $tests::set_raw(slot: 6, value: f as dp<B0>);
    // Right by 14 or more: the upper word becomes the lower one.
    $tests::set_raw(slot: 8, value: d as dp<B21>);
    // Left by 14 or more: the lower word becomes the upper one.
    $tests::set_raw(slot: 10, value: (d as dp<B23>) as sp<B9>);
    $tests::set_raw(slot: 11, value: ((-d) as dp<B25>) as sp<B11>);
    $tests::set_raw(slot: 12, value: d as dp<B25>);
    let n: int = 100;
    $tests::set_raw(slot: 14, value: (n as dp<B28>) as dp<B12>);
    done;
}
