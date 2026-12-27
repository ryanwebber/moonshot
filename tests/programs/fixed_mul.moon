// A product is exact: two sps make a dp at the sum of their scales, and a dp times an sp keeps a
// dp's resolution, dropping bits towards zero. A dp<Bk>'s lower word's unit is 2^(k-28).
// 2.50048828125 is 5121 units of sp<B3>, 1.7509765625 is 1793 of sp<B4>, 0.75 is 6144 of sp<B1>.
// expect: TESTW0 = 560
// expect: TESTW1 = 6913
// expect: TESTW2 = -560
// expect: TESTW3 = -6913
// expect: TESTW4 = 210
// expect: TESTW5 = 2592
// expect: TESTW6 = -210
// expect: TESTW7 = -2592
// expect: TESTW8 = 4608
// expect: TESTW9 = 0
// expect: TESTW10 = 11520
// expect: TESTW11 = 0
state main () [] {
    let a: sp<B3> = 2.50048828125;
    let b: sp<B4> = 1.7509765625;
    let f: sp<B1> = 0.75;
    let d: dp<B7> = a * b;
    $tests::set_raw(slot: 0, value: d);
    $tests::set_raw(slot: 2, value: a * -b);
    $tests::set_raw(slot: 4, value: d * f);
    $tests::set_raw(slot: 6, value: (-f) * d);
    // The product is in d's own words: its scale is d's when f is at B0.
    let g: sp<B0> = 0.375;
    var h: dp<B0> = f as dp<B0>;
    h = h * g;
    $tests::set_raw(slot: 8, value: h);
    // Literals with no type are the smallest sp that holds them: sp<B4> and sp<B5>, so 360 is a
    // dp<B9>.
    $tests::set_raw(slot: 10, value: 12 * 30);
    done;
}
