// A quotient takes its scale from where it goes, and drops bits towards zero. 2.50048828125 is
// 5121 units of sp<B3> and 0.75 is 6144 of sp<B1>; the product d is 9181953 units of dp<B7>.
// expect: TESTW0 = 13656
// expect: TESTW1 = -13656
// expect: TESTW2 = 896
// expect: TESTW3 = -896
// expect: TESTW4 = 33
// expect: TESTW5 = -33
state main () [] {
    let a: sp<B3> = 2.50048828125;
    let f: sp<B1> = 0.75;
    let g: sp<B3> = 2.5;
    let d: dp<B7> = a * (1.7509765625 as sp<B4>);
    let q: sp<B2> = a / f;
    $tests::set_raw(slot: 0, value: q);
    $tests::set_raw(slot: 1, value: (-a / f) as sp<B2>);
    $tests::set_raw(slot: 2, value: (d / g) as sp<B5>);
    $tests::set_raw(slot: 3, value: (d / -g) as sp<B5>);
    // A constant divisor goes to erasable first: DV reads only erasable.
    let n: int = 100;
    let m: int = n / 3;
    $tests::set_raw(slot: 4, value: m);
    $tests::set_raw(slot: 5, value: (-n / 3) as int);
    done;
}
