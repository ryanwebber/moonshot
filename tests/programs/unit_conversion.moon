// `as` converts between units of one dimension by multiplying by the factor, rounded to the
// finest `sp` that holds it: 1/100, for `cs` to `s`, is 10486 at B-6, a little over. The product
// truncates into the target as products do, so 250 cs is 2.5 s and 100 m is 328 ft (328.08). A
// factor an `sp` holds exactly, as 100 is for `s` to `cs`, converts exactly. The words: 2.5 s at
// B7 is 2.5 × 128; π/2 at B1 is 12867.96 units, and the constant's rounding gives 12868.
// expect: TESTW0 = 320
// expect: TESTW1 = 150
// expect: TESTW2 = 328
// expect: TESTW3 = 12868
// expect: TESTW4 = 7680
// expect: TESTW5 = -320
// expect: TESTW6 = 16383
// expect: TESTW7 = 2048
// expect: TESTW8 = 320
// expect: TESTW9 = -64
type Step = sp<B2, s> in 0.0s .. 1.0s;
var dt: sp<B14, cs> = 250cs;
var back: sp<B7, s> = 1.5s;
var h: sp<B14, m> = 100.0m;
var a: sp<B9, deg> = 90.0deg;
var long: dp<B14, cs> = 12_000cs;
var late: sp<B14, cs> = 16_000cs;
var tick: sp<B14, cs> = 50cs;
var v: vec<sp<B14, cs>> = [100cs, 250cs, -50cs];
state main () {
    $tests::set_raw(slot: 0, value: dt as sp<B7, s>);
    $tests::set_raw(slot: 1, value: back as sp<B14, cs>);
    $tests::set_raw(slot: 2, value: h as sp<B14, ft>);
    $tests::set_raw(slot: 3, value: a as sp<B1, rad>);
    // 120 s at B8: 120 × 64, as a `dp` from a `dp`.
    $tests::set_raw(slot: 4, value: (long as dp<B8, s>) as sp<B8, s>);
    $tests::set_raw(slot: 5, value: -dt as sp<B7, s>);
    // 160 s doesn't fit B7: it saturates at its largest.
    $tests::set_raw(slot: 6, value: saturate(late as sp<B7, s>));
    // Into a ranged type: 0.5 s at B2 is 0.5 × 4096.
    $tests::set_raw(slot: 7, value: tick as Step);
    // A `vec` converts component by component.
    let k = v as vec<sp<B7, s>>;
    $tests::set_raw(slot: 8, value: k[1]);
    $tests::set_raw(slot: 9, value: k[2]);
    goto $tests::pass;
}
