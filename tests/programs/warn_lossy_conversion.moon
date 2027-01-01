// expect: TESTW0 = 8128
// expect: TESTW1 = 8151
// expect: TESTW2 = 8151
// expect: TESTW3 = 8128
// expect: TESTW4 = 8151
// A dp<B28, cs> times 0.01 s/cs is a dp<B22, s>, which counts 1/64 s: 199 cs becomes 1.984 s
// (8128 at B2), finer as the sp<B2, s> it goes to is. That warns (W0009); the rest don't.
state main () {
    let from: time = 1_000cs;
    let to: time = 1_199cs;
    let coarse: sp<B2, s> = wrap(to - from) as sp<B2, s>;
    $tests::set_raw(slot: 0, value: coarse);
    // Narrowed first, in cs: an sp<B9, cs> times 0.01 s/cs is a dp<B3, s>.
    let narrowed: sp<B2, s> = (wrap(to - from) as sp<B9, cs>) as sp<B2, s>;
    $tests::set_raw(slot: 1, value: narrowed);
    // An sp converts through a product finer than itself.
    let gap: sp<B14, cs> = 199cs;
    let single: sp<B2, s> = gap as sp<B2, s>;
    $tests::set_raw(slot: 2, value: single);
    // A target no finer than the product asks for no more than it keeps: 1.984 s again, unwarned.
    let wide: dp<B22, s> = wrap(to - from) as dp<B22, s>;
    $tests::set_raw(slot: 3, value: (saturate(wide as sp<B2, s>)));
    // Into a dp, narrowed as the help says: the dp<B11, s> product is a bit coarser than
    // dp<B10, s>, which is what a dp times an sp always drops, and doesn't warn.
    let tgo: dp<B10, s> = (wrap(to - from) as dp<B17, cs>) as dp<B10, s>;
    $tests::set_raw(slot: 4, value: (saturate(tgo as sp<B2, s>)));
    done;
}
