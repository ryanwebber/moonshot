// `saturate(v * k)` into a `vec` place saturates each component of the product into the place's
// component type.
// expect: TESTW0 = 16383
// expect: TESTW1 = -16383
// expect: TESTW2 = 192
state main () {
    let v: vec<sp<B9, m/s>> = [300.0m/s, -300.0m/s, 3.0m/s];
    let k: sp<B2> = 2.0;
    let w: vec<sp<B9, m/s>> = saturate(v * k);
    $tests::set_raw(slot: 0, value: w[0]);
    $tests::set_raw(slot: 1, value: w[1]);
    $tests::set_raw(slot: 2, value: w[2]);
    done;
}
