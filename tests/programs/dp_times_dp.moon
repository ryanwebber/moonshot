// `dp * dp` runs on the interpreter (`DLOAD`, `DMP`, `STORE`): the exact product at the sum of the
// scales, truncated toward zero, its two words agreeing in sign. Its operands are the state's own
// words, a sub's parameter, or a module-level `var`, which is copied to the workspace first.
// expect: TESTW0 = -560
// expect: TESTW1 = -0
// expect: TESTW2 = 1474
// expect: TESTW3 = 9175
// expect: TESTW4 = 1720
// expect: TESTW5 = 5242
// expect: TESTW6 = 0
// expect: TESTW7 = 1
// expect: TESTW8 = 3072
// expect: TESTW9 = 0
var gain: dp<B1> = 1.5;

sub scaled(x: dp<B2>) -> dp<B3> {
    return x * gain;
}

state main () {
    let a: dp<B3> = 2.5;
    let b: dp<B4> = -1.75;
    $tests::set_raw(slot: 0, value: a * b);
    let x: dp<B0> = ~0.3;
    let y: dp<B0> = ~-0.7;
    $tests::set_raw(slot: 2, value: x * x);
    $tests::set_raw(slot: 4, value: x * y * -1.0);
    let tiny: dp<B0> = 0.00006103515625;
    $tests::set_raw(slot: 6, value: tiny * tiny);
    $tests::set_raw(slot: 8, value: scaled(x: 1.0));
    done;
}
