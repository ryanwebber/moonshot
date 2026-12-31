// `dp / dp` runs on the interpreter (`DLOAD`, `DDV`, `STORE`): the quotient is a `dp` at the scale
// it goes to, within a few units of its last bit of the exact one (agc::interp::DDV_ERROR). Its
// divisor is the state's own words, a sub's parameter, or a module-level `var`, which is copied to
// the workspace first; a divisor whose upper word is 0 divides too.
// expect: TESTW0 = 8192
// expect: TESTW1 = 0
// expect: TESTW2 = -8192
// expect: TESTW3 = 0
// expect: TESTW4 = -3510
// expect: TESTW5 = -14043
// expect: TESTW6 = 10922
// expect: TESTW7 = 10922
// expect: TESTW8 = 1365
// expect: TESTW9 = 5461
var gain: dp<B1> = 1.5;

sub ratio(x: dp<B2>) -> dp<B3> {
    return x / gain;
}

state main () {
    let a: dp<B3> = 2.5;
    let b: dp<B1> = 1.25;
    let q: dp<B2> = a / b;
    $tests::set_raw(slot: 0, value: q);
    $tests::set_raw(slot: 2, value: (-a / b) as dp<B2>);
    let x: dp<B0> = ~0.3;
    let y: dp<B0> = ~-0.7;
    $tests::set_raw(slot: 4, value: (x / y) as dp<B1>);
    let t: dp<B0> = 0.00000095367431640625;
    let u: dp<B0> = 0.000001430511474609375;
    $tests::set_raw(slot: 6, value: (t / u) as dp<B0>);
    $tests::set_raw(slot: 8, value: ratio(x: 1.0));
    done;
}
