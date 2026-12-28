// A `goto` whose arguments meet the state's `requires` enters it, and its `else` doesn't run.
// The check calls a sub, which range analysis can't see through, so the `else` is needed.
// expect: TESTW0 = 97
// expect: TESTW1 = 0
sub rate_is_negative(rate: int) -> bool {
    return rate < 0;
}

state main () {
    let r = -3;
    goto descent(alt: 100, rate: r) else {
        goto hold(alt: 100);
    }
}

state descent (alt: int, rate: int) requires { rate_is_negative(rate: rate) } {
    $tests::set_raw(slot: 0, value: alt + rate);
    done;
}

state hold (alt: int) {
    $tests::set_raw(slot: 1, value: alt);
    done;
}
