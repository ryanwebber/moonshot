// A `goto` whose arguments don't meet the state's `requires` runs its `else` instead, and the
// state isn't entered: nothing is saved for it.
// expect: TESTW0 = 0
// expect: TESTW1 = 12
sub rate_is_negative(rate: int) -> bool {
    return rate < 0;
}

state main () {
    let r = 5;
    goto descent(alt: 100, rate: r) else {
        goto hold(alt: 100 + r + 7);
    }
}

state descent (alt: int, rate: int) requires { rate_is_negative(rate: rate) } {
    $tests::set_raw(slot: 0, value: alt);
    done;
}

state hold (alt: int) {
    $tests::set_raw(slot: 1, value: alt - 100);
    done;
}
