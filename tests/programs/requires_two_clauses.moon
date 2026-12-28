// A `requires` may list several conditions, which must all hold. A `goto` is proven when each
// one is, by range analysis or by an `if` that tests that one: here the first is proven by a
// constant, and the second needs the `else`, or the `if` around a later `goto`.
// expect: TESTW0 = 5
// expect: TESTW1 = 31
sub descending(rate: int) -> bool {
    return rate < 0;
}

state main () {
    let r = 4;
    // `alt > 0` holds for 30, but `descending(rate: 4)` doesn't: the `else` runs.
    goto window(alt: 30, rate: r, tries: 0) else {
        goto retry(rate: r - 9);
    }
}

state retry (rate: int) {
    $tests::set_raw(slot: 0, value: rate + 10);
    // The `if` proves the second, range analysis the first: no `else`.
    if descending(rate: rate) {
        goto window(alt: 30, rate: rate, tries: 1);
    }
    done;
}

state window (
    alt: int,
    rate: int,
    tries: int,
) requires {
    alt > 0,
    descending(rate: rate),
} {
    $tests::set_raw(slot: 1, value: alt + tries);
    done;
}
