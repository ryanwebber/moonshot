// A long state header reads well across lines: one parameter a line with a trailing comma, the
// `)` on the line of `requires {`, one condition a line with a trailing comma, and the body's
// `{` on the line of the closing `}`.
// expect: TESTW0 = 42
state main () {
    goto descent(alt: 50, rate: -8);
}

state descent (
    alt: int,
    rate: int,
) requires {
    rate < 0,
} {
    $tests::set_raw(slot: 0, value: alt + rate);
    done;
}
