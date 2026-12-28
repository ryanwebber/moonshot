// A plain `goto` needs no `else` when range analysis proves the `requires` holds: from the types
// of the arguments, constants, or a branch that bounds them.
// expect: TESTW0 = 3
// expect: TESTW1 = -8
type Sink = int in -50..-1;

state main () {
    goto count(n: 3, total: 0);
}

// `n > 0` holds for the constant 3, and for `n - 1` only under the `if`, which range analysis
// follows.
state count (n: int, total: int) requires { n > 0 } {
    if n > 1 {
        goto count(n: n - 1, total: total + 1);
    }
    let rate: Sink = -8;
    goto descent(rate: rate, steps: total + 1);
}

// The type of `rate` proves it negative wherever it comes from.
state descent (rate: Sink, steps: int) requires { rate < 0 } {
    $tests::set_raw(slot: 0, value: steps);
    $tests::set_raw(slot: 1, value: rate);
    done;
}
