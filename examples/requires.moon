// expect: ASSRTVAL = 23
//
// Preconditions: what a state's parameters must meet, and what to do when they don't.
//
// `state descent (…) requires { rate < 0 }` says the descent never runs with a rate
// that isn't downwards. The check runs at each `goto` into the state, on the arguments, before
// anything is saved, so a restart, which runs the state again with what was saved, never meets
// a rate that broke it. `goto descent(…) else { … }` says what to do when the check fails; the
// `else` must leave the state, by `goto` or `done`. A `goto` with no `else` must be proven: by
// the types of its arguments, by range analysis, or by an `if` around it that tests the same
// thing. A proven check compiles to nothing.
//
// Here a descent starts from a sink rate the guidance gives, holds when the rate turns upwards,
// descends again from the hold if it is high enough, and reports the altitude it held at plus the
// steps it took.
type Sink = int in -50..-1;

// A `requires` may call only repeatable subs, such as this one, and sees only the state's
// parameters. Range analysis doesn't look inside a call, so a `goto` into `landed` is proven only
// by an `if` that makes the same call.
sub on_ground(alt: int) -> bool {
    return alt <= 0;
}

// Guidance: the rate for the next step. It goes upwards once the altitude is below 40.
sub next_rate(alt: int, rate: int) -> int {
    if alt < 40 {
        return 3;
    }
    return rate;
}

state main () {
    let sink: Sink = -12;
    // Proven by types: every `Sink` is negative, so no `else` is needed.
    goto descent(alt: 100, rate: sink, steps: 0);
}

// A long header: one parameter a line, then one condition a line, each with a trailing comma.
state descent (
    alt: int,
    rate: int,
    steps: int,
) requires {
    alt > 0,
    rate < 0,
} {
    let rate_next = next_rate(alt: alt, rate: rate);
    let alt_next = alt + rate;
    // Proven by the `if`: it tests the `requires` of `landed` on the same argument.
    if on_ground(alt: alt_next) {
        goto landed(alt: alt_next, steps: steps + 1);
    }
    // Not proven: the guidance can turn the rate upwards, so the `else` holds instead.
    goto descent(alt: alt_next, rate: rate_next, steps: steps + 1) else {
        goto hold(alt: alt_next, steps: steps + 1);
    }
}

state hold (alt: int, steps: int) {
    let rate = alt - 10;
    // Proven by range analysis, which follows the `if`.
    if alt > 0 and rate < 0 {
        goto descent(alt: alt, rate: rate, steps: steps);
    }
    $tests::exit_with(value: alt + steps);
    done;
}

state landed (alt: int, steps: int) requires { on_ground(alt: alt) } {
    $tests::exit_with(value: steps - alt);
    done;
}
