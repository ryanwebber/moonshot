// expect: ASSRTVAL = 99
//
// Control flow: if, for, and while with a bound.
//
// Flight software must finish on time, so every loop in moonshot is bounded. A `for` runs over
// a constant range, inclusive at both ends. A `while` declares `bound N`: at most N times
// round, and if the bound runs out while the condition still holds, its `else` block runs
// (without one, it's a failed check, alarm 03005). A loop that should go on for ever, such as a
// guidance cycle, is a state that goes to itself, not a `while`. There's no `break` or
// `continue`, and no recursion.
//
// `match` is also an expression (examples/enums_and_option.moon); `if` is a statement.

type Altitude = sp<B14, m>;

const ALM_NO_CONVERGE: int = 0o4001;

// The whole square root of n, by Newton's method, starting from n. It converges in a handful of
// steps for any int; the bound says how many it may take, and the `else` what to do if not.
sub isqrt(n: int in 1..16_383) -> int {
    var x: int = n;
    var next = newton_step(x: x, n: n);
    while next < x bound 16 {
        x = next;
        next = newton_step(x: x, n: n);
    } else {
        alarm(ALM_NO_CONVERGE);
    }
    return x;
}

// The next guess after x: the mean of x and n / x. A quotient takes its scale from where it
// goes, here a whole number.
sub newton_step(x: int, n: int) -> int {
    let q: int = n / x;
    return (x + q) / 2;
}

// The descent's speed limit for the altitude: tighter as the LM gets lower.
sub rate_limit(h: Altitude) -> sp<B9, m/s> {
    if h > 1_000.0m {
        return 20.0m/s;
    } else if h > 100.0m {
        return 5.0m/s;
    }
    return 1.0m/s;
}

state main () [] {
    // A sum over a for loop: 1 + 2 + ... + 10.
    var sum: int = 0;
    for i in 1..10 {
        sum = sum + i;
    }

    // The limits in the three altitude bands: 20 + 5 + 1 = 26.
    let limits = rate_limit(h: 1_500.0m) + rate_limit(h: 500.0m) + rate_limit(h: 50.0m);
    if limits != 26.0m/s or sum != 55 {
        alarm(0o1);
    }

    // 99.99 drops to 99: like a quotient, the root rounds towards zero.
    $tests::exit_with(value: isqrt(n: 9_999));
    done;
}
