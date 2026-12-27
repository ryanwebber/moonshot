// expect: ASSRTVAL = 60
// Example 16.1 of docs/semantics.md, as written there: a test checks the two are the same.

// A calculation: scales and units are checked; overflow is impossible, saturated or a
// failed check.

type Altitude = dp<B24, m>;
type Rate     = sp<B9, m/s>;
type Seconds  = sp<B14, s>;

enum Phase { Braking, Approach, Terminal }

const ALM_NO_CONVERGE: int = 0o4001;     // an alarm code (10.1)

// Time to reach the ground at the current rate, saturated at 16383 s.
sub time_to_ground(h: Altitude, hdot: Rate) -> Seconds {
    if hdot >= 0.0m/s {
        return 16_383.0s;                    // climbing or level: "never"
    }
    // m / (m/s) = s. The quotient is scaled straight into Seconds (3.1); too big saturates.
    return saturate(h / -hdot);
}

sub classify(h: Altitude) -> Phase {
    if h > 2_000.0m    { return Phase::Braking; }
    else if h > 150.0m { return Phase::Approach; }
    else                { return Phase::Terminal; }
}

// Halve an error until it's small: at most 8 times, and say so if that wasn't enough.
sub settle_error(e0: Rate) -> Rate {
    var e = e0;
    while abs(e) > ~0.1m/s bound 8 {
        e = (e * 0.5) as Rate;                // dp<B9>; range analysis proves it fits: the `as` is free
    } else {
        alarm(ALM_NO_CONVERGE);               // ran out: record it, return what there is
    }
    return e;
}

state main () [] {                            // test program: wrapped in `job main` (8.1)
    let t = time_to_ground(h: 1_200.0m, hdot: -20.0m/s);   // 60 s
    match classify(h: 1_200.0m) {
        Phase::Approach => $tests::exit_with(value: t as int),
        _               => $tests::exit_with(value: -1),
    }
    done;
}
