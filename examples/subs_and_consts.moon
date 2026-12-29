// expect: ASSRTVAL = 1600
//
// Subs and constants.
//
// A `sub` is a subroutine with typed parameters and, if it returns something, a typed result.
// Arguments are always named at the call, in any order, and all of them are required; they're
// evaluated left to right as written. A sub runs to completion, and can't call itself, directly
// or through others: the AGC has no stack, so each sub's parameters and locals have their own
// fixed place in erasable memory.
//
// A `const` has a type and a value the compiler works out, and is folded into every use, so it
// takes no memory of its own. It may name another constant, even one declared after it, and an
// `int` constant is how an alarm code gets a name. Declarations at the top level can come in
// any order.
//
// A program starts at `state main`. Until its own jobs run (phase 4 step 2), it's the only state a
// program needs, and it ends with `done`. `$tests::exit_with` reports a result to the test.

type Thrust = sp<B16, N>;           // SCALED AT B16: steps of 4 N

const MAX_THRUST: Thrust = 43_000.0N;          // the descent engine at full throttle, about
const MIN_THRUST: Thrust = 4_300.0N;           // and at its lowest throttle: a tenth of full
const HOVER: Thrust = LM_WEIGHT;               // named before what it names
const LM_WEIGHT: Thrust = 12_800.0N;           // a 7,900 kg LM in lunar gravity, about

const ALM_THROTTLE_LIMIT: int = 0o4011;

// The throttle setting for a thrust, as a whole percentage of full.
sub percent(of: Thrust, full: Thrust) -> int {
    let fraction: sp<B0> = of / full;
    return (fraction * 100) as int;
}

// The thrust to command, given what guidance asks for. Out of the engine's range is an alarm
// of the program's own, and the nearest end of the range.
sub limit(request: Thrust, lo: Thrust, hi: Thrust) -> Thrust {
    if request > hi {
        alarm(ALM_THROTTLE_LIMIT);
        return hi;
    }
    if request < lo {
        alarm(ALM_THROTTLE_LIMIT);
        return lo;
    }
    return request;
}

state main () {
    // The same call with its arguments in two orders.
    let a = limit(request: HOVER, lo: MIN_THRUST, hi: MAX_THRUST);
    let b = limit(hi: MAX_THRUST, request: HOVER, lo: MIN_THRUST);
    if a != b or a != 12_800.0N {
        alarm(0o1);
    }

    // Hovering takes 12,800 N of 43,000: 29.77%, which a quotient drops to 29.
    let p = percent(of: a, full: MAX_THRUST);
    if p != 29 {
        alarm(0o2);
    }

    // 12,800 N in 8 N units is 1600.
    $tests::exit_with(value: (a / 8.0N) as int);
    done;
}
