// expect: ASSRTVAL = 642
//
// Literals: exact, or rounded where you can see it.
//
// A numeric literal is an exact decimal until it gets a type from where it's used: what it's
// assigned to, the other side of `+`, `-` or a comparison, or the parameter it's passed to. It
// must then be exactly a value of that type. Fixed point holds sums of halves, quarters,
// eighths and so on, so 0.5 and 0.375 are exact and 0.1 never is.
//
// Writing `~` in front of a literal accepts the nearest value. The rounding is then visible in
// the source, where it happens; without the `~` it's an error (E0209) naming the two values
// either side. A `~` on a literal that's already exact is a warning (W0003).

type Rate = sp<B9, m/s>;          // SCALED AT B9: steps of 1/32 m/s

// Luminary's alarm codes are octal, and so are moonshot's: 0o1202 is the famous
// "executive overflow, no core sets" of Apollo 11's descent.
const ALM_EXEC_OVERFLOW: int = 0o1202;

state main () [] {
    // Underscores group digits. 15_000.0m is exact in any metre type wide enough.
    let ceiling: dp<B24, m> = 15_000.0m;

    // A Rate steps by 1/32 m/s: -1.5 is exact, 0.1 falls between 0.09375 and 0.125.
    let descent: Rate = -1.5m/s;
    let dead_band: Rate = ~0.1m/s;          // 0.09375 m/s, three steps
    if dead_band != 0.09375m/s {
        alarm(0o1);
    }

    // The same 0.1 at a finer scale is still inexact, just closer: B0 steps by 1/16384.
    let gain: sp<B0> = ~0.1;                // 1638/16384, 0.09997...

    // In `*` and `/` a literal with nothing to take a type from gets the smallest single
    // precision scale that holds it: 3 is an sp<B2> here. So a bare 0.1 in a product needs a
    // `~` too.
    let tripled = (descent * 3) as Rate;    // -4.5 m/s
    let damped = (gain * ~0.1) as sp<B0>;   // about 0.01
    if tripled != -4.5m/s or damped > gain {
        alarm(0o2);
    }

    // `let n = 3` with nothing but a whole-number literal is an `int`, sp<B14>.
    let n = 3;
    if ceiling < 14_999.0m or n != 3 {
        alarm(0o3);
    }
    $tests::exit_with(value: ALM_EXEC_OVERFLOW);   // 642
    done;
}
