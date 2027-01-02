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
//
// Every loop's bound is what WCET charges it: `moonshot report examples/control_flow.moon` shows
// each state's and sub's worst-case time, in MCT, along its longest path. Here `isqrt`'s `while`
// goes round at most its bound, 16 times, and `main`'s `for` 9 (`9 × 19`: 10 values, 9 back edges):
//
//     Timing (MCT; 1 MCT = 11.72 µs):
//       job MAIN
//         state main, dispatched              3057 mct (35.8 ms)  dispatch 156 + 10 + 9 × 21 + 145 + ALARM 49 + 32 + AGREE 20 + 33 + AGREE 20 + 26 + 16 × 139 + 43 + AGREE 20 + 15 + LIMIT 13 + 2 + CHKFAIL 60 (1 ALARM, 35 AGREE, 1 LIMIT, 1 CHKFAIL)
//         state MAIN.start, dispatched         311 mct (3.64 ms)  dispatch 156 + 3 + OWNWORD 21 + 2 + SAVE 54 + 4 + SWRETURN 42 + OWNWORD 29
//       job DSKY
//         state DSKY.start, dispatched        1079 mct (12.6 ms)  dispatch 156 + 16 + PINJKEY 700 + 48 + OWNWORD 21 + 2 + SAVE 54 + 11 + SWRETURN 42 + OWNWORD 29
//         state DSKY.show, dispatched         3348 mct (39.2 ms)  dispatch 156 + 20 + PINSTD 164 + 49 + PINSHOW 2800 + 7 + OWNWORD 21 + 2 + SAVE 54 + 4 + SWRETURN 42 + OWNWORD 29
//         state DSKY.answer, dispatched        448 mct (5.25 ms)  dispatch 156 + 43 + OPERERR 90 + 7 + OWNWORD 21 + 2 + SAVE 54 + 4 + SWRETURN 42 + OWNWORD 29
//         state change_program, dispatched     355 mct (4.16 ms)  dispatch 156 + 12 + OPERERR 90 + 5 + ENDOFJOB 92
//       sub isqrt                             4326 mct (50.7 ms)  18 + LIMIT 13 + 2 + CHKFAIL 60 + 7 + LIMIT 13 + 2 + CHKFAIL 60 + 17 + AGREE 20 + 26 + 16 × 251 + 14 + ALARM 49 + 9 (34 LIMIT, 34 CHKFAIL, 17 AGREE, 1 ALARM)
//       sub newton_step                        222 mct (2.60 ms)  10 + LIMIT 13 + 2 + CHKFAIL 60 + 7 + LIMIT 13 + 2 + CHKFAIL 60 + 17 + AGREE 20 + 18
//       sub rate_limit                          25 mct (0.293 ms)  25
//       sub $tests::exit_with                    8 mct (0.094 ms)  8
//       sub $dsky::standard                    198 mct (2.32 ms)  13 + PINSTD 164 + 21
//       sub $dsky::oper_err                    104 mct (1.22 ms)  9 + OPERERR 90 + 5
//       sub $pinball::next                     739 mct (8.66 ms)  13 + PINJKEY 700 + 26
//       sub $pinball::show                    2820 mct (33.0 ms)  14 + PINSHOW 2800 + 6
//       sub noun                               211 mct (2.47 ms)  17 + PINSTD 164 + 30
//       sub load                                12 mct (0.141 ms)  12
//       sub verb                                12 mct (0.141 ms)  12
//       longest inhibited                      160 mct (1.88 ms), in DSKY.start  1 + OWNWORD 21 + 2 + SAVE 54 + 11 + SWRETURN 42 + OWNWORD 29
//       inhibited, the longest in each:
//         in MAIN.start     153 mct (1.79 ms), 27.1 ms under the rupt lock
//         in DSKY.start     160 mct (1.88 ms), 27.0 ms under the rupt lock
//         in DSKY.show      153 mct (1.79 ms), 27.1 ms under the rupt lock
//         in DSKY.answer    157 mct (1.84 ms), 27.0 ms under the rupt lock
//
// The examples test checks this report is still what the compiler says.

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

state main () {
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
