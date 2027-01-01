// expect: ASSRTVAL = -64
//
// Ranged types, and the checks range analysis removes.
//
// A numeric type can declare a narrower range than its scale allows, with `in lo..hi`. The
// range doesn't change the storage, but it tells the compiler what values can be there. Range
// analysis tracks an interval for every expression, from declared ranges, literals, `clamp`
// and `saturate`, and the conditions on the path (inside `if n > 0`, n is at least 1), and
// leaves out every check it can prove can't fail. So a value is checked once, where it enters
// its range, and is free everywhere after.
//
// `moonshot report examples/ranged_types.moon` lists the checks that remain, and why:
//
//     Checks remaining: 1 (5 removed)
//       examples/ranged_types.moon:57:12 in change_unranged: overflow in `to - from` (alarm 03001)
//         it can be -1023.9375..1023.9375, and `sp<B9>` holds -511.96875..511.96875
//     Erasable: 42 of 592 words, 80 before overlay (−48%): 20 in workspaces, 21 for the scheduler, 0 for vars and their working copies, 1 for tests
//       MAIN: 23 words: 14 in workspaces (states 9 of 9, subs 5 of 21), 9 for the scheduler, 0 for working copies
//       DSKY: 20 words: 11 in workspaces (states 6 of 6, subs 6 of 22), 9 for the scheduler, 0 for working copies
//     Fixed: 381 of 27965 words of code, in 1 bank (05 381); 20 in bank 03 for the tables (136 left), 38 in bank 02 (19 left)
//       bank 05: 381 of 1023: the fresh start 1, MAIN 191 (2 states, 5 subs), DSKY 176 (2 states, 7 subs), constants 10, CADRs 3
//
// Among the five it removed are the same subtraction in `change`, on rates the crew could
// command, and the one in `cmd - 0.5m/s`, whose range fits a Rate. The examples test checks this report is still what the compiler says.

type Rate   = sp<B9, m/s>;                          // SCALED AT B9
type Cmd    = Rate in -10.0m/s .. 1.0m/s;           // P66: what the crew may command
type Clicks = int in -4..4;                         // ROD switch clicks in one pass
type Thrust = sp<B16, N> in 4_500.0N .. 27_000.0N;  // the descent engine's throttling range

// One click of the rate-of-descent switch is a change of 1 ft/s, about 0.3125 m/s here.
const CLICK: Rate = ~0.3048m/s;

// The new commanded rate after the crew's clicks, kept in the range P66 allows. `saturate`
// on an `as` into a ranged type moves a value that's outside to the nearer end, rather than
// failing.
sub rate_of_descent_command(cmd: Cmd, clicks: Clicks) -> Cmd {
    // clicks is -4..4 and CLICK a constant, so the product's range is known: no check.
    let nudge = (clicks * CLICK) as Rate;
    return saturate((cmd + nudge) as Cmd);
}

// A throttle setting from a thrust request, with the engine's limits. `clamp` with constant
// ends gives a value of exactly that range, so it goes into a Thrust without a check.
sub throttle(request: sp<B16, N>) -> Thrust {
    return clamp(request, lo: 4_500.0N, hi: 27_000.0N);
}

// The difference between two rates the crew could command: both are in -10..1, so the
// difference is in -11..11 and can't overflow a Rate. No check.
sub change(from: Cmd, to: Cmd) -> Rate {
    return to - from;
}

// The same on plain Rates: -512..512 minus -512..512 can overflow, so this one is checked.
sub change_unranged(from: Rate, to: Rate) -> Rate {
    return to - from;
}

state main () {
    // The crew clicks down twice, 4 clicks each: -8 m/s, then -9.25, then -10.5, which the
    // saturate holds at the floor, -10 m/s.
    var cmd: Cmd = -8.0m/s;
    cmd = rate_of_descent_command(cmd: cmd, clicks: -4);
    cmd = rate_of_descent_command(cmd: cmd, clicks: -4);
    if cmd != -10.0m/s {
        alarm(0o1);
    }

    // A range can be written in the `as` itself, with no type named: half a metre a second
    // more down is held at the floor.
    let lower = saturate((cmd - 0.5m/s) as Rate in -10.0m/s .. 1.0m/s);
    if lower != -10.0m/s {
        alarm(0o4);
    }

    let t = throttle(request: 40_000.0N);       // more than the engine gives: 27,000 N
    if t != 27_000.0N {
        alarm(0o2);
    }

    // -2 m/s, reported in steps of the Rate, 1/32 m/s.
    let d = change(from: -8.0m/s, to: cmd);
    if change_unranged(from: -8.0m/s, to: cmd) != d {
        alarm(0o3);
    }
    $tests::exit_with(value: (d * 32) as int);
    done;
}
