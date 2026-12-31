// expect-alarm: 03001 04002 04002
// expect: ASSRTVAL = 511
//
// Checks and alarms: what happens when arithmetic doesn't fit.
//
// Every `+`, `-`, division and narrowing `as` is checked unless the compiler proves it can't
// fail. A failed check raises an alarm in the 030 block (03001 overflow, 03002 a quotient that
// doesn't fit, 03003 divide by zero, 03004 a narrowing `as`, 03005 a `while` out of bound), and
// then the job's `on_error` decides. Under `OnError::Abort`, the default, the program ends; under
// `OnError::Restart` the computer restarts and the job runs its state again. Under
// `OnError::Continue`, which this program's CHECKS job asks for, the alarm is recorded and the
// job carries on with what `saturate` would have given.
//
// Where a particular failure wants handling of its own, it's written where the arithmetic is:
//   - `saturate(e)`: the outermost operation of `e` saturates at its type's limits instead of
//     failing. The normal choice in a control law; Luminary's DAP did it by hand. A product
//     can't fail, but its conversion into a place can: `saturate(a * b)` saturates it there.
//   - `wrap(e)`: the outermost `+` or `-` wraps, as ones' complement does. For counters that
//     are meant to, such as the PIPA counts.
//   - `check(cond, alarm: code)`: a safety check of the program's own.
//   - `alarm(code)`: record a code and go on, whatever `on_error` says. DSKY V05 N09 shows the
//     first alarm, the second and the most recent, which `FAILREG` keeps.

type Rate = sp<B9, m/s>;            // SCALED AT B9: up to 511.97 m/s

const ALM_RADAR_DATA_BAD: int = 0o4002;     // codes of the program's own: not 0, 011, 012 or 030

// A count of pulses that is meant to wrap, as the AGC's PIPA counters do.
sub count_pulses(count: int, pulses: int) -> int {
    return wrap(count + pulses);
}

// Velocity plus an increment, held at the type's limit if it would overflow.
sub add_velocity(v: Rate, dv: Rate) -> Rate {
    return saturate(v + dv);
}

// Velocity times a gain, held at the type's limit: the product, at B10, saturates into the Rate
// it's returned as.
sub scale_velocity(v: Rate, gain: sp<B1>) -> Rate {
    return saturate(v * gain);
}

// Velocity plus an increment, checked: under `Continue` an overflow raises 03001 and gives the
// same saturated value.
sub add_velocity_checked(v: Rate, dv: Rate) -> Rate {
    return v + dv;
}

// The landing radar's altitude is checked before it's used.
sub accept_radar(h: sp<B14, m>) {
    check(h > 0.0m, alarm: ALM_RADAR_DATA_BAD);
}

// A job of its own, so that a failed check records its alarm and goes on.
job CHECKS (priority: 10, on_error: OnError::Continue) {
    state start () {
        // 16380 and 10 more is past the 16383 a word holds: the overflow is dropped, leaving 6.
        let count = count_pulses(count: 16_380, pulses: 10);
        if count != 6 {
            alarm(0o4001);
        }

        let held = add_velocity(v: 500.0m/s, dv: 20.0m/s);        // 511.96875: no alarm
        let failed = add_velocity_checked(v: 500.0m/s, dv: 20.0m/s);   // alarm 03001, then the same
        if held != failed {
            alarm(0o4003);
        }
        if scale_velocity(v: 400.0m/s, gain: 1.5) != held {      // 600 m/s: held, no alarm
            alarm(0o4004);
        }

        // This radar reading is bad: alarm 4002, and under `Continue` the job goes on.
        accept_radar(h: -5.0m);
        // And recorded again, outright: it's now the most recent.
        alarm(ALM_RADAR_DATA_BAD);

        $tests::exit_with(value: (held as sp<B14>) as int);
        done;
    }
}

state main () {
    $core::start(CHECKS);
    done;
}
