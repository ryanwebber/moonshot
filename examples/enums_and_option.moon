// expect: ASSRTVAL = 6401
//
// Enums, Option and match.
//
// An `enum` is a closed set of named values, one word, numbered in order. `Option<T>` is a value
// that may be missing, such as a radar reading that's stale or never came. `match` takes a
// value apart: its arms are tried in order, `_` matches anything, and it must be exhaustive, so
// an Option's `None` can't be forgotten. `match` is an expression, and each arm's value converts
// to the first arm's type.
//
// An Option of an enum or a `bool` takes one word, using a value no variant is for `None`; an
// Option of a number takes the number's words and one more.

enum Phase { Braking, Approach, Terminal, Landed }

type Altitude = sp<B14, m>;         // SCALED AT B14: whole metres

// The phase for an altitude, as P63, P64 and P66 hand over.
sub phase_for(h: Altitude) -> Phase {
    if h > 2_000.0m {
        return Phase::Braking;
    } else if h > 150.0m {
        return Phase::Approach;
    } else if h > 0.0m {
        return Phase::Terminal;
    }
    return Phase::Landed;
}

// The landing radar's altitude, if it has a lock: above about 15 km it has none yet.
sub radar(h: Altitude) -> Option<Altitude> {
    if h > 15_000.0m {
        return None;
    }
    return Some(h);
}

// The altitude to steer by: the radar's when there is one, otherwise the inertial estimate.
sub best_altitude(inertial: Altitude, radar: Option<Altitude>) -> Altitude {
    return match radar {
        Some(h) => h,
        None => inertial,
    };
}

// The P-number of the program that flies each phase.
sub program(p: Phase) -> int {
    return match p {
        Phase::Braking => 63,
        Phase::Approach => 64,
        _ => 66,                        // Terminal, and Landed
    };
}

state main () [] {
    // High up: no radar yet, so the inertial altitude is used.
    let high = best_altitude(inertial: 16_000.0m, radar: radar(h: 16_000.0m));
    // Lower: the radar has locked on and reads 3 m less.
    let low = best_altitude(inertial: 1_003.0m, radar: radar(h: 1_000.0m));

    // A statement match, with block arms, on an enum.
    var flags: int = 0;
    match phase_for(h: high) {
        Phase::Braking => { flags = flags + 1; }
        _ => { alarm(0o1); }
    }
    let p = phase_for(h: low);
    if p != Phase::Approach {
        alarm(0o2);
    }

    if low != 1_000.0m {
        alarm(0o3);
    }
    // 6401: P64 is flying, and the high altitude was in braking.
    $tests::exit_with(value: (program(p: p) * 100) as int + flags);
    done;
}
