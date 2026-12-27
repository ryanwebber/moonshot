// expect: ASSRTVAL = 1234
// An `enum` is one word, its variants numbered in order. `match` tests its arms in order; the
// last one needs no test, since the `match` is exhaustive.
enum Phase { Braking, Approach, Terminal, Landed }

state main () [] {
    var p = Phase::Braking;
    var total = 0;
    for i in 0..3 {
        total = (total * 10) as int + digit(p: p);
        p = next(p: p);
    }
    // `==` on a variant, a statement `match` with a block arm, and one on a `bool`.
    if p == Phase::Landed {
        match p == Phase::Landed {
            true => { total = total + 0; }
            false => alarm(0o1),
        }
    } else {
        alarm(0o2);
    }
    // 4 * (0.75 + 0.25) = 4.
    total = total + ((gain(p: Phase::Braking, small: 0.5) + gain(p: Phase::Landed, small: 0.25)) * 4) as int - 4;
    $tests::exit_with(value: total);
    done;
}

/// 1, 2, 3, 4: a value `match` whose arms are literals takes its type from them.
sub digit(p: Phase) -> int {
    return match p {
        Phase::Braking => 1,
        Phase::Approach => 2,
        Phase::Terminal => 3,
        _ => 4,
    };
}

/// A literal arm takes the other arms' type, `sp<B1>`, which widens to the return type.
sub gain(p: Phase, small: sp<B1>) -> sp<B3> {
    return match p {
        Phase::Braking => 0.75,
        _ => small,
    };
}

sub next(p: Phase) -> Phase {
    let after = match p {
        Phase::Braking => Phase::Approach,
        Phase::Approach => Phase::Terminal,
        Phase::Terminal => Phase::Landed,
        Phase::Landed => Phase::Landed,
    };
    return after;
}
