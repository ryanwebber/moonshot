// expect: ASSRTVAL = 4321
// An `Option` of an enum or a `bool` is one word, with `None` a word no payload is; one of a
// number is the number's words and then a tag. Both are built, matched, bound, passed to and
// returned from a sub, and kept in a record's field.
enum Phase { Braking, Approach, Terminal, Landed }

type Gain = dp<B14>;
type Track = { id: int, gain: Option<Gain>, phase: Option<Phase> };

state main () [] {
    // A niche: the last variant, and `None` one past it.
    var p: Option<Phase> = Some(Phase::Landed);
    let last = match p {
        Some(q) => match q {
            Phase::Landed => 1,
            _ => 0,
        },
        None => 0,
    };
    p = None;
    let none = match p {
        None => 1,
        Some(_) => 0,
    };
    if last + none != 2 {
        alarm(0o1);
    }
    // A `bool` payload, and `false` is not `None`.
    let f: Option<bool> = Some(false);
    match f {
        None => { alarm(0o2); }
        Some(b) => { if b { alarm(0o3); } }
    }
    // A tagged number: binding reads the payload, and a match value picks a `None` arm's type
    // from the others.
    var t = Track { id: 1, gain: None, phase: Some(Phase::Approach) };
    let g0: int = match t.gain {
        Some(_) => 9,
        None => 0,
    };
    t.gain = halve(g: Some(6));
    let g = match t.gain {
        Some(v) => v,
        None => 0,
    };
    // 4 thousands from the phase, 3 hundreds from the gain, 2 tens from `first`, 1 from the id.
    let phase = match t.phase {
        Some(q) => advance(p: q),
        None => 0,
    };
    let tens = match first(a: None, b: Some(2)) {
        Some(n) => n,
        None => 0,
    };
    var total = (phase * 1000) as int;
    total = total + (g * 100) as int + (tens * 10) as int + t.id + g0;
    $tests::exit_with(value: total);
    done;
}

/// Half of `g`, if there is one.
sub halve(g: Option<Gain>) -> Option<Gain> {
    return match g {
        Some(v) => Some(v / 2),
        None => None,
    };
}

/// `a` if it has a value, or else `b`.
sub first(a: Option<int>, b: Option<int>) -> Option<int> {
    return match a {
        Some(_) => a,
        None => b,
    };
}

/// 4 for `Approach`, which `main` passes.
sub advance(p: Phase) -> int {
    return match p {
        Phase::Approach => 4,
        _ => 0,
    };
}
