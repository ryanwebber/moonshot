// expect: ASSRTVAL = 4321
// A record is its fields' words, one after another: `Body` is 1 + 2 + 1 + 3 = 7 words, with an
// odd count so that copies end on a single word. Fields are read and written in place, and a
// record goes to and comes back from a sub as a copy of all its words.
enum Phase { Braking, Approach, Terminal, Landed }

type Vec2 = { x: int, y: int };
type Body = { id: int, mass: dp<B14>, phase: Phase, at: Pos };
type Pos = { v: Vec2, z: int };

state main () [] {
    var b = Body {
        id: 1,
        mass: 2,
        phase: Phase::Braking,
        at: Pos { v: Vec2 { x: 3, y: 4 }, z: 5 },
    };
    // A nested field, written in place.
    b.at.v.y = 40;
    b.phase = advance(p: b.phase);
    // A whole record copied, then changed: the copy keeps its own words.
    var c = b;
    c.at.z = 50;
    if b.at.z != 5 or c.at.z != 50 or c.at.v.y != 40 {
        alarm(0o1);
    }
    // A literal that reads the record it replaces: every value is read before any field is
    // written.
    var v = Vec2 { x: 1, y: 2 };
    v = Vec2 { x: v.y, y: v.x };
    if v.x != 2 or v.y != 1 {
        alarm(0o2);
    }
    // Records passed to a sub and returned from one.
    let moved = shift(b: c, by: v);
    // 4 thousands from the phase, 3 hundreds from x + y - 43 = 3, 2 tens from z / 25, 1 from id.
    let phase = match moved.phase {
        Phase::Approach => 4,
        _ => 0,
    };
    let tens: int = moved.at.z / 25;
    var total = (phase * 1000) as int;
    total = total + ((moved.at.v.x + moved.at.v.y - 43) * 100) as int;
    total = total + (tens * 10) as int + moved.id;
    if moved.mass != 2 {
        alarm(0o3);
    }
    $tests::exit_with(value: total);
    done;
}

sub advance(p: Phase) -> Phase {
    return match p {
        Phase::Braking => Phase::Approach,
        _ => p,
    };
}

/// `b`, moved by `by` in x and y.
sub shift(b: Body, by: Vec2) -> Body {
    var out = b;
    out.at.v = Vec2 { x: b.at.v.x + by.x, y: b.at.v.y + by.y };
    return out;
}
