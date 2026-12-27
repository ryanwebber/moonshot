// expect: ASSRTVAL = 1140
//
// Records: values that belong together.
//
// A record is declared with `type` and a list of named fields. Its words are its fields' words,
// in order, so a record is exactly as big as what it holds. A record is built with every field
// named, as a call's arguments are, in any order; a field is read with `.`, and written whole
// or one field at a time. Records nest, and go to and come back from subs as copies. There are
// no methods, no equality and no recursive records.
//
// Later phases make reads of a shared record untorn as a whole: a position, a velocity and the
// time they're valid at can't be seen half-updated. That's what records are for.

type Altitude = dp<B24, m>;         // SCALED AT B24
type Rate     = sp<B9, m/s>;        // SCALED AT B9
type Mass     = sp<B15, kg>;        // SCALED AT B15

// The vertical part of the LM's state, and when it was valid.
type Vertical = {
    h:    Altitude,
    hdot: Rate,
    at:   sp<B14, s>,       // seconds since the descent began
};

type Lander = {
    vertical: Vertical,
    mass:     Mass,
};

// The state `dt` seconds later at a steady rate. The result is a new record; `s` is a copy.
sub propagate(s: Vertical, dt: sp<B4, s>) -> Vertical {
    return Vertical {
        at:   s.at + dt,
        h:    s.h + s.hdot * dt,
        hdot: s.hdot,
    };
}

state main () [] {
    var lm = Lander {
        vertical: Vertical { h: 1_200.0m, hdot: -20.0m/s, at: 100.0s },
        mass:     8_000.0kg,
    };

    // A nested field written in place.
    lm.vertical.hdot = -15.0m/s;

    // A whole record copied: the copy keeps its own words.
    let before = lm;
    lm.vertical = propagate(s: lm.vertical, dt: 4.0s);     // 60 m lower, 4 s later
    lm.mass = lm.mass - 20.0kg;

    if before.vertical.h != 1_200.0m or lm.vertical.at != 104.0s or lm.mass != 7_980.0kg {
        alarm(0o1);
    }
    $tests::exit_with(value: (lm.vertical.h as sp<B14, m>) as int);
    done;
}
