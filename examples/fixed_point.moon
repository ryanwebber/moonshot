// expect: ASSRTVAL = 1210
//
// Fixed point: the scale is part of the type.
//
// The AGC has no floating point. A word is a fraction between -1 and +1, and Luminary's
// programmers wrote beside every variable the power of two it was scaled by: "SCALED AT B9"
// means the word holds value / 2^9. Moonshot puts that in the type: `sp<B9>` is one word scaled
// at B9, `dp<B24>` is two words scaled at B24. The compiler then does the shifting Luminary
// did by hand, and refuses arithmetic whose scales don't work.
//
// This program advances the LM's altitude through one 2-second guidance cycle, then halves it.
//
// The halving is a `dp * dp`, which runs on the interpreter, and `moonshot report
// examples/fixed_point.moon` shows how deep its push-down list gets. The interpreter keeps a
// job's intermediate values there, in 34 words of the job's interpreter area, and never checks
// for overflow, so the compiler refuses code that would push past them (E0923). The product
// and the quotient below push nothing:
//
//     Interpreter: 2 regions, deepest push-down 0 of 34 words (examples/fixed_point.moon:68:18 in main)

type Altitude = dp<B24, m>;     // two words, SCALED AT B24: +-16,777 km in steps of 1/16 m
type Rate     = sp<B9, m/s>;    // one word, SCALED AT B9: +-512 m/s in steps of 1/32 m/s
type Accel    = sp<B4, m/s2>;   // one word, SCALED AT B4: +-16 m/s2 in steps of 1/1024 m/s2
type Step     = sp<B2, s>;      // one word, SCALED AT B2: up to 4 s

// The altitude after `dt` at a steady rate.
sub coast(h: Altitude, hdot: Rate, dt: Step) -> Altitude {
    // An sp times an sp is the exact double-length product, MP's A and L, at the sum of the
    // scales: Rate * Step is a dp<B11, m>. Adding it to a dp<B24, m> shifts it to B24 first.
    return h + hdot * dt;
}

// The rate after `dt` at a steady acceleration.
sub accelerate(hdot: Rate, a: Accel, dt: Step) -> Rate {
    // Accel * Step is a dp<B6, m/s>; `as Rate` takes it down to one word at B9. Narrowing is
    // written, never implicit: here it can't lose range (B6 fits in B9), so the `as` is free.
    return hdot + (a * dt) as Rate;
}

state main () {
    let h0: Altitude = 1_250.0m;
    let hdot0: Rate = -20.0m/s;
    let g: Accel = -1.625m/s2;         // lunar gravity, about: 1.625 is exactly 1664 steps
    let dt: Step = 2.0s;

    // Over 2 s at -20 m/s the LM falls 40 m, and gravity adds 3.25 m/s of descent.
    let h1 = coast(h: h0, hdot: hdot0, dt: dt);
    let hdot1 = accelerate(hdot: hdot0, a: g, dt: dt);

    // A quotient's scale comes from where it goes: this divides straight into a whole number
    // of seconds, as Luminary chose its quotients by shifting the dividend first.
    let t_go: sp<B14, s> = h1 / -hdot1;

    // 1210 m / 23.25 m/s is 52.04 s, and a quotient drops its bits towards zero.
    if t_go != 52.0s {
        alarm(0o1);
    }
    // Into a dp the same quotient keeps 14 more bits: two DVs, the second dividing the
    // first's remainder. It is still truncated toward zero, 52.04296875 s of 52.0430107...
    let t_fine: dp<B14, s> = h1 / -hdot1;
    if t_fine != 52.04296875s {
        alarm(0o4);
    }
    // A dp times a dp is too long for basic code: it runs on the interpreter, Luminary's DMP,
    // which keeps the top two words of the product, truncated toward zero. A job that does this
    // gets a bigger slot for the interpreter's state.
    let half: dp<B1> = 0.5;
    let h_half = h1 * half;            // a dp<B25, m>
    if h_half != 605.0m {
        alarm(0o2);
    }
    // A dp divided by a dp is the interpreter's DDV: a dp quotient at the scale it goes to,
    // within a few units of its last bit of the exact one, so compare it with a margin.
    let fraction: dp<B1> = h_half / h1;
    if fraction < 0.4998779296875 {
        alarm(0o3);
    }
    if fraction > 0.5001220703125 {
        alarm(0o3);
    }
    let metres = (h1 as sp<B14, m>) as int;
    $tests::exit_with(value: metres);
    done;
}
