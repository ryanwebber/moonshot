// expect: ASSRTVAL = 105
//
// Units: a type can carry one, as `sp<B9, m/s>`. Units multiply and divide with their values,
// must agree under `+`, `-` and comparisons, and cost nothing at run time: they're a check the
// compiler makes, not code. The named units are the ones AGC programs need: m, ft, nmi; cs, ms,
// s, mct; kg, N, Hz; rev, rad, deg.
//
// This program works out how long the descent engine must burn to take off some velocity.

type Velocity = sp<B9, m/s>;      // SCALED AT B9
type Thrust   = sp<B16, N>;       // SCALED AT B16: +-65,536 N in steps of 4 N
type Mass     = sp<B15, kg>;      // SCALED AT B15: up to 32,768 kg in steps of 2 kg
type Accel    = sp<B4, m/s2>;     // SCALED AT B4
type Burn     = sp<B9, s>;        // SCALED AT B9: up to 512 s in steps of 1/32 s

// F = m a, so a = F / m. N / kg is m/s2, and the compiler works that out: N is kg*m/s2.
sub acceleration(f: Thrust, m: Mass) -> Accel {
    return f / m;
}

// How long at acceleration `a` to change velocity by `dv`: m/s / (m/s2) is s.
sub burn_time(dv: Velocity, a: Accel) -> Burn {
    return dv / a;
}

state main () {
    // A literal's unit is written straight after the number, with no space.
    let f: Thrust = 10_000.0N;
    let m: Mass = 8_000.0kg;
    let a = acceleration(f: f, m: m);          // 1.25 m/s2

    let t = burn_time(dv: 13.125m/s, a: a);    // 10.5 s

    // Comparisons need the same unit too: `t > 10` is an error whose help says to write `10.0s`.
    if t <= 10s {
        alarm(0o1);
    }

    // The AGC counts time in centiseconds. A literal converts exactly to its place's unit, so
    // 2s here is 200 cs. A value converts with `as`, which multiplies by the factor: 1/100 from
    // cs to s, rounded to an `sp` constant, with the product truncated into the target.
    let settle: sp<B14, cs> = 2s;
    if settle != 200cs {
        alarm(0o2);
    }
    if settle as sp<B9, s> != 2s {
        alarm(0o4);
    }

    // Angles are dimensionless but keep their name. CDU angles are fractions of a revolution;
    // the crew saw degrees. A literal in degrees converts exactly: 90deg is a quarter turn.
    let yaw: sp<B0, rev> = 90deg;
    if yaw != 0.25rev {
        alarm(0o3);
    }

    // `as` drops a unit, or attaches one to a plain number: 10.5 s is 105 tenths.
    $tests::exit_with(value: (t * 10) as int);
    done;
}
