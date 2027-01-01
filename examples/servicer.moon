// world: gravity central, altitude 3000m, velocity 0 20 -5 m/s, mass 7000kg, attitude 0 20 0 deg
// world: pipa-bias 0.4 -0.3 0.5 cm/s2, pipa-scale 300 -200 500 ppm
// expect-world: position TESTW0 TESTW1 TESTW2 m within 12 m, velocity TESTW3 TESTW4 TESTW5 cm/s within 0.15 m/s, at TESTW6 cs
// max-time: 130s
// pad: REFSMMAT = [[0.5, ~0.8660254037844386, 0.0], [~-0.8660254037844386, 0.5, 0.0], [0.0, 0.0, 1.0]]
// pad: sv = StateVector { position: [870_200.0m, ~1_507_230.6127m, 0.0m], velocity: [~-17.3205m/s, 10.0m/s, -5.0m/s], at: 0cs }
// pad: PBIAS = [~0.004m/s2, ~-0.003m/s2, ~0.005m/s2]
// pad: PIPASCF = [~0.0003, ~-0.0002, ~0.0005]
//
// SERVICER's navigation, after Luminary099's SERVICER.agc: READACCS every 2 s, the PIPA
// compensation of IMU_COMPENSATION_PACKAGE.agc's 1/PIPA, and the average-G integration of MUNRVG
// in stable-member axes about a spherical Moon.
//
// The test: the ground loads the state vector in a reference frame turned 60° from the stable
// member, and the PIPAs' biases and scale-factor errors. FLY burns the engine for two minutes
// (10 000 N, 13 000 N from 1 min); the world's PIPAs have the errors the pad says, and its
// Moon is round. At the last pass the estimate is within 12 m and 0.15 m/s of the world (about
// 4-8 m and 0.02-0.09 m/s measured: whole-metre words, 2 s steps, the PIPAs' whole pulses). With
// the compensation zeroed it is ~57 m and ~0.87 m/s off, so the bounds show 1/PIPA works.

type Position = vec<dp<B24, m>>;           // ±16 777 km, to 1/16 m: Luminary's lunar R
type Velocity = vec<dp<B13, m/s>>;         // ±8192 m/s
type Gravity  = vec<dp<B2, m/s2>>;          // two of them summed stay under 4 m/s2
type Step     = sp<B2, s>;                  // the time between two passes
type DeltaV   = dp<B8, m/s>;                // one axis's velocity change over a pass

// The state vector the ground loads, in the reference frame (Luminary's RN, VN and the time).
type StateVector = { position: Position, velocity: Velocity, at: time };

pad var REFSMMAT: mat<dp<B1>>;              // the reference frame to stable-member axes
pad var sv: StateVector;
pad var PBIAS: vec<sp<B-5, m/s2>>;          // PBIASX-Z: each PIPA's bias
pad var PIPASCF: vec<sp<B-9>>;              // PIPASCFX-Z: each PIPA's scale-factor error

const KPIP: dp<B-6, m/s> = ~0.01m/s;        // a PIPA pulse
const MU: dp<B43, m3/s2> = ~4_902_777_900_000.0m3/s2;   // the Moon's GM
const MOON_R: dp<B24, m> = 1_737_400.0m;    // the world's flat ground, from the centre

// Navigation's state, in stable-member axes about the Moon's centre: position, velocity, the
// gravity at the position, and the PIPA counts and time it's valid at.
type Nav = { r: Position, v: Velocity, g: Gravity, pipas: vec<int>, at: time };

sub elapsed(from: time, to: time) -> Step {
    return saturate(wrap(to - from) as Step);
}

// Gravity at `r`: GM / |r|^2 towards the Moon's centre.
sub gravity(r: Position) -> Gravity {
    let d = abs(r);
    let gm: dp<B22, m2/s2> = MU / d;
    let g: dp<B2, m/s2> = gm / d;
    return -((unit(r) * g) as Gravity);
}

// The pulses a PIPA counted from `before` to `now`. A counter at +16383 overflows to +0
// (yaAGC's CounterPINC, as the AGC), and −16383 to −0, losing 2^14 from the difference; Luminary
// zeroes the PIPAs at each read, the stdlib reads without zeroing, so the 2^14 goes back here.
// Fewer than 8192 pulses a pass is 80 m/s in 2 s.
sub counted(now: int, before: int) -> int {
    let d = wrap(now - before);
    if d > 8191 {
        return d - 16383 - 1;
    } else if d < -8191 {
        return d + 16383 + 1;
    }
    return d;
}

// 1/PIPA: an axis's pulses, less their scale-factor error and the bias over the time.
sub compensate(pulses: int, scale: sp<B-9>, bias: sp<B-5, m/s2>, dt: Step) -> DeltaV {
    let dv = KPIP * pulses;
    return (dv + dv * scale - bias * dt) as DeltaV;
}

// Navigation's state: SERVICER's alone to write.
var nav: Nav = Nav {
    r: [0.0m, 0.0m, 0.0m], v: [0.0m/s, 0.0m/s, 0.0m/s], g: [0.0m/s2, 0.0m/s2, 0.0m/s2],
    pipas: [0, 0, 0], at: 0cs,
};

// Average-G: `nav` over `dt`, with the velocity change `dv` the PIPAs sensed, to the counts
// `pipas` at `at`.
sub advance(dv: Velocity, dt: Step, pipas: vec<int>, at: time) -> Nav {
    // A dp over a number is DV's sp quotient, so halve the time instead.
    let n = nav;
    let half: Step = dt / 2;
    let r = (n.r + (n.v + dv * 0.5 + n.g * half) * dt) as Position;
    let g = gravity(r: r);
    let v = (n.v + dv + (n.g + g) * half) as Velocity;
    return Nav { r: r, v: v, g: g, pipas: pipas, at: at };
}

// READACCS and CALCRVG: read the PIPAs, compensate their counts and integrate up to them.
sub navigate() -> Nav {
    let n = nav;
    let p = $pipa::read();
    let dt = elapsed(from: n.at, to: p.at);
    let dv: Velocity = [
        compensate(pulses: counted(now: p.x, before: n.pipas[0]), scale: PIPASCF[0], bias: PBIAS[0], dt: dt),
        compensate(pulses: counted(now: p.y, before: n.pipas[1]), scale: PIPASCF[1], bias: PBIAS[1], dt: dt),
        compensate(pulses: counted(now: p.z, before: n.pipas[2]), scale: PIPASCF[2], bias: PBIAS[2], dt: dt),
    ];
    return advance(dv: dv, dt: dt, pipas: [p.x, p.y, p.z], at: p.at);
}

// Coasting: gravity alone, from `nav` to `to`.
sub coast(to: time) -> Nav {
    let zero: Velocity = [0.0m/s, 0.0m/s, 0.0m/s];
    let n = nav;
    return advance(dv: zero, dt: elapsed(from: n.at, to: to), pipas: n.pipas, at: to);
}

// The pad load's state vector, in stable-member axes, with the PIPAs' counts now.
sub loaded() -> Nav {
    let r = (REFSMMAT * sv.position) as Position;
    let p = $pipa::read();
    return Nav { r: r, v: (REFSMMAT * sv.velocity) as Velocity, g: gravity(r: r), pipas: [p.x, p.y, p.z], at: sv.at };
}

job SERVICER (priority: 20, period: 200cs) {
    // The pad load, coasted to the first PIPA reading.
    state start () {
        nav = loaded();
        let now = $clock::now();
        nav = coast(to: now);
        goto wait_until(time: now + 200cs) then goto pass(due: now + 200cs);
    }
}

state pass (due: time) {
    nav = navigate();
    if due >= 12_050cs {
        goto report;
    }
    goto wait_until(time: due + 200cs) then goto pass(due: due + 200cs);
}

// ── The flight, for the test: the engine at a fixed thrust, raised at 1 min, off at 2 ───────

job FLY (priority: 18) {
    state start () {
        $dps::engine_on();
        $dps::set_thrust(value: 10_000.0N);
        goto wait_until(time: 6_000cs) then goto raise;
    }
}

state raise () {
    $dps::set_thrust(value: 13_000.0N);
    goto wait_until(time: 12_000cs) then goto cut_off;
}

state cut_off () {
    $dps::engine_off();
    done;
}

program P63 (number: 63) { SERVICER, FLY }

// ── The check ───────────────────────────────────────────────────────────────

// Past two minutes, the engine off, the last pass's estimate and its time: for the
// `expect-world:` line to compare with the world's truth then.
state report () {
    let n = nav;
    $tests::set_raw(slot: 0, value: saturate(((n.r[0] - MOON_R) / 1m) as int));
    $tests::set_raw(slot: 1, value: saturate((n.r[1] / 1m) as int));
    $tests::set_raw(slot: 2, value: saturate((n.r[2] / 1m) as int));
    $tests::set_raw(slot: 3, value: saturate((n.v[0] * 100 / 1m/s) as int));
    $tests::set_raw(slot: 4, value: saturate((n.v[1] * 100 / 1m/s) as int));
    $tests::set_raw(slot: 5, value: saturate((n.v[2] * 100 / 1m/s) as int));
    $tests::set_raw(slot: 6, value: saturate((n.at / 1cs) as int));
    goto $tests::pass;
}

state main () {
    goto $program::select(next: P63);
}
