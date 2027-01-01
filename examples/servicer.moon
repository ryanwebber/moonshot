// world: gravity central, altitude 3000m, velocity 0 20 -5 m/s, mass 7000kg, attitude 0 20 0 deg, antenna 1
// world: pipa-bias 0.4 -0.3 0.5 cm/s2, pipa-scale 300 -200 500 ppm
// expect-world: position TESTW0 TESTW1 TESTW2 m within 15 m, velocity TESTW3 TESTW4 TESTW5 cm/s within 0.4 m/s, at TESTW6 cs
// max-time: 70s
// pad: REFSMMAT = [[0.5, ~0.8660254037844386, 0.0], [~-0.8660254037844386, 0.5, 0.0], [0.0, 0.0, 1.0]]
// pad: sv = StateVector { position: [~870_382.88m, ~1_507_547.3702m, 0.0m], velocity: [~-18.8205m/s, ~7.4019m/s, -5.0m/s], at: 0cs }
// pad: PBIAS = [~0.004m/s2, ~-0.003m/s2, ~0.005m/s2]
// pad: PIPASCF = [~0.0003, ~-0.0002, ~0.0005]
//
// SERVICER's navigation, after Luminary099's SERVICER.agc: READACCS every 2 s, the PIPA
// compensation of IMU_COMPENSATION_PACKAGE.agc's 1/PIPA, the average-G integration of MUNRVG
// in stable-member axes about a spherical Moon, and the landing radar's updates of the altitude
// and the velocity (POSUPDAT and VELUPDAT), weighted and tested as Luminary does.
//
// Simpler than Luminary: the radar's constants are consts, not pad loads (Apollo 11's values);
// no Doppler correction of the range; the gravity isn't recomputed after an update; a velocity
// reading is compared with the estimate interpolated in a line between two passes; the beams
// come X, Y, Z in turn, each read a second after its request, a range and a velocity a pass;
// the altitude is the estimate's above a sphere against the radar's above the ground beneath;
// high gate, where the altitude test starts, is at 30 s for the test.
//
// The test: the ground loads the state vector in a reference frame turned 60° from the stable
// member, and the PIPAs' biases and scale-factor errors. The state vector is wrong, as it is at
// PDI: 1200 ft (366 m) too high and sinking 3 m/s that the LM isn't. FLY burns the engine for a
// minute (10 000 N, 13 000 N from 30 s); the world's PIPAs have the errors the pad says, and its
// Moon is round. The radar's readings bring the estimate to the world: at the pass at 60 s it is
// within 15 m and 0.4 m/s of it (it was 11 m and 0.26 m/s; the altitude within 5 m, the rest
// downrange, which the radar doesn't measure, from the velocity's error before the velocity
// came in). Without the radar it is 366 m and 3 m/s off.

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

// Through sp<B14, cs> first: a dp<B28, cs> times 0.01 s/cs would keep dp<B22, s>, whose last bit
// is 1/64 s, and lose up to that every pass.
sub elapsed(from: time, to: time) -> Step {
    return saturate(saturate(wrap(to - from) as sp<B14, cs>) as Step);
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

// The velocity and its time the pass before: `navigate` keeps it, for VELUPDAT to interpolate.
type Was = { v: Velocity, at: time };
var was: Was = Was { v: [0.0m/s, 0.0m/s, 0.0m/s], at: 0cs };

// Working memory: SERVICER's job must fit a switched erasable bank (256 words), and a sub's
// words stack on those of every body that calls it, so the navigation is split into siblings
// that each write `nav` and return, not one chain of big subs passing records up.

// Average-G, first half: `nav` over `dt`, with the velocity change `dv` the PIPAs sensed, to the
// counts `pipas` at `at`, with the gravity at the old position only. `settle` adds the new one.
sub advance(dv: Velocity, dt: Step, pipas: vec<int>, at: time) {
    // A dp over a number is DV's sp quotient, so halve the time instead.
    let n = nav;
    let half: Step = dt / 2;
    nav = Nav {
        r: (n.r + (n.v + dv * 0.5 + n.g * half) * dt) as Position,
        v: (n.v + dv + n.g * half) as Velocity,
        g: n.g, pipas: pipas, at: at,
    };
}

// Average-G, second half: the gravity at the new position, and `half` a pass of it.
sub settle(half: Step) {
    let n = nav;
    let g = gravity(r: n.r);
    nav = Nav { r: n.r, v: (n.v + g * half) as Velocity, g: g, pipas: n.pipas, at: n.at };
}

sub integrate(dv: Velocity, dt: Step, pipas: vec<int>, at: time) {
    advance(dv: dv, dt: dt, pipas: pipas, at: at);
    settle(half: dt / 2);
}

// READACCS: the PIPAs' velocity change since `nav`, compensated, and the time it took.
type Sensed = { dv: Velocity, dt: Step, pipas: vec<int>, at: time };

sub sensed() -> Sensed {
    let n = nav;
    was = Was { v: n.v, at: n.at };
    let p = $pipa::read();
    let dt = elapsed(from: n.at, to: p.at);
    let dv: Velocity = [
        compensate(pulses: counted(now: p.x, before: n.pipas[0]), scale: PIPASCF[0], bias: PBIAS[0], dt: dt),
        compensate(pulses: counted(now: p.y, before: n.pipas[1]), scale: PIPASCF[1], bias: PBIAS[1], dt: dt),
        compensate(pulses: counted(now: p.z, before: n.pipas[2]), scale: PIPASCF[2], bias: PBIAS[2], dt: dt),
    ];
    return Sensed { dv: dv, dt: dt, pipas: [p.x, p.y, p.z], at: p.at };
}

// CALCRVG: integrate `nav` up to the PIPAs.
sub navigate() {
    let s = sensed();
    integrate(dv: s.dv, dt: s.dt, pipas: s.pipas, at: s.at);
}

// Coasting: gravity alone, from `nav` to `to`.
sub coast(to: time) {
    let n = nav;
    integrate(dv: [0.0m/s, 0.0m/s, 0.0m/s], dt: elapsed(from: n.at, to: to), pipas: n.pipas, at: to);
}

// The pad load's state vector, in stable-member axes, with the PIPAs' counts now, and the
// gravity there.
sub pad_loaded() {
    let m = REFSMMAT;
    let s = sv;
    let p = $pipa::read();
    nav = Nav {
        r: (m * s.position) as Position, v: (m * s.velocity) as Velocity, g: [0.0m/s2, 0.0m/s2, 0.0m/s2],
        pipas: [p.x, p.y, p.z], at: s.at,
    };
    settle(half: 0.0s);
}

// ── Landing radar incorporation ─────────────────────────────────────────────

// The weights and the reasonableness tests: Apollo 11's pad load (NASSP's Apollo 11 PDI
// scenario: DELQFIX, LRVMAX, LRVF, LRWVZ-LRWVFF in E5 1520-1536, LRHMAX and LRWH in E7 1420-1421).
const DELQFIX: sp<B8, m> = ~60.96m;         // 200 ft
const H_MAX:   dp<B24, m> = 15_240.0m;      // LRHMAX, 50 000 ft: no altitude update above it
const W_H:     sp<B0> = ~0.35;               // LRWH
const V_MAX:   sp<B10, m/s> = ~609.6m/s;    // LRVMAX, 2000 ft/s: no velocity update above it
const V_F:     sp<B10, m/s> = ~60.96m/s;    // LRVF, 200 ft/s: below it, the weight is W_VF
const W_V:     sp<B0> = ~0.3;               // LRWVX-Z
const W_VF:    sp<B0> = ~0.2;               // LRWVFX-Z
const V_TOL:   sp<B2, m/s> = ~2.286m/s;     // 7.5 ft/s
const LR_BELOW: sp<B2, m> = 3.0m;           // the radar, down the LM's −X from its reference

type Beam = vec<dp<B1>>;                    // a unit vector along a beam

// The LR's beams in navigation-base axes, as NASSP's LEM_LR and harness::world turn them with
// the antenna (LRALPHA −6° about X, the antenna tilted 24° at position 1 and 0° at 2; the range
// beam 20.38° from the antenna's −X towards its −Z): Luminary's HBEAMNB and VXBEAMNB-VZBEAMNB.
sub range_beam(antenna: $lr::Antenna) -> Beam {
    if antenna == $lr::Antenna::One {
        return [~-0.714717, ~-0.073109, ~-0.695582];
    }
    return [~-0.937404, ~-0.036401, ~-0.346337];
}

sub velocity_beam(antenna: $lr::Antenna, beam: $lr::Beam) -> Beam {
    if beam == $lr::Beam::VelY {
        return [0.0, ~0.994522, ~-0.104528];
    }
    if antenna == $lr::Antenna::One {
        if beam == $lr::Beam::VelX {
            return [~0.913545, ~0.042516, ~0.404508];
        }
        return [~-0.406737, ~0.095492, ~0.908541];
    }
    if beam == $lr::Beam::VelX {
        return [1.0, 0.0, 0.0];
    }
    return [0.0, ~0.104528, ~0.994522];
}

// The reasonableness tests: an altitude reading `dh` off the estimate `h` is believed within
// DELQFIX + h/8 (Luminary tests it only past high gate), and a velocity reading `dv` off the
// estimate within 7.5 ft/s + |v|/8.
sub altitude_reasonable(dh: dp<B24, m>, h: dp<B24, m>) -> bool {
    return abs(dh) < (DELQFIX + h * 0.125) as dp<B24, m>;
}

sub velocity_reasonable(dv: dp<B15, m/s>, speed: dp<B13, m/s>) -> bool {
    return abs(dv) < (V_TOL + speed * 0.125) as dp<B15, m/s>;
}

// The last readings the LR job heard, with their clocks and CDUs: LRREAD's alone to write.
var range_in: Option<$lr::Range> = None;
var velocity_in: Option<$lr::Velocity> = None;

// The clocks of the last readings SERVICER took in, so it takes each once: SERVICER's to write.
// A reading comes in up to a second after the radar made it, maybe past the pass it fell in, so
// a new one is any newer than the last, not one between two passes.
var range_heard: time = 0cs;
var velocity_heard: time = 0cs;

// A reading turned to stable-member axes by the CDUs it was made at. A range reading is where
// the beam meets the ground from the LM's reference, less the radar's offset down the LM's −X:
// the altitude is its component along the vertical. A velocity reading is its beam's direction
// and the speed along it.
type Slant = { reach: vec<dp<B17, m>>, at: time };
type Along = { beam: vec<dp<B2>>, speed: dp<B14, m/s>, at: time };

// The range reading SERVICER hasn't taken in yet, if there's one, in stable-member axes.
sub new_range() -> Option<Slant> {
    var out: Option<Slant> = None;
    match range_in {
        Some(m) => {
            if m.at > range_heard {
                range_heard = m.at;
                let smnb = $att::smnb(cdus: m.cdus);
                let beam = transpose(smnb) * range_beam(antenna: m.antenna);
                out = Some(Slant { reach: (smnb[0] * LR_BELOW - beam * (m.ft as dp<B17, m>)) as vec<dp<B17, m>>, at: m.at });
            }
        }
        None => {}
    }
    return out;
}

sub new_velocity() -> Option<Along> {
    var out: Option<Along> = None;
    match velocity_in {
        Some(m) => {
            if m.at > velocity_heard {
                velocity_heard = m.at;
                let beam = transpose($att::smnb(cdus: m.cdus)) * velocity_beam(antenna: m.antenna, beam: m.beam);
                out = Some(Along { beam: beam, speed: m.fps as dp<B14, m/s>, at: m.at });
            }
        }
        None => {}
    }
    return out;
}

// POSUPDAT: the altitude reading `m`, against the estimate's altitude at the reading's time (`r`
// and `v` at `at`), moves `r` along the vertical by W_H (1 − h / H_MAX) of the difference.
// `gate`: past high gate, where Luminary first tests it.
sub altitude_update(m: Slant, r: Position, v: Velocity, at: time, gate: bool) -> Position {
    let up = unit(r);
    let h = abs(r) - MOON_R;
    if h >= H_MAX {
        return r;
    }
    // The estimate at the reading, back along the vertical rate.
    let estimate = h + dot(up, v) * elapsed(from: at, to: m.at);
    let dh = saturate((dot(m.reach, up) - estimate) as dp<B24, m>);
    if gate and not altitude_reasonable(dh: dh, h: h) {
        return r;
    }
    let w: sp<B0> = saturate((W_H - W_H * saturate((h / H_MAX) as sp<B1>)) as sp<B0>);
    return (r + up * (dh * w)) as Position;
}

// VELUPDAT: the velocity reading `m` along its beam, against the estimate's along it at the
// reading's time (`v` at `at`, and `was`, the pass before's, in a line), moves `v` along the
// beam by the weight: W_VF below V_F, W_V (1 − |v| / V_MAX) up to V_MAX, none above it.
sub velocity_update(m: Along, v: Velocity, at: time) -> Velocity {
    let before = was;
    let now = dot(m.beam, v);
    let earlier = dot(m.beam, before.v);
    // The reading is at most 3 s old, a pass 2 s long.
    let back: sp<B2> = saturate(elapsed(from: at, to: m.at) / elapsed(from: before.at, to: at));
    let estimate = now + (now - earlier) * back;
    let dv = saturate((m.speed - estimate) as dp<B15, m/s>);
    let speed = abs(v);
    if not velocity_reasonable(dv: dv, speed: speed) or speed >= V_MAX {
        return v;
    }
    var w: sp<B0> = W_VF;
    if speed >= V_F {
        w = saturate((W_V - W_V * saturate((speed / V_MAX) as sp<B1>)) as sp<B0>);
    }
    return (v + m.beam * (dv * w)) as Velocity;
}

// `nav` with the LR's new readings in. `pass` turns each to stable-member axes, in a sub beside
// these, not under them, so the attitude matrix's words and the update's overlay.
sub correct_altitude(reading: Option<Slant>, gate: bool) {
    match reading {
        Some(m) => {
            let n = nav;
            nav = Nav { r: altitude_update(m: m, r: n.r, v: n.v, at: n.at, gate: gate), v: n.v, g: n.g, pipas: n.pipas, at: n.at };
        }
        None => {}
    }
}

sub correct_velocity(reading: Option<Along>) {
    match reading {
        Some(m) => {
            let n = nav;
            nav = Nav { r: n.r, v: velocity_update(m: m, v: n.v, at: n.at), g: n.g, pipas: n.pipas, at: n.at };
        }
        None => {}
    }
}

const HIGH_GATE: time = 3_000cs;            // for the test: past it, the altitude is tested

job SERVICER (priority: 20, period: 200cs) {
    // The pad load, coasted to the first PIPA reading.
    state start () {
        pad_loaded();
        let now = $clock::now();
        coast(to: now);
        goto wait_until(time: now + 200cs) then goto pass(due: now + 200cs);
    }
}

// READACCS, then POSUPDAT and VELUPDAT with the readings that are new. Luminary recomputes the
// gravity after moving the position (MUNGRAV); this keeps the one at the integrated position,
// less than 0.0002 m/s2 off for the ~100 m a first update moves it.
state pass (due: time) {
    navigate();
    correct_altitude(reading: new_range(), gate: due >= HIGH_GATE);
    correct_velocity(reading: new_velocity());
    if due >= 6_000cs {
        goto report;
    }
    goto wait_until(time: due + 200cs) then goto pass(due: due + 200cs);
}
// LRHJOB and LRVJOB: each second, the reading asked for the second before, and a request for
// the next: the range, then a velocity beam, X, Y and Z in turn, so a range and one velocity each
// 2 s pass, as Luminary reads them. A reading lands about 9 cs after its request; one wake a
// second, doing both, keeps the job's load low (the load check counts a wake each least gap).
job LRREAD (priority: 19) {
    state start () {
        $lr::request(beam: $lr::Beam::Range);
        goto wait(for: 100cs) then goto listen(asked: $lr::Beam::Range, next: $lr::Beam::VelX);
    }
}

// `asked` is the beam the last request asked for, `next` the velocity beam to ask for next.
state listen (asked: $lr::Beam, next: $lr::Beam) {
    if asked == $lr::Beam::Range {
        range_in = $lr::range();
        $lr::request(beam: next);
        goto wait(for: 100cs) then goto listen(asked: next, next: next);
    }
    velocity_in = $lr::velocity();
    var after = $lr::Beam::VelX;
    if asked == $lr::Beam::VelX {
        after = $lr::Beam::VelY;
    } else if asked == $lr::Beam::VelY {
        after = $lr::Beam::VelZ;
    }
    $lr::request(beam: $lr::Beam::Range);
    goto wait(for: 100cs) then goto listen(asked: $lr::Beam::Range, next: after);
}

// ── The flight, for the test: the engine at a fixed thrust, raised at 30 s ──────────────────

job FLY (priority: 18) {
    state start () {
        $dps::engine_on();
        $dps::set_thrust(value: 10_000.0N);
        goto wait_until(time: 3_000cs) then goto raise;
    }
}

state raise () {
    $dps::set_thrust(value: 13_000.0N);
    done;
}

program P63 (number: 63) { SERVICER, LRREAD, FLY }

// ── The check ───────────────────────────────────────────────────────────────

// The reasonableness tests at their edges, then the last pass's estimate and its time: for the
// `expect-world:` line to compare with the world's truth then.
state report () {
    $core::stop(LRREAD);
    // 1 km up: 60.96 m + 125 m.
    if not altitude_reasonable(dh: 185.0m, h: 1_000.0m) or altitude_reasonable(dh: -187.0m, h: 1_000.0m) {
        goto $tests::fail(code: 1);
    }
    // At 20 m/s: 2.286 m/s + 2.5 m/s.
    if not velocity_reasonable(dv: -4.75m/s, speed: 20.0m/s) or velocity_reasonable(dv: 4.875m/s, speed: 20.0m/s) {
        goto $tests::fail(code: 2);
    }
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
