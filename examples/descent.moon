// A lunar descent, from powered descent initiation (PDI) to P66, after Luminary099's
// BURN_BABY_BURN and LUNAR_LANDING_GUIDANCE_EQUATIONS.agc. P63, braking: ignition at a tenth of
// the thrust, the throttle-up to the fixed throttle point (FTP) 26 s later, the throttle-down once
// guidance asks for less than the engine can throttle to, and every 4 s an attitude command to the
// DAP and a thrust to the throttle; noun 63 shows the altitude and its rate on the DSKY. P64,
// approach, from low gate: the same law aimed at a point 30 m over the site, descending at 1 m/s,
// with noun 64 (the time left to it, the rate, the altitude; no LPD redesignation). P66, rate of
// descent, 4 s short of that point: p66.moon's ROD holds the rate it finds.
//
// The law is simpler than Luminary's quartic: an explicit one, aimed at two targets in turn. At
// `tgo`, the time left to a target (position `rt`, velocity `vt`, about the Moon's centre), the
// acceleration that reaches it with a linear acceleration profile is
//
//     a = (6 (rt - r) / tgo - 4 v - 2 vt) / tgo
//
// and the engine gives `a` less gravity. The braking target is high gate, 2300 m up and 8 km
// short of the site; 20 s before it the approach target takes over, low gate, 150 m up and 600 m
// short, 110 s later. 10 s before low gate GUIDE selects P64 and aims at the site's point, 30 m
// up, at 770 s from ignition; 4 s before it, it selects P66, which doesn't list GUIDE, and ROD
// takes over. The times are from ignition, not re-solved: the ignition point is chosen so that
// they fit.
//
// The programs share the jobs and their words: P63 and P64 list SERVICER, GUIDE and the DAP, so
// GUIDE goes on through the select at low gate with its workspaces; P66 lists SERVICER, ROD and
// the DAP.
//
// The throttle: 4700 N (about 11 %) for the first 26 s, then FTP, the engine's full thrust,
// until the thrust guidance asks for falls below 26 600 N (62 %); from then it commands what
// guidance asks for, between 4700 N and 30 352 N, and goes back to FTP if guidance asks for more
// (Luminary's throttling range, 10 % to 65 %, and FTP above it). The mass falls by the thrust
// over the exhaust velocity.
//
// The attitude: the thrust axis, body X, along the thrust direction `u`, with the outer gimbal
// at zero. Row 0 of SMNB is [cos y cos z, sin z, -sin y cos z], so the middle gimbal is asin u_y,
// near zero for a descent in the stable member's X-Z plane (taken as u_y itself), and the inner
// solves sin y u_x + cos y u_z = 0: two Newton steps from the last command, which moves a fraction
// of a degree a pass.
//
// Simpler than Luminary: no landing radar (so navigation is 2 to 4 m out by the
// handover), no PIPA compensation, no Moon rotation (the site is
// fixed in stable-member axes); the state vector and the site are pad loads in stable-member
// axes; the DAP is p66's attitude hold (tests/programs/dap_hold.moon), with no trim, so the
// test starts the gimbal through the CoG. Guidance is its own job, every 4 s rather than
// Luminary's 2 s: beside the DAP's 10 Hz and SERVICER's 2 s, GUIDE's response can't be shown
// within 2 s (about 3.2 s, `moonshot report`).
//
// This file is the flight program; descent.test.moon is its test side (docs/testing.md).

type Position = vec<dp<B21, m>>;           // ±2097 km, to 1/128 m (see advance)
type Velocity = vec<dp<B11, m/s>>;         // ±2048 m/s
type Gravity  = vec<dp<B2, m/s2>>;
type Accel    = vec<dp<B5, m/s2>>;         // guidance's acceleration, ±32 m/s2
type Dir      = vec<dp<B1>>;               // a unit vector
type Step     = dp<B2, s>;                 // the time between two passes
type DeltaV   = dp<B8, m/s>;
type Tgo      = dp<B10, s>;                // the time left to a target
type Mass     = dp<B15, kg>;
type Thrust   = $dps::Thrust;

// The state vector the ground loads, in stable-member axes about the Moon's centre.
type StateVector = { position: Position, velocity: Velocity, at: time };

pad var sv: StateVector;
pad var RLS: Position;                      // the landing site, in stable-member axes
pad var LEMMASS: Mass;                      // the LM's mass at ignition

const KPIP: dp<B-6, m/s> = ~0.01m/s;        // a PIPA pulse
const MU: dp<B43, m3/s2> = ~4_902_777_900_000.0m3/s2;
const MOON_R: dp<B24, m> = 1_737_400.0m;

// ── Navigation: SERVICER's average-G, as examples/servicer.moon's, without its compensation ──

type Nav = { r: Position, v: Velocity, g: Gravity, pipas: vec<int>, at: time, past: sp<B0, cs> };

// RODCOMP's interval, in whole cs. Through sp<B14, cs> first: a dp<B28, cs> times 0.01 s/cs would
// keep dp<B22, s>, whose last bit is 1/64 s, and lose up to that every pass.
sub elapsed(from: time, to: time) -> sp<B2, s> {
    return saturate(saturate(wrap(to - from) as sp<B14, cs>) as sp<B2, s>);
}

// Navigation's interval, from the two readings' times and `past`s. Not `elapsed`: an sp<B2, s>
// truncates to 0.24 ms, which sub-cs times now reach, and its cs-to-s factor is an sp 2.3e-5 over,
// a relative error in every gravity integral. So the whole cs count as a plain number, times a dp
// 0.01 s, plus the difference of the `past`s.
const CS: dp<B-6, s> = ~0.01s;

sub between(from: time, from_past: sp<B0, cs>, to: time, to_past: sp<B0, cs>) -> Step {
    let n: sp<B14> = saturate((wrap(to - from) / 1cs) as sp<B14>);
    let frac: dp<B-5, s> = ((to_past - from_past) as sp<B1, cs>) as dp<B-5, s>;
    return saturate((CS * n + frac) as Step);
}

// With the reciprocal of |r|, `inv`: multiplies are cheaper than dividing, and advance's noun 63
// reuses it.
sub gravity(r: Position, inv: dp<B-20, 1/m>) -> Gravity {
    let gm: dp<B22, m2/s2> = (MU * inv) as dp<B22, m2/s2>;
    let k: dp<B-18, 1/s2> = (gm * inv * inv) as dp<B-18, 1/s2>;
    return -((r * k) as Gravity);
}

// The pulses a PIPA counted from `before` to `now`, across the counter's overflow.
sub counted(now: int, before: int) -> int {
    let d = wrap(now - before);
    if d > 8191 {
        return d - 16383 - 1;
    } else if d < -8191 {
        return d + 16383 + 1;
    }
    return d;
}

var nav: Nav = Nav {
    r: [0.0m, 0.0m, 0.0m], v: [0.0m/s, 0.0m/s, 0.0m/s], g: [0.0m/s2, 0.0m/s2, 0.0m/s2],
    pipas: [0, 0, 0], at: 0cs, past: 0.0cs,
};

// Noun 63's altitude above the sphere and its rate: SERVICER's to write, in advance.
type N63 = { hdot: dp<B14, m/s>, h: dp<B24, m> };
var n63: N63 = N63 { hdot: 0.0m/s, h: 0.0m };

// Position is B21, not Luminary's B24: each `as Position` drops the increment's bits below the
// last toward zero, and in a steady descent that fraction is nearly the same every pass, so at B24
// (1/16 m) it added up to 24 m over the descent, by code layout. At 1/128 m it adds up to 3.
sub advance(dv: Velocity, dt: Step, pipas: vec<int>, at: time, past: sp<B0, cs>) -> Nav {
    let n = nav;
    let half: Step = dt / 2;
    let r = (n.r + (n.v + dv * 0.5 + n.g * half) * dt) as Position;
    let d = abs(r);
    let inv: dp<B-20, 1/m> = saturate(1.0 / d);
    let g = gravity(r: r, inv: inv);
    let v = (n.v + dv + (n.g + g) * half) as Velocity;
    n63 = N63 { hdot: saturate((dot(r, v) * inv) as dp<B14, m/s>), h: d - MOON_R };
    return Nav { r: r, v: v, g: g, pipas: pipas, at: at, past: past };
}

sub navigate() {
    let n = nav;
    let p = $pipa::read();
    let dv: Velocity = [
        (KPIP * counted(now: p.x, before: n.pipas[0])) as DeltaV,
        (KPIP * counted(now: p.y, before: n.pipas[1])) as DeltaV,
        (KPIP * counted(now: p.z, before: n.pipas[2])) as DeltaV,
    ];
    let dt = between(from: n.at, from_past: n.past, to: p.at, to_past: p.past);
    nav = advance(dv: dv, dt: dt, pipas: [p.x, p.y, p.z], at: p.at, past: p.past);
}

sub loaded() -> Nav {
    let r = sv.position;
    let p = $pipa::read();
    let g = gravity(r: r, inv: saturate(1.0 / abs(r)));
    return Nav { r: r, v: sv.velocity, g: g, pipas: [p.x, p.y, p.z], at: sv.at, past: 0.0cs };
}

job SERVICER (priority: 26, period: 200cs) {
    // The pad load, coasted to the first PIPA reading.
    state start () {
        nav = loaded();
        let now = $clock::now();
        let zero: Velocity = [0.0m/s, 0.0m/s, 0.0m/s];
        let n = nav;
        let dt = between(from: n.at, from_past: 0.0cs, to: now, to_past: 0.0cs);
        nav = advance(dv: zero, dt: dt, pipas: n.pipas, at: now, past: 0.0cs);
        goto wait_until(time: now + 200cs) then goto pass(due: now + 200cs);
    }
}

state pass (due: time) {
    navigate();
    goto wait_until(time: due + 200cs) then goto pass(due: due + 200cs);
}

// ── Guidance ────────────────────────────────────────────────────────────────

// The targets, in the site's frame: up, and downrange along the orbit, from the site.
const HG_UP:   dp<B24, m> = 2_300.0m;
const HG_DOWN: dp<B24, m> = -8_000.0m;
const HG_VUP:  dp<B13, m/s> = -45.0m/s;
const HG_VDOWN: dp<B13, m/s> = 150.0m/s;
const LG_UP:   dp<B24, m> = 150.0m;
const LG_DOWN: dp<B24, m> = -600.0m;
const LG_VUP:  dp<B13, m/s> = -5.0m/s;
const LG_VDOWN: dp<B13, m/s> = 20.0m/s;
const SITE_UP: dp<B24, m> = 30.0m;          // P64's target: over the site
const SITE_VUP: dp<B13, m/s> = -1.0m/s;
const T_BRAKE: time = 60_000cs;             // ignition to high gate
const T_LOW:   time = 71_000cs;             // ignition to low gate
const T_SITE:  time = 77_000cs;             // ignition to P64's target
const SWITCH:  Tgo = 20.0s;                 // to high gate, when the approach target takes over
const LOW_GATE: Tgo = 10.0s;                // to low gate, when P64 takes over
const HANDOVER: Tgo = 4.0s;                 // to P64's target, when P66 takes over

// The throttle.
const F_IGN:  Thrust = 4_700.0N;            // ignition, and the least the engine throttles to
const FTP:    Thrust = 42_900.0N;           // the fixed throttle point
const F_LOW:  Thrust = 26_600.0N;           // below it, guidance throttles
const F_HIGH: Thrust = 30_352.0N;           // the most it throttles to; above it, FTP
const T_UP:   time = 2_600cs;               // ignition to the throttle-up
const VE: sp<B12, m/s> = 3_050.0m/s;        // the DPS's exhaust velocity
const PASS: sp<B3, s> = 4.0s;             // between two guidance passes
const RAD: sp<B0, rev> = ~0.1591549rev;     // a radian

// A target in stable-member axes: position about the Moon's centre, and velocity.
type Target = { r: Position, v: Velocity };
type Targets = { high: Target, low: Target };

// GUIDE's, set at ignition.
var targets: Targets = Targets {
    high: Target { r: [0.0m, 0.0m, 0.0m], v: [0.0m/s, 0.0m/s, 0.0m/s] },
    low: Target { r: [0.0m, 0.0m, 0.0m], v: [0.0m/s, 0.0m/s, 0.0m/s] },
};

// The time left to the target guidance steers to (a gate, or the point over the site): GUIDE's,
// for the downlist.
var ttf: Tgo = 0.0s;

// A target `up` and `down` of the site, in its frame `x` (up) and `z` (downrange).
sub target(x: Dir, z: Dir, up: dp<B24, m>, down: dp<B24, m>, vup: dp<B13, m/s>, vdown: dp<B13, m/s>) -> Target {
    let r = (RLS + (x * up) as Position + (z * down) as Position) as Position;
    return Target { r: r, v: ((x * vup) as Velocity + (z * vdown) as Velocity) as Velocity };
}

// The explicit law: the acceleration the engine gives to reach `t` in `tgo`, less gravity, with
// `k` = 1/tgo, as one divide and then multiplies cost less than dividing each component.
sub law(n: Nav, t: Target, tgo: Tgo) -> Accel {
    let k: dp<B-1, Hz> = saturate(1.0 / tgo);
    let dr: vec<dp<B20, m>> = (t.r - n.r) as vec<dp<B20, m>>;
    let lead: vec<dp<B13, m/s>> = (dr * k) as vec<dp<B13, m/s>>;
    let s: vec<dp<B15, m/s>> = (lead * 6 - n.v * 4 - t.v * 2) as vec<dp<B15, m/s>>;
    let a: Accel = (s * k) as Accel;
    return (a - n.g) as Accel;
}

// The inner gimbal angle that puts body X along `u`, a Newton step from `y`: sin y u_x + cos y
// u_z is zero there, and cos y u_x - sin y u_z positive.
sub inner(y: Angle, ux: sp<B1>, uz: sp<B1>) -> Angle {
    let sy = sin(y);
    let cy = cos(y);
    let s: sp<B1> = (sy * ux + cy * uz) as sp<B1>;
    let c: sp<B1> = (cy * ux - sy * uz) as sp<B1>;
    if c < 0.0 {
        return wrap(wrap(y + 0.25rev) + 0.25rev);
    }
    return wrap(y - saturate((s * RAD) as Angle));
}

// The attitude command for thrust along `a`.
sub attitude(a: Accel, y: Angle) -> Cdus {
    let u = unit(a);
    let ux: sp<B1> = u[0] as sp<B1>;
    let uz: sp<B1> = u[2] as sp<B1>;
    let once = inner(y: y, ux: ux, uz: uz);
    return Cdus { x: 0.0rev, y: inner(y: once, ux: ux, uz: uz), z: saturate(((u[1] as sp<B1>) * RAD) as Angle) };
}

// What the DAP works from besides the attitude: the gimbal-to-body elements, and the jets the
// crew's isolation valves leave.
sub for_dap() {
    gp = $att::gimbal_to_body(cdus: $imu::cdus());
    let open = $rcs::open();
    jets5 = open.ch5;
    jets6 = open.ch6;
}

// The throttle: `want` is what guidance asks for, `ftp` whether the engine is at FTP.
sub throttled(want: Thrust, ftp: bool) -> bool {
    if ftp {
        return want >= F_LOW;
    }
    return want > F_HIGH;
}

// The throttle's range, 4700 N to 30 352 N: what's commanded for `want` below FTP.
sub ranged(want: Thrust) -> Thrust {
    if want < F_IGN {
        return F_IGN;
    } else if want > F_HIGH {
        return F_HIGH;
    }
    return want;
}

// The thrust for `want`, `since` ignition, with the engine at FTP last pass if `ftp`: 4700 N
// until the throttle-up, when it goes to FTP and noun 63 shows; then FTP or the throttle's range.
// The engine is at FTP after it just when the thrust is FTP.
sub thrust_for(want: Thrust, ftp: bool, since: time) -> Thrust {
    if since < T_UP {
        return F_IGN;
    }
    if not ftp and since < T_UP + 400cs {
        $dsky::display(verb: 16, noun: 63);
        return FTP;
    }
    if throttled(want: want, ftp: ftp) {
        return FTP;
    }
    return ranged(want: want);
}

job GUIDE (priority: 25, period: 400cs) {
    // Ignition, holding the attitude the LM has, at 4700 N. The site's frame, up through the
    // site and downrange along the orbit, gives the targets in stable-member axes.
    state start () {
        let now = $clock::now();
        $dps::engine_on();
        $dps::set_thrust(value: F_IGN);
        commanded = $imu::cdus();
        for_dap();
        let n = nav;
        let x = unit(RLS);
        let z = unit(cross(cross(unit(n.r), unit(n.v)), x));
        targets = Targets { high: target(x: x, z: z, up: HG_UP, down: HG_DOWN, vup: HG_VUP, vdown: HG_VDOWN), low: targets.low };
        goto aim_low(x: x, z: z, ignition: now);
    }
}

// Low gate's target, in a state of its own so that neither run of GUIDE's start is long: the
// longest is what SERVICER's wake may wait behind, and the Night Watchman bounds it (E1010).
state aim_low (x: Dir, z: Dir, ignition: time) {
    targets = Targets { high: targets.high, low: target(x: x, z: z, up: LG_UP, down: LG_DOWN, vup: LG_VUP, vdown: LG_VDOWN) };
    goto wait_until(time: ignition + 220cs) then goto steer(ignition: ignition, mass: LEMMASS, ftp: false, f: F_IGN, due: ignition + 220cs);
}

// Every 4 s, a little after a SERVICER pass: the law towards high gate, then low gate; the
// attitude to the DAP; the thrust to the throttle. `f` is the thrust commanded last pass.
state steer (ignition: time, mass: Mass, ftp: bool, f: Thrust, due: time) {
    let n = nav;
    let m = saturate(mass - ((f / VE) as sp<B5, kg/s>) * PASS);
    let braking: Tgo = (wrap(ignition + T_BRAKE - n.at) as dp<B17, cs>) as Tgo;
    var a: Accel = [0.0m/s2, 0.0m/s2, 0.0m/s2];
    if braking >= SWITCH {
        ttf = braking;
        a = law(n: n, t: targets.high, tgo: braking);
    } else {
        let low: Tgo = (wrap(ignition + T_LOW - n.at) as dp<B17, cs>) as Tgo;
        if low < LOW_GATE {
            goto low_gate(ignition: ignition, mass: mass, f: f, due: due);
        }
        ttf = low;
        a = law(n: n, t: targets.low, tgo: low);
    }
    commanded = attitude(a: a, y: commanded.y);
    for_dap();
    let thrust = thrust_for(want: saturate(m * abs(a)), ftp: ftp, since: wrap(n.at - ignition));
    let full = thrust == FTP;
    $dps::set_thrust(value: thrust);
    goto wait_until(time: due + 400cs) then goto steer(ignition: ignition, mass: m, ftp: full, f: thrust, due: due + 400cs);
}

// ── P64: the approach ───────────────────────────────────────────────────────

// P64's display, noun 64's R1: the seconds left to the target over the site. Luminary shows the
// LPD's time and angle there; there's no redesignation here, so no angle.
var left: int = 0;                        // GUIDE's

// P66's start, at the handover: the mass, and the site's up in sp, for ROD's vertical rate.
type Up = { x: sp<B1>, y: sp<B1>, z: sp<B1> };
type Handover = { mass: Mass, up: Up };
// P64's target, over the site, set at low gate rather than with the others so that GUIDE's start
// stays short: it's the longest run SERVICER's wake may wait behind.
var site: Target = Target { r: [0.0m, 0.0m, 0.0m], v: [0.0m/s, 0.0m/s, 0.0m/s] };   // GUIDE's

var handover: Handover = Handover { mass: 0.0kg, up: Up { x: 0.0, y: 0.0, z: 0.0 } };   // GUIDE's

// Low gate: P64, which lists GUIDE, so GUIDE goes on, into the approach next pass. Its own
// state, off the passes' cycle, so the load check charges its select once a start of GUIDE;
// and a pass without the law, so that no wake of GUIDE runs more than a pass's law or passes
// both selects (the load check charges a wake one activation's selects).
state low_gate (ignition: time, mass: Mass, f: Thrust, due: time) {
    $core::select(P64);
    $dsky::display(verb: 6, noun: 64);
    let x = unit(RLS);
    site = Target { r: (RLS + (x * SITE_UP) as Position) as Position, v: (x * SITE_VUP) as Velocity };
    let m = saturate(mass - ((f / VE) as sp<B5, kg/s>) * PASS);
    goto wait_until(time: due + 400cs) then goto approach(ignition: ignition, mass: m, f: f, due: due + 400cs);
}

// The handover: the attitude that thrusts along the site's up, which P66 holds, and P66, which
// doesn't list GUIDE, so GUIDE ends. Not `goto $program::select`, whose state the load check
// can't tell from the one that selects P64 and so starts GUIDE again.
state to_p66 (mass: Mass) {
    let x = unit(RLS);
    commanded = attitude(a: (x * 1.0m/s2) as Accel, y: commanded.y);
    handover = Handover { mass: mass, up: Up { x: x[0] as sp<B1>, y: x[1] as sp<B1>, z: x[2] as sp<B1> } };
    $core::select(P66);
    done;
}

// Every 4 s from low gate: 4 s short of the target 30 m over the site, P66; until then, a pass
// of the approach.
state approach (ignition: time, mass: Mass, f: Thrust, due: time) {
    if ((wrap(ignition + T_SITE - nav.at) as dp<B17, cs>) as Tgo) < HANDOVER {
        goto to_p66(mass: saturate(mass - ((f / VE) as sp<B5, kg/s>) * PASS));
    }
    goto glide(ignition: ignition, mass: mass, f: f, due: due);
}

// A pass of the approach: the law towards the target over the site, descending at 1 m/s, with
// the throttle in its range.
state glide (ignition: time, mass: Mass, f: Thrust, due: time) {
    let n = nav;
    let m = saturate(mass - ((f / VE) as sp<B5, kg/s>) * PASS);
    let tgo: Tgo = (wrap(ignition + T_SITE - n.at) as dp<B17, cs>) as Tgo;
    ttf = tgo;
    let a = law(n: n, t: site, tgo: tgo);
    commanded = attitude(a: a, y: commanded.y);
    for_dap();
    let want: Thrust = saturate(m * abs(a));
    let thrust = ranged(want: want);
    $dps::set_thrust(value: thrust);
    left = saturate((tgo / 1s) as int);
    goto wait_until(time: due + 400cs) then goto approach(ignition: ignition, mass: m, f: thrust, due: due + 400cs);
}

// ── P66: rate of descent ────────────────────────────────────────────────────

// examples/p66.moon's ROD, on this flight's navigation: every second it integrates the vertical
// rate from the PIPAs along the site's up, moves the commanded rate 1 ft/s for each click of the
// ROD switch, and throttles to bring the rate to it in TAUROD, with the engine's lag
// compensated. The attitude is GUIDE's last, thrust along the up; navigation goes on in SERVICER.

type Rate   = sp<B9, m/s>;
type Vel    = dp<B9, m/s>;
type Lift   = sp<B4, m/s2>;
type Cmd    = Rate in -10.0m/s .. 3.0m/s;   // the commanded rate's limits
type Kg     = sp<B15, kg>;

const RODSCALE: sp<B0, m/s> = ~0.3048m/s;   // 1 ft/s a click
const INV_TAU:  sp<B0, Hz>  = ~0.6667Hz;    // 1 / TAUROD, 1.5 s
const LAG_TAU:  sp<B0>      = 0.25;         // the engine's lag over the response time
const LUNAR_G:  Lift        = ~1.62m/s2;

var vdg: Rate = 0.0m/s;                     // ROD's: VDGVERT, the commanded rate

// The velocity along the site's up the PIPAs counted from `before` to `now`.
sub lifted(up: Up, now: $pipa::Reading, before: vec<int>) -> Rate {
    let x = counted(now: now.x, before: before[0]);
    let y = counted(now: now.y, before: before[1]);
    let z = counted(now: now.z, before: before[2]);
    return saturate((KPIP * (up.x * x + up.y * y + up.z * z)) as Rate);
}

job ROD (priority: 27, period: 100cs) {
    // STARTP66: hold the rate SERVICER last had, from its PIPA reading on.
    state start () {
        let n = nav;
        let rate = saturate(n63.hdot as Rate);
        goto rodcomp(hdot: rate as Vel, pipas: n.pipas, at: n.at, vdgvert: saturate(rate as Cmd),
            clicks_seen: $lm::rod_clicks(), mass: saturate(handover.mass as Kg), due: $clock::now() + 100cs);
    }
}

// RODCOMP, every second.
state rodcomp (hdot: Vel, pipas: vec<int>, at: time, vdgvert: Cmd, clicks_seen: int, mass: Kg, due: time) {
    let clicks = $lm::rod_clicks();
    let cmd = saturate((vdgvert + RODSCALE * wrap(clicks - clicks_seen)) as Cmd);

    let p = $pipa::read();
    let dv = lifted(up: handover.up, now: p, before: pipas);
    let dt = elapsed(from: at, to: p.at);
    let rate: Vel = saturate(hdot + dv - LUNAR_G * dt);

    let afc = saturate(((cmd - rate) * INV_TAU) as Lift) + LUNAR_G;
    let measured = saturate((dv / dt) as Lift);
    let lagged = saturate((afc + (afc - measured) * LAG_TAU) as Lift);
    let want: Thrust = saturate(mass * lagged);
    let f = ranged(want: want);
    $dps::set_thrust(value: f);
    let m = saturate(mass - (f / VE * dt) as Kg);
    vdg = cmd;
    for_dap();

    goto wait_until(time: due) then goto rodcomp(hdot: rate, pipas: [p.x, p.y, p.z], at: p.at,
        vdgvert: cmd, clicks_seen: clicks, mass: m, due: due + 100cs);
}

// ── Nouns 63 and 64 ─────────────────────────────────────────────────────────

// V16 N63: R1 the landing radar's altitude less the estimate's (no radar here: blank), R2 the
// altitude rate in tenths of ft/s, R3 the altitude in ft. V06 N64, P64's: R1 the seconds left to
// the target over the site, R2 and R3 as N63's.
sub noun(number: $dsky::NounNumber) -> bool {
    if number == 63 or number == 64 {
        let n = n63;
        let rate: dp<B16, ft/s> = n.hdot as dp<B16, ft/s>;
        let h: dp<B26, ft> = n.h as dp<B26, ft>;
        if number == 64 {
            $dsky::set(register: 1, value: Some(left as $dsky::Digits));
        } else {
            $dsky::set(register: 1, value: None);
        }
        $dsky::set(register: 2, value: Some(saturate((rate * 10 / 1ft/s) as $dsky::Digits)));
        $dsky::set(register: 3, value: Some(saturate((h / 1ft) as $dsky::Digits)));
        return true;
    }
    return $dsky::standard(number: number);
}

sub load(number: $dsky::NounNumber) -> bool {
    return false;
}

sub verb(number: $dsky::VerbNumber) -> bool {
    return false;
}

state change_program (number: $dsky::ProgramNumber) {
    $dsky::oper_err();
    done;
}

// ── The DAP: p66's attitude hold ────────────────────────────────────────────

// What the DAP (below) works from, which guidance writes: GUIDE each pass, every 4 s, and ROD
// each second. The attitude changes slowly next to a DAP cycle, and the gimbal-to-body elements
// don't depend on the inner gimbal at all, the one P63 and P64 turn.
var commanded: Cdus = Cdus { x: 0.0rev, y: 0.0rev, z: 0.0rev };   // GUIDE's in P63 and P64, ROD's in P66
var jets5: int = 0o377;       // GUIDE's in P63 and P64, ROD's in P66
var jets6: int = 0o377;
var gp: Gp = Gp { m11: 0.0, m21: ~0.99994, m31: 0.0, m22: 0.0, m32: ~0.99994 };   // GUIDE's in P63 and P64, ROD's in P66

// shared: dap
// From here to `end shared: dap` the text is examples/p66.moon's and examples/descent.moon's
// alike, word for word (programs.rs's `p66_and_descent_share_their_code` checks it): the
// language has no modules of a program's own to share it through yet.

// The digital autopilot's attitude hold, every 100 ms in two T5 tasks that every flying program
// lists (tests/programs/dap_hold.moon tests it in one, and says how it works): DAPREAD reads the
// CDUs and works out the rates and the attitude error, and DAPFIRE, which the T5 round runs 5 cs
// later, picks the jets and fires them. Neither runs longer than DOWNRUPT's 20 ms period, as the
// two in one task did, so the downlist loses no word pair in flight. Guidance commands the
// attitude, `commanded`, and keeps the gimbal-to-body elements `gp` and the jets the crew's
// isolation valves leave (channel 32), `jets5` and `jets6`, up to date. With the RHC out of
// detent the crew commands a rate instead, a fixed one about each axis the stick is pushed
// along, as Luminary's ATT HOLD does with the stick's switches (its proportional rate reads the
// RHC's counters, which we don't), and once it is let go the DAP holds the attitude it was at.
// It fires only the jets the isolation valves leave: a U or V pair with a jet closed fires the
// other alone.

type Angle = $imu::Angle;
type Cdus  = $imu::Cdus;
type Jets  = $rcs::Jets;
type Turn  = sp<B-4, rev/s>;
type Gain  = sp<B7, s2/rev>;
type Fire  = $rcs::Torque;

const PER_CYCLE: sp<B4, Hz> = 10.0Hz;
// How far ahead `decide` looks along the rate: 0.3 s, where one task that read and fired at once
// got by with 0.2, as DAPFIRE fires 5 cs after DAPREAD read the attitude (0.25 lands marginally).
const LEAD:      sp<B0, s> = ~0.3s;
const HALF:      sp<B0> = 0.5;
// P: 4 jets, a kick of 1.06 deg/s a firing; U and V: 2 jets, 0.46 deg/s. MAX_RATE is 2 deg/s,
// and OVER and UNDER are it plus and less half a kick. BRAKE is 1/(2 · the kick's deg/s²).
const P_BAND:    Angle = ~1.0deg;
const P_OVER:    Turn  = ~2.53deg/s;
const P_UNDER:   Turn  = ~1.47deg/s;
const P_BRAKE:   Gain  = ~33.6s2/rev;
const UV_BAND:   Angle = ~0.5deg;
const UV_OVER:   Turn  = ~2.23deg/s;
const UV_UNDER:  Turn  = ~1.77deg/s;
const UV_BRAKE:  Gain  = ~78.3s2/rev;
// The RHC commands 2 deg/s about P, and about U and V 1 deg/s for each of pitch and roll (halved,
// as U and V are), held to within half a kick.
const P_RHC:     Turn  = ~2.0deg/s;
const P_SLACK:   Turn  = ~0.53deg/s;
const UV_RHC:    Turn  = ~1.0deg/s;
const UV_SLACK:  Turn  = ~0.23deg/s;

var last_x: Angle = 0.0rev;   // DAPREAD's: this cycle's CDUs and time
var last_y: Angle = 0.0rev;
var last_z: Angle = 0.0rev;
var last_at: time = 0cs;
// What DAPREAD found this cycle, for DAPFIRE: the crew steering, the RHC out of detent; the
// attitude error to hold; or no rates, as the cycle didn't come 9 to 11 cs after the last (the
// first, or after a restart), so DAPFIRE fires nothing.
enum Mode { Steering, Holding, Unsteady }
var mode: Mode = Mode::Unsteady;   // DAPREAD's
var ep: Angle = 0.0rev;       // DAPREAD's: the attitude error in body axes, P, U and V
var eu: Angle = 0.0rev;
var ev: Angle = 0.0rev;
var fired_p: Fire = Fire::None;   // DAPFIRE's: which way each axis fired last cycle
var fired_u: Fire = Fire::None;
var fired_v: Fire = Fire::None;
var shots_u: int = 0;          // DAPFIRE's: the U and V firings, + less −, wrapping, for the GTS trim
var shots_v: int = 0;
var hold_x: Angle = 0.0rev;   // DAPREAD's: the CDUs where the crew last let the RHC go
var hold_y: Angle = 0.0rev;
var hold_z: Angle = 0.0rev;
var manual: bool = false;     // DAPREAD's: whether the crew has steered, so the DAP holds there
var rate_p: Turn = 0.0rev/s;  // DAPREAD's: the body rates, for DAPFIRE and the downlist
var rate_q: Turn = 0.0rev/s;
var rate_r: Turn = 0.0rev/s;

// The gimbal-to-body elements the DAP turns CDUs with, Luminary's GPMATRIX.
type Gp = $att::Gp;

sub decide(e: Angle, w: Turn, over: Turn, under: Turn, brake: Gain, band: Angle) -> Fire {
    if w > over {
        return Fire::Minus;
    }
    if w < -over {
        return Fire::Plus;
    }
    let braked = saturate(e - saturate((w * abs(w) * brake) as Angle));
    let ahead = saturate(braked - saturate((w * LEAD) as Angle));
    if ahead > band and w <= under {
        return Fire::Plus;
    }
    if ahead < -band and w >= -under {
        return Fire::Minus;
    }
    return Fire::None;
}

// The RHC's rate command: fire to bring the rate `w` to `n` times `rate`, once it is more than
// `slack` off.
sub chase(w: Turn, n: int in -2 .. 2, rate: Turn, slack: Turn) -> Fire {
    var want: Turn = 0.0rev/s;
    if n > 0 {
        want = rate;
    }
    if n < 0 {
        want = -rate;
    }
    if n > 1 or n < -1 {
        want = saturate(want + want);
    }
    let off = saturate(w - want);
    if off > slack {
        return Fire::Minus;
    }
    if off < -slack {
        return Fire::Plus;
    }
    return Fire::None;
}

task DAPREAD (every: 10cs, timer: Timer::T5) {
    sub run() {
        let c = $imu::task_cdus();
        let at = $clock::now();
        let gap = wrap(at - last_at);
        let moved = Cdus { x: wrap(c.x - last_x), y: wrap(c.y - last_y), z: wrap(c.z - last_z) };
        last_x = c.x;
        last_y = c.y;
        last_z = c.z;
        last_at = at;
        let now_steady = gap >= 9cs and gap <= 11cs;
        if not now_steady {
            mode = Mode::Unsteady;
            return;
        }
        let m = gp;
        let d = $att::to_body(m: m, d: moved);
        rate_p = saturate((d.p * PER_CYCLE) as Turn);
        rate_q = saturate((d.q * PER_CYCLE) as Turn);
        rate_r = saturate((d.r * PER_CYCLE) as Turn);
        if $lm::rhc_out() {
            mode = Mode::Steering;
            hold_x = c.x;
            hold_y = c.y;
            hold_z = c.z;
            manual = true;
            return;
        }
        mode = Mode::Holding;
        var want = commanded;
        if manual {
            want = Cdus { x: hold_x, y: hold_y, z: hold_z };
        }
        let e = $att::to_body(m: m, d: Cdus { x: wrap(want.x - c.x), y: wrap(want.y - c.y), z: wrap(want.z - c.z) });
        let eq: Angle = (e.q * HALF) as Angle;   // U and V: body Y and Z turned 45°, halved
        let er: Angle = (e.r * HALF) as Angle;
        ep = e.p;
        eu = er + eq;
        ev = er - eq;
    }
}

task DAPFIRE (every: 10cs, timer: Timer::T5) {
    sub run() {
        if mode == Mode::Unsteady {
            fired_p = Fire::None;
            fired_u = Fire::None;
            fired_v = Fire::None;
            $rcs::off();
            return;
        }
        let wp = rate_p;
        let hq: Turn = (rate_q * HALF) as Turn;
        let hr: Turn = (rate_r * HALF) as Turn;
        let wu: Turn = hr + hq;
        let wv: Turn = hr - hq;
        var p = Fire::None;
        var u = Fire::None;
        var v = Fire::None;
        if mode == Mode::Steering {
            let s = $lm::rhc();
            if fired_p == Fire::None {
                p = chase(w: wp, n: s.yaw, rate: P_RHC, slack: P_SLACK);
            }
            if fired_u == Fire::None {
                u = chase(w: wu, n: clamp(s.pitch + s.roll, lo: -2, hi: 2), rate: UV_RHC, slack: UV_SLACK);
            }
            if fired_v == Fire::None {
                v = chase(w: wv, n: clamp(s.roll - s.pitch, lo: -2, hi: 2), rate: UV_RHC, slack: UV_SLACK);
            }
        } else {
            if fired_p == Fire::None {
                p = decide(e: ep, w: wp, over: P_OVER, under: P_UNDER, brake: P_BRAKE, band: P_BAND);
            }
            if fired_u == Fire::None {
                u = decide(e: eu, w: wu, over: UV_OVER, under: UV_UNDER, brake: UV_BRAKE, band: UV_BAND);
            }
            if fired_v == Fire::None {
                v = decide(e: ev, w: wv, over: UV_OVER, under: UV_UNDER, brake: UV_BRAKE, band: UV_BAND);
            }
        }
        var du: int in -1 .. 1 = 0;
        if u == Fire::Plus {
            du = 1;
        } else if u == Fire::Minus {
            du = -1;
        }
        var dv: int in -1 .. 1 = 0;
        if v == Fire::Plus {
            dv = 1;
        } else if v == Fire::Minus {
            dv = -1;
        }
        fired_p = p;
        fired_u = u;
        fired_v = v;
        shots_u = wrap(shots_u + du);
        shots_v = wrap(shots_v + dv);
        $rcs::fire_axes(jets: Jets { ch5: jets5, ch6: jets6 }, p: p, u: u, v: v);
    }
}

// end shared: dap

// What the program puts on the LM descent list (semantics 9.5): navigation's state vector
// and its time, the site, the mass and guidance's time to go, and the attitude the DAP holds,
// a CDU a word, and the body rates it measured. Ground sees them every 2 s.
downlist {
    RN: nav.r,
    VN: nav.v,
    PIPTIME: nav.at,
    RLS: RLS,
    LEMMASS: LEMMASS,
    TTF8: ttf,
    CDUXD: commanded.x,
    CDUYD: commanded.y,
    CDUZD: commanded.z,
    OMEGAP: rate_p,
    OMEGAQ: rate_q,
    OMEGAR: rate_r,
}

program P63 (number: 63) { SERVICER, GUIDE, DAPREAD, DAPFIRE }
program P64 (number: 64) { SERVICER, GUIDE, DAPREAD, DAPFIRE }
program P66 (number: 66) { SERVICER, ROD, DAPREAD, DAPFIRE }

// Not `goto $program::select`, whose target the load check can't see: selected by name, P63 is
// one of the programs that all list SERVICER, so no select after it starts SERVICER again.
state main () {
    $core::select(P63);
    done;
}
