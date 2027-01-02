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
// The programs share the jobs and their words: P63 and P64 list SERVICER, LRREAD, GUIDE and the
// DAP's two tasks, so GUIDE goes on through the select at low gate with its workspaces; P66 lists
// SERVICER, LRREAD, ROD and the DAP. GUIDE hands ROD its mass at the handover.
//
// Navigation, ROD, the DAP and the trim are p66.moon's, word for word: the code between each
// `// shared: NAME` line and its `// end shared: NAME` is copied from there, as the language has
// no way for two programs to share a module but the stdlib (p66_and_descent_share_their_code in
// crates/moonshot/tests/programs.rs checks the copies match). p66.moon describes them: SERVICER
// on the PIPAs and the landing radar's range and velocity beams, ROD's RODCOMP with its abort on
// the mass, DAPREAD and DAPFIRE with the RHC and the crew's isolation valves, and the GTS trim.
// The stable member is aligned to the site, X its up, so ROD's PIPA X and zero gimbal angles are
// the vertical and upright here too.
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
// Simpler than Luminary: no Moon rotation (the site is fixed in stable-member axes); the state
// vector and the site are pad loads in stable-member axes; the radar's antenna stays at position
// 2, as the rope never moves it; p66.moon's simplifications to navigation, ROD, the DAP and the
// trim; and guidance is its own job, every 4 s rather than Luminary's 2 s, below SERVICER (26)
// and above the DSKY job (24): below the DSKY job a key and its rounds hold GUIDE's wake past its
// period, and above SERVICER it holds SERVICER's (E1008).
//
// This file is the flight program; descent.test.moon is its test side (docs/testing.md).


// Guidance's own types, beside the ones it shares with p66.moon below.
type Acceleration = vec<dp<B5, m/s2>>;     // guidance's acceleration, ±32 m/s2
type Dir          = vec<dp<B1>>;           // a unit vector
type Tgo          = dp<B10, s>;            // the time left to a target
type LmMass       = dp<B15, kg>;           // guidance's mass, over the whole descent
type Force        = $dps::Thrust;          // guidance's thrust, up to FTP

pad var RLS: Position;                      // the landing site, in stable-member axes
pad var LEMMASS: LmMass;                    // the LM's mass at ignition

// shared: units
type Rate     = sp<B9, m/s>;                  // HDOTDISP, VDGVERT
type Vel      = dp<B9, m/s>;                  // the vertical rate ROD works with
type Altitude = dp<B14, m>;
type Accel    = sp<B4, m/s2>;
type Thrust   = sp<B16, N> in 4_500.0N .. 27_000.0N;
type Mass     = sp<B15, kg>;
type Cmd      = Rate in -10.0m/s .. 3.0m/s;   // the commanded rate's limits
type Step     = sp<B2, s>;                    // the time between two passes

const RODSCALE: sp<B0, m/s> = ~0.3048m/s;     // 1 ft/s a click
const INV_TAU:  sp<B0, Hz>  = ~0.6667Hz;      // 1 / TAUROD, 1.5 s
const LAG_TAU:  sp<B0>      = 0.25;           // LAG/TAU: the engine's lag over the response time
const LUNAR_G:  Accel       = ~1.62m/s2;
const VE:       sp<B12, m/s> = 3_050.0m/s;    // the DPS's exhaust velocity
const DRY_MASS: Mass        = 6_750.0kg;      // the descent stage's tanks dry, the ascent stage's full
const ALM_NO_FUEL: int      = 0o1410;         // ours: ROD's mass says the descent propellant is gone
// end shared: units

// ── Guidance ────────────────────────────────────────────────────────────────

// Ahead of navigation in the file, so GUIDE comes before SERVICER and LRREAD: the test suite's
// spread build (--spread-ebanks) gives each job the next switched bank in turn, and GUIDE's
// workspaces take a whole bank, which none is left empty for later in the order.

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
const F_IGN:  Force = 4_700.0N;            // ignition, and the least the engine throttles to
const FTP:    Force = 42_900.0N;           // the fixed throttle point
const F_LOW:  Force = 26_600.0N;           // below it, guidance throttles
const F_HIGH: Force = 30_352.0N;           // the most it throttles to; above it, FTP
const T_UP:   time = 2_600cs;               // ignition to the throttle-up
const PASS: sp<B3, s> = 4.0s;             // between two guidance passes
const RAD: sp<B0, rev> = ~0.1591549rev;     // a radian

// A target in stable-member axes: position about the Moon's centre, and velocity.
type Target = { r: Position, v: Velocity };
type Targets = { high: Target, low: Target };

// The time left to the target guidance steers to (a gate, or the point over the site): GUIDE's,
// for the downlist and noun 64.
var ttf: Tgo = 0.0s;

// A target `up` and `down` of the site, in its frame `x` (up) and `z` (downrange).
sub target(x: Dir, z: Dir, up: dp<B24, m>, down: dp<B24, m>, vup: dp<B13, m/s>, vdown: dp<B13, m/s>) -> Target {
    let r = (RLS + (x * up) as Position + (z * down) as Position) as Position;
    return Target { r: r, v: ((x * vup) as Velocity + (z * vdown) as Velocity) as Velocity };
}

// The explicit law: the acceleration the engine gives to reach `t` in `tgo`, less gravity, with
// `k` = 1/tgo, as one divide and then multiplies cost less than dividing each component.
sub law(n: Nav, t: Target, tgo: Tgo) -> Acceleration {
    let k: dp<B-1, Hz> = saturate(1.0 / tgo);
    let dr: vec<dp<B20, m>> = (t.r - n.r) as vec<dp<B20, m>>;
    let lead: vec<dp<B13, m/s>> = (dr * k) as vec<dp<B13, m/s>>;
    let s: vec<dp<B15, m/s>> = (lead * 6 - n.v * 4 - t.v * 2) as vec<dp<B15, m/s>>;
    let a: Acceleration = (s * k) as Acceleration;
    return (a - n.g) as Acceleration;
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
sub attitude(a: Acceleration, y: Angle) -> Cdus {
    let u = unit(a);
    let ux: sp<B1> = u[0] as sp<B1>;
    let uz: sp<B1> = u[2] as sp<B1>;
    let once = inner(y: y, ux: ux, uz: uz);
    return Cdus { x: 0.0rev, y: inner(y: once, ux: ux, uz: uz), z: saturate(((u[1] as sp<B1>) * RAD) as Angle) };
}

// The throttle: `want` is what guidance asks for, `ftp` whether the engine is at FTP.
sub throttled(want: Force, ftp: bool) -> bool {
    if ftp {
        return want >= F_LOW;
    }
    return want > F_HIGH;
}

// The throttle's range, 4700 N to 30 352 N: what's commanded for `want` below FTP.
sub ranged(want: Force) -> Force {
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
sub thrust_for(want: Force, ftp: bool, since: time) -> Force {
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
        gp = $att::gimbal_to_body(cdus: $imu::cdus());
        let open = $rcs::open();
        jets5 = open.ch5;
        jets6 = open.ch6;
        let n = nav;
        let x = unit(RLS);
        let z = unit(cross(cross(unit(n.r), unit(n.v)), x));
        let high = target(x: x, z: z, up: HG_UP, down: HG_DOWN, vup: HG_VUP, vdown: HG_VDOWN);
        goto aim_low(x: x, z: z, ignition: now, high: high);
    }
}

// Low gate's target, in a state of its own so that neither run of GUIDE's start is long: the
// longest is what SERVICER's wake may wait behind, and the Night Watchman bounds it (E1010).
state aim_low (x: Dir, z: Dir, ignition: time, high: Target) {
    let aims = Targets { high: high, low: target(x: x, z: z, up: LG_UP, down: LG_DOWN, vup: LG_VUP, vdown: LG_VDOWN) };
    goto wait_until(time: ignition + 220cs) then goto steer(ignition: ignition, mass: LEMMASS, ftp: false, f: F_IGN, due: ignition + 220cs, aims: aims);
}

// Every 4 s, a little after a SERVICER pass: the law towards high gate, then low gate; the
// attitude to the DAP; the thrust to the throttle. `f` is the thrust commanded last pass.
state steer (ignition: time, mass: LmMass, ftp: bool, f: Force, due: time, aims: Targets) {
    let n = nav;
    let m = saturate(mass - ((f / VE) as sp<B5, kg/s>) * PASS);
    let braking: Tgo = (wrap(ignition + T_BRAKE - n.at) as dp<B17, cs>) as Tgo;
    var tgo: Tgo = braking;
    var a: Acceleration = [0.0m/s2, 0.0m/s2, 0.0m/s2];
    if braking >= SWITCH {
        a = law(n: n, t: aims.high, tgo: braking);
    } else {
        let low: Tgo = (wrap(ignition + T_LOW - n.at) as dp<B17, cs>) as Tgo;
        if low < LOW_GATE {
            goto low_gate(ignition: ignition, mass: mass, f: f, due: due);
        }
        tgo = low;
        a = law(n: n, t: aims.low, tgo: low);
    }
    ttf = tgo;
    commanded = attitude(a: a, y: commanded.y);
    gp = $att::gimbal_to_body(cdus: $imu::cdus());
    let open = $rcs::open();
    jets5 = open.ch5;
    jets6 = open.ch6;
    let thrust = thrust_for(want: saturate(m * abs(a)), ftp: ftp, since: wrap(n.at - ignition));
    let full = thrust == FTP;
    $dps::set_thrust(value: thrust);
    goto wait_until(time: due + 400cs) then goto steer(ignition: ignition, mass: m, ftp: full, f: thrust, due: due + 400cs, aims: aims);
}

// ── P64: the approach ───────────────────────────────────────────────────────

var p64_clicks: int = 0;            // GUIDE's: the ROD switch's total when P64 began
var handover_mass: Mass = 0.0kg;    // GUIDE's: the mass P66 starts with

// Low gate: P64, which lists GUIDE, so GUIDE goes on, into the approach next pass. Its own
// state, off the passes' cycle, so the load check charges its select once a start of GUIDE;
// and a pass without the law, so that no wake of GUIDE runs more than a pass's law or passes
// both selects (the load check charges a wake one activation's selects).
state low_gate (ignition: time, mass: LmMass, f: Force, due: time) {
    $core::select(P64);
    $dsky::display(verb: 6, noun: 64);
    p64_clicks = $lm::rod_clicks();
    let x = unit(RLS);
    let site = Target { r: (RLS + (x * SITE_UP) as Position) as Position, v: (x * SITE_VUP) as Velocity };
    let m = saturate(mass - ((f / VE) as sp<B5, kg/s>) * PASS);
    goto wait_until(time: due + 400cs) then goto approach(ignition: ignition, mass: m, f: f, due: due + 400cs, site: site);
}

// The handover: P66, which doesn't list GUIDE, so GUIDE ends, and ROD holds the thrust along the
// site's up, stable-member X. Not `goto $program::select`, whose state the load check can't tell
// from the one that selects P64 and so starts GUIDE again.
state to_p66 (mass: LmMass) {
    handover_mass = saturate(mass as Mass);
    $core::select(P66);
    done;
}

// Every 4 s from low gate: 4 s short of the target 30 m over the site, P66; until then, a pass
// of the approach.
state approach (ignition: time, mass: LmMass, f: Force, due: time, site: Target) {
    if ((wrap(ignition + T_SITE - nav.at) as dp<B17, cs>) as Tgo) < HANDOVER {
        goto to_p66(mass: saturate(mass - ((f / VE) as sp<B5, kg/s>) * PASS));
    }
    goto glide(ignition: ignition, mass: mass, f: f, due: due, site: site);
}

// A pass of the approach: the law towards the target over the site, descending at 1 m/s, with
// the throttle in its range.
state glide (ignition: time, mass: LmMass, f: Force, due: time, site: Target) {
    let n = nav;
    let m = saturate(mass - ((f / VE) as sp<B5, kg/s>) * PASS);
    let tgo: Tgo = (wrap(ignition + T_SITE - n.at) as dp<B17, cs>) as Tgo;
    ttf = tgo;
    let a = law(n: n, t: site, tgo: tgo);
    commanded = attitude(a: a, y: commanded.y);
    gp = $att::gimbal_to_body(cdus: $imu::cdus());
    let open = $rcs::open();
    jets5 = open.ch5;
    jets6 = open.ch6;
    let want: Force = saturate(m * abs(a));
    let thrust = ranged(want: want);
    $dps::set_thrust(value: thrust);
    goto wait_until(time: due + 400cs) then goto approach(ignition: ignition, mass: m, f: thrust, due: due + 400cs, site: site);
}

// shared: navigation
// ── Navigation: SERVICER ────────────────────────────────────────────────────

type Position = vec<dp<B21, m>>;           // ±2097 km, to 1/128 m (see advance)
type Velocity = vec<dp<B13, m/s>>;         // ±8192 m/s
type Gravity  = vec<dp<B2, m/s2>>;          // two of them summed stay under 4 m/s2
type DeltaV   = dp<B8, m/s>;                // one axis's velocity change over a pass

// The state vector the ground loads, in the reference frame (Luminary's RN, VN and the time).
type StateVector = { position: Position, velocity: Velocity, at: time };

pad var REFSMMAT: mat<dp<B1>>;              // the reference frame to stable-member axes
pad var sv: StateVector;
pad var PBIAS: vec<sp<B-5, m/s2>>;          // PBIASX-Z: each PIPA's bias
pad var PIPASCF: vec<sp<B-9>>;              // PIPASCFX-Z: each PIPA's scale-factor error

const KPIP: dp<B-6, m/s> = ~0.01m/s;        // a PIPA pulse
const MU: dp<B43, m3/s2> = ~4_902_777_900_000.0m3/s2;   // the Moon's GM
const MOON_R: dp<B24, m> = 1_737_400.0m;    // the surface, from the centre

// Navigation's state, in stable-member axes about the Moon's centre: position, velocity, the
// gravity at the position, and the PIPA counts and time it's valid at.
type Nav = { r: Position, v: Velocity, g: Gravity, pipas: vec<int>, at: time, past: sp<B0, cs> };

// Through sp<B14, cs> first: a dp<B28, cs> times 0.01 s/cs would keep dp<B22, s>, whose last bit
// is 1/64 s, and lose up to that every pass.
sub elapsed(from: time, to: time) -> Step {
    return saturate(saturate(wrap(to - from) as sp<B14, cs>) as Step);
}

// Navigation's interval, from the two readings' times and `past`s, the fraction of a cs each
// was read past its tick. Not `elapsed`: its cs-to-s factor is an sp 2.3e-5 over, a relative
// error in every integral, and a Step drops what's below its last bit, 0.24 ms, toward zero, so
// that both add up: 10 m or more over descent.moon's 770 s at 1700 m/s. So the whole cs count as
// a plain number, times a dp 0.01 s, plus the difference of the `past`s; the Step it's cut to
// leaves navigation valid a little short of the reading, at `past` the less, and the next
// interval makes up the difference.
type Interval = { dt: Step, past: sp<B0, cs> };
const CS: dp<B-6, s> = ~0.01s;

sub interval(from: time, from_past: sp<B0, cs>, to: time, to_past: sp<B0, cs>) -> Interval {
    let n: sp<B14> = saturate((wrap(to - from) / 1cs) as sp<B14>);
    let frac: dp<B-5, s> = ((to_past - from_past) as sp<B1, cs>) as dp<B-5, s>;
    let span: dp<B2, s> = saturate((CS * n + frac) as dp<B2, s>);
    let dt: Step = saturate(span as Step);
    return Interval { dt: dt, past: saturate(to_past - ((span - dt) as sp<B0, cs>)) };
}

// The vertical at a position, and its distance from the Moon's centre.
type Vertical = { up: vec<dp<B1>>, d: dp<B24, m> };

// Gravity at `at`: GM / d^2 towards the Moon's centre.
sub gravity(at: Vertical) -> Gravity {
    let d2: dp<B42, m2> = saturate(at.d * at.d);
    let g: dp<B2, m/s2> = MU / d2;
    return -((at.up * g) as Gravity);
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
    pipas: [0, 0, 0], at: 0cs, past: 0.0cs,
};

// The velocity and its time the pass before: `pass` keeps it, for VELUPDAT to interpolate. In the
// state, not `sensed`: a var a sub stores to keeps a working copy, 8 words more of erasable.
type Was = { v: Velocity, at: time };
var was: Was = Was { v: [0.0m/s, 0.0m/s, 0.0m/s], at: 0cs };

// The vertical at `nav`'s position, which `settle` finds for the gravity, and the altitude update
// and `publish` read rather than find again. An altitude update moves the position along `up`,
// so `up` still holds after it, and it moves `d` by as much.
var vert: Vertical = Vertical { up: [0.0, 0.0, 0.0], d: 0.0m };

// Working memory: SERVICER's job must fit a switched erasable bank (256 words), and a sub's
// words stack on those of every body that calls it, so the navigation is split into siblings
// that each write `nav` and return, not one chain of big subs passing records up.

// Average-G, first half: `nav` over `dt`, with the velocity change `dv` the PIPAs sensed, to the
// counts `pipas` at `at`, `past` the fraction of a cs past its tick, with the gravity at the old
// position only. `settle` adds the new one. Position is B21, not Luminary's B24: each `as
// Position` drops the increment's bits below the last toward zero, and in a steady descent
// that fraction is nearly the same every pass, so at B24 (1/16 m) it added up to 24 m over
// descent.moon's 770 s, by code layout. At 1/128 m it adds up to 3.
sub advance(dv: Velocity, dt: Step, pipas: vec<int>, at: time, past: sp<B0, cs>) {
    // A dp over a number is DV's sp quotient, so halve the time instead.
    let n = nav;
    let half: Step = dt / 2;
    let vg = n.v + n.g * half;
    nav = Nav {
        r: (n.r + (vg + dv * 0.5) * dt) as Position,
        v: (vg + dv) as Velocity,
        g: n.g, pipas: pipas, at: at, past: past,
    };
}

// Average-G, second half: the gravity at the new position, and `half` a pass of it.
sub settle(half: Step) {
    let n = nav;
    let up = unit(n.r);
    let at = Vertical { up: up, d: saturate(dot(up, n.r) as dp<B24, m>) };
    vert = at;
    let g = gravity(at: at);
    nav = Nav { r: n.r, v: (n.v + g * half) as Velocity, g: g, pipas: n.pipas, at: n.at, past: n.past };
}

sub integrate(dv: Velocity, dt: Step, pipas: vec<int>, at: time, past: sp<B0, cs>) {
    advance(dv: dv, dt: dt, pipas: pipas, at: at, past: past);
    settle(half: dt / 2);
}

// READACCS: the PIPAs' velocity change since `nav`, compensated, and the time it took.
type Sensed = { dv: Velocity, dt: Step, pipas: vec<int>, at: time, past: sp<B0, cs> };

sub sensed() -> Sensed {
    let n = nav;
    let p = $pipa::read();
    let i = interval(from: n.at, from_past: n.past, to: p.at, to_past: p.past);
    let dt = i.dt;
    let dv: Velocity = [
        compensate(pulses: counted(now: p.x, before: n.pipas[0]), scale: PIPASCF[0], bias: PBIAS[0], dt: dt),
        compensate(pulses: counted(now: p.y, before: n.pipas[1]), scale: PIPASCF[1], bias: PBIAS[1], dt: dt),
        compensate(pulses: counted(now: p.z, before: n.pipas[2]), scale: PIPASCF[2], bias: PBIAS[2], dt: dt),
    ];
    return Sensed { dv: dv, dt: dt, pipas: [p.x, p.y, p.z], at: p.at, past: i.past };
}

// CALCRVG: integrate `nav` up to the PIPAs.
sub navigate() {
    let s = sensed();
    integrate(dv: s.dv, dt: s.dt, pipas: s.pipas, at: s.at, past: s.past);
}

// Coasting: gravity alone, from `nav` to `to`.
sub coast(to: time) {
    let n = nav;
    let i = interval(from: n.at, from_past: n.past, to: to, to_past: 0.0cs);
    integrate(dv: [0.0m/s, 0.0m/s, 0.0m/s], dt: i.dt, pipas: n.pipas, at: to, past: i.past);
}

// The pad load's state vector, in stable-member axes, with the PIPAs' counts now, and the
// gravity there.
sub pad_loaded() {
    let m = REFSMMAT;
    let s = sv;
    let p = $pipa::read();
    nav = Nav {
        r: (m * s.position) as Position, v: (m * s.velocity) as Velocity, g: [0.0m/s2, 0.0m/s2, 0.0m/s2],
        pipas: [p.x, p.y, p.z], at: s.at, past: 0.0cs,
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
// DELQFIX + h/8, and a velocity reading `dv` off the estimate within 7.5 ft/s + |v|/8.
sub altitude_reasonable(dh: dp<B24, m>, h: dp<B24, m>) -> bool {
    return abs(dh) < (DELQFIX + h * 0.125) as dp<B24, m>;
}

sub velocity_reasonable(dv: dp<B15, m/s>, speed: dp<B13, m/s>) -> bool {
    return abs(dv) < (V_TOL + speed * 0.125) as dp<B15, m/s>;
}

// The last readings the LR job heard, with their clocks and CDUs: LRREAD's alone to write.
var range_in: Option<Ground> = None;
var velocity_in: Option<Along> = None;

// The clocks of the last readings SERVICER took in, so it takes each once: SERVICER's to write.
// A reading comes in up to a second after the radar made it, maybe past the pass it fell in, so
// a new one is any newer than the last, not one between two passes.
var range_heard: time = 0cs;
var velocity_heard: time = 0cs;

// A reading turned to stable-member axes by the CDUs it was made at. A range reading is where
// the beam meets the ground from the LM's reference, less the radar's offset down the LM's −X,
// and SERVICER needs only its component along the vertical: the altitude it measures. A velocity
// reading is its beam's direction and the speed along it, with the LM's speed as the estimate
// had it when LRREAD heard the reading, which sets the update's weight.
type Slant = { rise: dp<B17, m>, at: time };
type Along = { beam: vec<dp<B2>>, speed: dp<B14, m/s>, lm: dp<B13, m/s>, at: time };

// A range reading in stable-member axes: from the LM's reference to where the beam meets the
// ground. LRREAD turns each as it hears it, at the CDUs the radar made it at, so that SERVICER's
// pass needs only its component along the vertical.
type Ground = { to: vec<dp<B17, m>>, at: time };

sub ground(m: $lr::Range) -> Ground {
    let smnb = $att::smnb(cdus: m.cdus);
    let beam = transpose(smnb) * range_beam(antenna: m.antenna);
    return Ground { to: saturate((beam * (m.ft as dp<B17, m>) - smnb[0] * LR_BELOW) as vec<dp<B17, m>>), at: m.at };
}

// NASSP's LR truncates each count (its `(int16_t)` casts), so a reading is on average half a
// count off the beam's speed: half of VXSCAL-VZSCAL puts it back. Left in, over a descent's
// 200 s of updates the bias walked navigation 60 m off across and downrange.
sub half_count(beam: $lr::Beam) -> dp<B15, ft/s> {
    if beam == $lr::Beam::VelX {
        return ~-0.321983ft/s;
    }
    if beam == $lr::Beam::VelY {
        return ~0.605988ft/s;
    }
    return ~0.433404ft/s;
}

sub along(m: $lr::Velocity) -> Along {
    let beam = transpose($att::smnb(cdus: m.cdus)) * velocity_beam(antenna: m.antenna, beam: m.beam);
    let speed = (m.fps + half_count(beam: m.beam)) as dp<B14, m/s>;
    return Along { beam: beam, speed: speed, lm: abs(nav.v), at: m.at };
}

// The range reading SERVICER hasn't taken in yet, if there's one, along the vertical `vert`.
sub new_range() -> Option<Slant> {
    var out: Option<Slant> = None;
    match range_in {
        Some(m) => {
            if m.at > range_heard {
                range_heard = m.at;
                out = Some(Slant { rise: saturate(-dot(m.to, vert.up) as dp<B17, m>), at: m.at });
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
                out = Some(m);
            }
        }
        None => {}
    }
    return out;
}

// POSUPDAT: the altitude reading `m`, against the estimate's altitude at the reading's time (the
// position `here` and velocity `v` at `at`), says how far to move the position up: W_H (1 − h /
// H_MAX) of the difference.
sub altitude_update(m: Slant, v: Velocity, at: time, here: Vertical) -> dp<B24, m> {
    let up = here.up;
    let h = here.d - MOON_R;
    if h >= H_MAX {
        return 0.0m;
    }
    // The estimate at the reading, back along the vertical rate.
    let estimate = h + dot(up, v) * elapsed(from: at, to: m.at);
    let dh = saturate((m.rise - estimate) as dp<B24, m>);
    if not altitude_reasonable(dh: dh, h: h) {
        return 0.0m;
    }
    let w: sp<B0> = saturate((W_H - W_H * saturate((h / H_MAX) as sp<B1>)) as sp<B0>);
    return saturate((dh * w) as dp<B24, m>);
}

// VELUPDAT: the velocity reading `m` along its beam, against the estimate's along it at the
// reading's time (`v` at `at`, and `was`, the pass before's, in a line), moves `v` along the
// beam by the weight: W_VF below V_F, W_V (1 − |v| / V_MAX) up to V_MAX, none above it, |v| the
// LM's speed when LRREAD heard the reading.
sub velocity_update(m: Along, v: Velocity, at: time) -> Velocity {
    let before = was;
    let now = dot(m.beam, v);
    let earlier = dot(m.beam, before.v);
    // The reading is at most 3 s old, a pass 2 s long.
    let back: sp<B2> = saturate(elapsed(from: at, to: m.at) / elapsed(from: before.at, to: at));
    let estimate = now + (now - earlier) * back;
    let dv = saturate((m.speed - estimate) as dp<B15, m/s>);
    let speed = m.lm;   // LRREAD's: the speed when it heard the reading, up to a pass old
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
sub correct_altitude(reading: Option<Slant>) {
    match reading {
        Some(m) => {
            let n = nav;
            let here = vert;
            let up = altitude_update(m: m, v: n.v, at: n.at, here: here);
            nav = Nav { r: (n.r + here.up * up) as Position, v: n.v, g: n.g, pipas: n.pipas, at: n.at, past: n.past };
            vert = Vertical { up: here.up, d: saturate(here.d + up) };
        }
        None => {}
    }
}

sub correct_velocity(reading: Option<Along>) {
    match reading {
        Some(m) => {
            let n = nav;
            nav = Nav { r: n.r, v: velocity_update(m: m, v: n.v, at: n.at), g: n.g, pipas: n.pipas, at: n.at, past: n.past };
        }
        None => {}
    }
}

// What the rest of the rope reads of navigation, each pass: the vertical rate and the altitude,
// and the PIPA X count and the time they're valid at, which ROD goes on from. SERVICER's alone to
// write.
type Fix = { hdot: Vel, h: Altitude, pulses: int, at: time };
var fix: Fix = Fix { hdot: 0.0m/s, h: 0.0m, pulses: 0, at: 0cs };

// Noun 60's horizontal rate, LRREAD's to write: it works it out from the navigation each second.
var vh: Rate = 0.0m/s;

sub publish() {
    let n = nav;
    let up = vert.up;
    let vz = dot(up, n.v);
    fix = Fix {
        hdot: saturate(vz as Vel),
        h: saturate((vert.d - MOON_R) as Altitude),
        pulses: n.pipas[0],
        at: n.at,
    };
}

// Above the DSKY job (24): below it, the DSKY's keys and rounds in a 2 s window hold
// SERVICER's wake past its period (E1008). A key waits behind the passes instead.
job SERVICER (priority: 26, period: 200cs) {
    // The pad load, coasted to the first PIPA reading.
    state start () {
        pad_loaded();
        let now = $clock::now();
        coast(to: now);
        publish();
        goto next(due: now + 200cs);
    }
}

// One sleep for the start and every pass: the load check counts a wake for each sleep a start
// can reach.
state next (due: time) {
    goto wait_until(time: due) then goto pass(due: due);
}

// READACCS, then POSUPDAT and VELUPDAT with the readings that are new. Luminary recomputes the
// gravity after moving the position (MUNGRAV); this keeps the one at the integrated position,
// less than 0.0002 m/s2 off for the ~100 m a first update moves it.
state pass (due: time) {
    let n = nav;
    was = Was { v: n.v, at: n.at };
    navigate();
    goto correct(due: due);
}

// The corrections and the publish, past a switch point: a pass runs longer than the Night Watchman
// allows without one, so it yields here, as Luminary's SERVICER does between its jobs.
state correct (due: time) {
    correct_altitude(reading: new_range());
    correct_velocity(reading: new_velocity());
    publish();
    goto next(due: due + 200cs);
}

// LRHJOB and LRVJOB: each second, the reading asked for the second before, and a request for
// the next: the range, then a velocity beam, X, Y and Z in turn, so a range and one velocity each
// 2 s pass, as Luminary reads them. A reading lands about 9 cs after its request; one wake a
// second, doing both, keeps the job's load low (the load check counts a wake each least gap).
job LRREAD (priority: 19) {
    state start () {
        $lr::request(beam: $lr::Beam::Range);
        goto heard(asked: $lr::Beam::Range, next: $lr::Beam::VelX);
    }
}

// Each second: noun 60's horizontal rate and the GTS trim (below), a second's sleep, and the
// reading `asked` for, which read_beam hands back by its kind. The range's arm asks for the
// velocity beam `next` and the velocity's for the range, so a range and one velocity each 2 s.
// One sleep for the start and every second, as the load check counts a wake for each sleep a
// start can reach. Each arm turns its reading to stable-member axes in a run of its own: in
// read_beam's run, ground() or along() would make it too long for SERVICER's wake (E1008).
state heard (asked: $lr::Beam, next: $lr::Beam) {
    let n = nav;
    let up = vert.up;
    vh = saturate(abs(n.v - up * dot(up, n.v)) as Rate);
    trim();
    goto wait(for: 100cs) then {
        elapsed => {
            goto read_beam(asked: asked) then {
                range(m) => {
                    $lr::request(beam: next);
                    match m {
                        Some(m) => { range_in = Some(ground(m: m)); }
                        None => { range_in = None; }
                    }
                    goto heard(asked: next, ..);
                },
                velocity(m) => {
                    $lr::request(beam: $lr::Beam::Range);
                    match m {
                        Some(m) => { velocity_in = Some(along(m: m)); }
                        None => { velocity_in = None; }
                    }
                    goto heard(asked: $lr::Beam::Range, next: following(beam: asked));
                },
            }
        },
    }
}

// The reading of the beam `asked`, the last request's, by its kind.
state read_beam (asked: $lr::Beam) exits {
    range(m: Option<$lr::Range>),
    velocity(m: Option<$lr::Velocity>),
} {
    if asked == $lr::Beam::Range {
        exit range(m: $lr::range());
    }
    exit velocity(m: $lr::velocity());
}

// The velocity beams in turn: X, Y, Z.
sub following(beam: $lr::Beam) -> $lr::Beam {
    if beam == $lr::Beam::VelX {
        return $lr::Beam::VelY;
    }
    if beam == $lr::Beam::VelY {
        return $lr::Beam::VelZ;
    }
    return $lr::Beam::VelX;
}

// end shared: navigation

// shared: rod
// ── P66 ─────────────────────────────────────────────────────────────────────

var vdg: Rate = 0.0m/s;      // ROD's: VDGVERT, the commanded rate, for the downlink

// SERVICER's vertical rate, `f`, brought up to the PIPA reading `p` with PIPA X's pulses since and
// gravity.
sub vertical(f: Fix, p: $pipa::Reading) -> Vel {
    let dv = KPIP * counted(now: p.x, before: f.pulses);
    return saturate(f.hdot + dv - LUNAR_G * elapsed(from: f.at, to: p.at));
}

// Above the DSKY job (24): below it, a key's work and DOWNRUPT's 5% hold ROD's wake past its
// 100 cs period (E1008).
job ROD (priority: 27, period: 100cs) {
    // STARTP66: hold the rate it's descending at. The click that entered P66 counts, since
    // RODCOMP adds RODCOUNT, which P64 didn't zero. The first pass runs now, on the PIPA since
    // SERVICER's last fix: a sleep first would be a wake more a start. P64 hands over its mass,
    // and one already dry aborts as a pass does.
    state start () {
        let p = $pipa::read();
        let hdot = vertical(f: fix, p: p);
        commanded = Cdus { x: 0.0rev, y: 0.0rev, z: 0.0rev };
        goto rodcomp(
            vdgvert: saturate((hdot as Rate) as Cmd), clicks_seen: p64_clicks, mass: handover_mass,
            pulses: fix.pulses, at: fix.at, due: p.at,
        ) else {
            goto abort(alarm: ALM_NO_FUEL);
        }
    }
}

// RODCOMP, every second. `pulses` and `at` are the PIPA X count and time of the last pass's
// reading.
state rodcomp (
    vdgvert: Cmd,
    clicks_seen: int,
    mass: Mass,
    pulses: int,
    at: time,
    due: time,
) requires {
    mass > DRY_MASS,
} {
    // The crew's clicks since the last pass move the commanded rate.
    let clicks = $lm::rod_clicks();
    let cmd = saturate((vdgvert + RODSCALE * wrap(clicks - clicks_seen)) as Cmd);

    let p = $pipa::read();
    let hdot = vertical(f: fix, p: p);
    let dt = elapsed(from: at, to: p.at);

    // The acceleration that brings the rate to the command in TAUROD, along the thrust axis.
    let afc = saturate(((cmd - hdot) * INV_TAU) as Accel) + LUNAR_G;
    // Lag compensation, from the acceleration the PIPA measured.
    let measured = saturate((KPIP * counted(now: p.x, before: pulses) / dt) as Accel);
    let lagged = saturate((afc + (afc - measured) * LAG_TAU) as Accel);
    // Mass times acceleration, into the throttling range (Luminary clamps the acceleration to
    // MINFORCE / MASS .. MAXFORCE / MASS, the same thing).
    let f: Thrust = saturate(mass * lagged);
    $dps::set_thrust(value: f);
    // The propellant the last second burnt.
    let m = saturate(mass - (f / VE * dt) as Mass);

    vdg = cmd;
    let open = $rcs::open();
    jets5 = open.ch5;
    jets6 = open.ch6;
    gp = $att::gimbal_to_body(cdus: $imu::cdus());

    // Out of propellant, by the mass, P66 can't go on: the crew would abort on the ascent engine,
    // P71, and the rope does it for them.
    goto wait_until(time: due + 100cs) then {
        reached => {
            goto rodcomp(
                vdgvert: cmd, clicks_seen: clicks, mass: m, pulses: p.x, at: p.at, due: due + 100cs,
            ) else {
                goto abort(alarm: ALM_NO_FUEL);
            }
        },
    }
}

// The abort program, which a failed check in P64 or P66 selects: it holds the throttle at about
// the hover thrust, the least harm with no guidance, and ends. The alarm shows on the DSKY, and
// with every job ended the rope goes to P00.
job SAFING (priority: 30) {
    state start () {
        $dps::set_thrust(value: 12_000.0N);
        done;
    }
}
// end shared: rod

// ── Nouns 63 and 64 ─────────────────────────────────────────────────────────

// V16 N63: R1 the landing radar's altitude less the estimate's (blank: SERVICER doesn't keep
// it), R2 the altitude rate in tenths of ft/s, R3 the altitude in ft. V06 N64, P64's: R1 the
// seconds left to the target over the site, R2 and R3 as N63's.
sub noun(number: $dsky::NounNumber) -> bool {
    if number == 63 or number == 64 {
        let n = fix;
        let rate: dp<B16, ft/s> = n.hdot as dp<B16, ft/s>;
        let h: dp<B16, ft> = n.h as dp<B16, ft>;
        if number == 64 {
            $dsky::set(register: 1, value: Some(saturate((ttf / 1s) as $dsky::Digits)));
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

// ── The DAP ─────────────────────────────────────────────────────────────────

// What the DAP (below) works from, which guidance writes: GUIDE each pass, every 4 s, and ROD
// each second. The attitude changes slowly next to a DAP cycle, and the gimbal-to-body elements
// don't depend on the inner gimbal at all, the one P63 and P64 turn.
var commanded: Cdus = Cdus { x: 0.0rev, y: 0.0rev, z: 0.0rev };   // GUIDE's in P63 and P64, ROD's in P66
var jets5: int = 0o377;       // GUIDE's in P63 and P64, ROD's in P66
var jets6: int = 0o377;
var gp: Gp = Gp { m11: 0.0, m21: ~0.99994, m31: 0.0, m22: 0.0, m32: ~0.99994 };   // GUIDE's in P63 and P64, ROD's in P66

// shared: dap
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

// shared: trim
// ── The GTS trim ────────────────────────────────────────────────────────────

// The trim gimbal (GTS, docs/nassp.md 1b). With the CoG off the thrust axis the DPS torques the
// LM and the DAP's U and V jets fire against it, more to one side than the other. The DAP counts
// them (shots_u, shots_v: + less −), and each second LRREAD's `trimmed` adds the last second's to
// each axis's net, body pitch from U less V and roll from U plus V (wu = r + q, wv = r − q): net
// + firings mean a − torque the jets hold against, which a + drive trims out. Past GTS_NET a
// drive turns the gimbal for the second to the next pass, 0.2 deg, about 70 Nm, and clears that
// axis's net; the pass after a drive only stops it, and drops what the jets fired while the
// gimbal moved. The limit cycle alone, with the CoG on the axis, nets less than GTS_NET.
//
// In LRREAD and not the DAP or a job of its own, for the load: each DAP mct costs SERVICER's
// wake one for each DAP run in its response bound, so examples/trim.moon's law in the DAP is
// far over it (E1008), and a job of its own costs SERVICER its switch and blocking. A restart
// stops the drive (GOJAM clears channel 12) until the next pass.
const GTS_NET: int = 6;
var seen_u: int = 0;      // LRREAD's: shots_u and shots_v at the last pass
var seen_v: int = 0;
var net_p: int = 0;       // LRREAD's: the pitch and roll firings since each axis's last drive
var net_r: int = 0;
var drove: bool = false;  // LRREAD's: the last pass drove the gimbal

sub drive(n: int) -> $dps::Drive {
    if n > GTS_NET {
        return $dps::Drive::Plus;
    }
    if n < -GTS_NET {
        return $dps::Drive::Minus;
    }
    return $dps::Drive::Hold;
}

// Each second, in LRREAD: the last second's U and V firings into each axis's net, and a drive
// of the axes past GTS_NET, or, the pass after a drive, the stop.
sub trim() {
    let u = wrap(shots_u - seen_u);
    let v = wrap(shots_v - seen_v);
    seen_u = shots_u;
    seen_v = shots_v;
    if drove {
        drove = false;
        $dps::trim(pitch: $dps::Drive::Hold, roll: $dps::Drive::Hold);
        return;
    }
    net_p = wrap(net_p + u - v);
    net_r = wrap(net_r + u + v);
    let pitch = drive(n: net_p);
    let roll = drive(n: net_r);
    if pitch != $dps::Drive::Hold {
        net_p = 0;
        drove = true;
    }
    if roll != $dps::Drive::Hold {
        net_r = 0;
        drove = true;
    }
    $dps::trim(pitch: pitch, roll: roll);
}

// end shared: trim

// What the program puts on the LM descent list (semantics 9.5): navigation's state vector
// and its time, the site, the mass and guidance's time to go, and the attitude the DAP holds,
// a CDU a word. Ground sees them every 2 s. Not the body rates, as p66.moon sends: OMEGAP and OMEGAQ
// share a slot, and the stub that sends them is 5 words of bank 03 the test build has no room for
// (E0819).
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
}

program P63 (number: 63, abort: SAFE) { SERVICER, LRREAD, GUIDE, DAPREAD, DAPFIRE }
program P64 (number: 64, abort: SAFE) { SERVICER, LRREAD, GUIDE, DAPREAD, DAPFIRE }
program P66 (number: 66, abort: SAFE) { SERVICER, LRREAD, ROD, DAPREAD, DAPFIRE }
program SAFE (number: 71) { SAFING }

// Not `goto $program::select`, whose target the load check can't see: selected by name, P63 is
// one of the programs that all list SERVICER, so no select after it starts SERVICER again.
state main () {
    $core::select(P63);
    done;
}
