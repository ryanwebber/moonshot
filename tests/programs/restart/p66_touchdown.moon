// P66's touchdown across restarts, in the harness's world: tests/programs/restart/p66_rod.moon's
// ROD and tests/programs/restart/dap.moon's DAP, selected together as P66, with the LM 0.3 m up
// descending at 1 m/s and turning at 3 deg/s in yaw. ROD commands 1.25 m/s down, so its thrust
// stays under the LM's weight and the ground holds the LM once it is down, at about 27 cs of AGC
// time. ROD's passes are at its start and at 20 and 40 cs, and the run ends at 50 cs. On the
// ground the PIPAs count the stop, so ROD's navigation, in its parameters, finds the LM at rest:
// `finish` fails unless its last pass measures the rate within 0.3125 m/s of 0 and the command
// is still the one it started with. A restart reruns a pass from the same navigation, reading the
// PIPA afresh, or drops a DAP run's stores (dap.moon says what that does to the DAP); either way
// the LM lands as it would undisturbed, and the DAP holds the attitude. The slots are
// navigation's rate in cm/s and the last pass's thrust in newtons.
// world: altitude 0.3m, velocity -1 0 0 m/s, mass 7500kg, rate 3 0 0 deg/s
// expect-world: touchdown 0.2 .. 0.4 s, touchdown-rate -1.4 .. -1.05 m/s, touchdown-horizontal 0 .. 0.01 m/s
// expect-world: rate 0 .. 0 m/s, altitude 0 .. 0.01 m, holds 0 0 0 deg within 1.5 deg from 0s
// restart-at: ROD::rodcomp.body, hit 2
// restart-at: ROD::rodcomp.save, hit 2, after 6 cycles
// restart-at: DAP.run.body, hit 3
// restart-at: $program::select.save, hit 1, after 6 cycles

type Rate     = sp<B9, m/s>;
type Vel      = dp<B9, m/s>;
type Altitude = dp<B14, m>;
type Accel    = sp<B4, m/s2>;
type Thrust   = sp<B16, N> in 4_500.0N .. 27_000.0N;
type Mass     = sp<B15, kg>;
type Cmd      = Rate in -10.0m/s .. 3.0m/s;
type Step     = sp<B2, s>;
type Pass     = int in 0 .. 2;

const KPIP:     sp<B-6, m/s> = ~0.01m/s;
const INV_TAU:  sp<B0, Hz>  = ~0.6667Hz;
const LUNAR_G:  Accel       = ~1.62m/s2;
const VE:       sp<B12, m/s> = 3_050.0m/s;
const LM_MASS:  Mass        = 7_500.0kg;

type Nav = { h: Altitude, hdot: Vel, pulses: int, at: time };

sub elapsed(from: time, to: time) -> Step {
    return saturate(saturate(wrap(to - from) as sp<B14, cs>) as Step);
}

sub integrate(nav: Nav) -> Nav {
    let p = $pipa::read();
    let dv = KPIP * wrap(p.x - nav.pulses);
    let dt = elapsed(from: nav.at, to: p.at);
    let hdot = saturate(nav.hdot + dv - LUNAR_G * dt);
    return Nav {
        h:      saturate(nav.h + saturate((nav.hdot + hdot) / 2) * dt),
        hdot:   hdot,
        pulses: p.x,
        at:     p.at,
    };
}

var thrust: Thrust = 4_500.0N;   // ROD's: the last pass's

// Above the DSKY job (24), as in p66_rod.moon; every 20 cs, as the DAP leaves 15 cs too little.
job ROD (priority: 25, period: 20cs) {
    state start () {
        $dps::engine_on();
        goto rodcomp(nav: Nav { h: ~0.3m, hdot: -1.0m/s, pulses: 0, at: 0cs }, vdg: -1.25m/s, mass: LM_MASS, pass: 0);
    }
}

state rodcomp (nav: Nav, vdg: Cmd, mass: Mass, pass: Pass) {
    let n = integrate(nav: nav);
    let dt = elapsed(from: nav.at, to: n.at);
    let afc = saturate(((vdg - n.hdot) * INV_TAU) as Accel) + LUNAR_G;
    let f = saturate((mass * afc) as Thrust);
    $dps::set_thrust(value: f);
    thrust = f;
    let m = saturate(mass - (f / VE * dt) as Mass);
    if pass == 2 {
        goto finish(hdot: saturate(n.hdot as Rate), vdg: vdg);
    }
    goto wait_until(time: 20cs * (pass + 1)) then goto rodcomp(
        nav: n, vdg: vdg, mass: m, pass: saturate((pass + 1) as Pass));
}

state finish (hdot: Rate, vdg: Cmd) {
    // On the ground: the PIPAs counted the stop, so navigation has the LM at rest.
    if abs(hdot) > 0.3125m/s {
        goto $tests::fail(code: 1);
    }
    if vdg != -1.25m/s {
        goto $tests::fail(code: 2);
    }
    $tests::set_raw(slot: 0, value: (hdot * 100) as int);
    $tests::set_raw(slot: 1, value: (thrust as sp<B16, N>) as int);
    goto wait_until(time: 50cs) then goto land;
}

state land () {
    $core::disarm(DAP);
    goto $tests::pass;
}

// The DAP, as in dap.moon, holding the attitude the LM starts at.
type Angle = $imu::Angle;
type Cdus  = $imu::Cdus;
type Turn  = sp<B-4, rev/s>;
type Gain  = sp<B7, s2/rev>;
type Fire  = int in -1 .. 1;

const PER_CYCLE: sp<B4, Hz> = 10.0Hz;
const LEAD:      sp<B0, s> = ~0.2s;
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

var last_x: Angle = 0.0rev;   // DAP's: the last cycle's CDUs and time
var last_y: Angle = 0.0rev;
var last_z: Angle = 0.0rev;
var last_at: time = 0cs;
var fired_p: Fire = 0;        // DAP's: what each axis fired last cycle
var fired_u: Fire = 0;
var fired_v: Fire = 0;

sub decide(e: Angle, w: Turn, over: Turn, under: Turn, brake: Gain, band: Angle) -> Fire {
    if w > over {
        return -1;
    }
    if w < -over {
        return 1;
    }
    let braked = saturate(e - saturate((w * abs(w) * brake) as Angle));
    let ahead = saturate(braked - saturate((w * LEAD) as Angle));
    if ahead > band and w <= under {
        return 1;
    }
    if ahead < -band and w >= -under {
        return -1;
    }
    return 0;
}

sub torque(n: int in -2 .. 2) -> $rcs::Torque {
    if n > 0 {
        return $rcs::Torque::Plus;
    }
    if n < 0 {
        return $rcs::Torque::Minus;
    }
    return $rcs::Torque::None;
}

task DAP (every: 10cs, timer: Timer::T5) {
    sub run() {
        let c = $imu::task_cdus();
        let at = $clock::now();
        let before = Cdus { x: last_x, y: last_y, z: last_z };
        let gap = wrap(at - last_at);
        last_x = c.x;
        last_y = c.y;
        last_z = c.z;
        last_at = at;
        if gap < 9cs or gap > 11cs {
            fired_p = 0;
            fired_u = 0;
            fired_v = 0;
            $rcs::off();
            return;
        }
        let want = Cdus { x: 0.0rev, y: 0.0rev, z: 0.0rev };
        let m = $att::gimbal_to_body(cdus: c);
        let e = $att::to_body(m: m, d: Cdus { x: wrap(want.x - c.x), y: wrap(want.y - c.y), z: wrap(want.z - c.z) });
        let d = $att::to_body(m: m, d: Cdus { x: wrap(c.x - before.x), y: wrap(c.y - before.y), z: wrap(c.z - before.z) });
        var p: Fire = 0;
        var u: Fire = 0;
        var v: Fire = 0;
        if fired_p == 0 {
            p = decide(e: e.p, w: saturate((d.p * PER_CYCLE) as Turn), over: P_OVER, under: P_UNDER, brake: P_BRAKE, band: P_BAND);
        }
        let eu: Angle = e.q / 2 + e.r / 2;   // U and V: body Y and Z turned 45°, halved
        let ev: Angle = e.r / 2 - e.q / 2;
        let du: Angle = d.q / 2 + d.r / 2;
        let dv: Angle = d.r / 2 - d.q / 2;
        if fired_u == 0 {
            u = decide(e: eu, w: saturate((du * PER_CYCLE) as Turn), over: UV_OVER, under: UV_UNDER, brake: UV_BRAKE, band: UV_BAND);
        }
        if fired_v == 0 {
            v = decide(e: ev, w: saturate((dv * PER_CYCLE) as Turn), over: UV_OVER, under: UV_UNDER, brake: UV_BRAKE, band: UV_BAND);
        }
        fired_p = p;
        fired_u = u;
        fired_v = v;
        $rcs::fire(yaw: torque(n: p), pitch: torque(n: clamp(u - v, lo: -2, hi: 2)), roll: torque(n: clamp(u + v, lo: -2, hi: 2)));
        $fdai::show(e: e);
    }
}

job SAFING (priority: 30) {
    state start () {
        goto $tests::fail(code: 9);
    }
}

program P66 (number: 66, abort: SAFE) { ROD, DAP }
program SAFE (number: 71) { SAFING }

state main () {
    goto $program::select(next: P66);
}
