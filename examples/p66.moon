// input: 10cs 31 67777
// input: 120cs 16 00100
// input: 125cs 16 00000
// input: 320cs 16 00100
// input: 325cs 16 00000
// input: 420cs 16 00100
// input: 425cs 16 00000
//
// P66, the rate of descent phase of the landing, after Luminary099's
// LUNAR_LANDING_GUIDANCE_EQUATIONS.agc: GUILDENSTERN and STARTP66 (page 800), RODTASK and RODCOMP
// (pages 816-819). A first cut, written with what the language has today, to find what P66 needs.
//
// In P64, `SERVICER` navigates every 2 s and, as GUILDENSTERN does, selects P66 once the ROD
// switch has been clicked with the mode control in ATT HOLD. P66's `ROD` starts by holding the
// rate the LM is descending at (STARTP66), then every second, as RODCOMP: moves the commanded
// rate 1 ft/s for each click since its last pass, brings navigation up to date from the PIPA's
// pulses and gravity, works out the acceleration that takes the rate to the command in TAUROD
// (1.5 s), divides it by the thrust axis's cosine with the vertical, compensates for the engine's
// lag from the acceleration the PIPA measured, and commands the thrust that gives it at the LM's
// mass, which it then lowers by the propellant that burnt. Noun 60 is a `var`, which both
// programs write, as Luminary sets HDOTDISP in P64 and P66: their jobs never run together. The
// hardware is the stdlib's: `$pipa::read` for the PIPA and the time it was read, `$lm` for the
// ROD switch and ATT HOLD, and `$dps::set_thrust` for the throttle.
//
// Simplified against Luminary, until the language has what they need:
//   - one horizontal axis, and the IMU's attitude as a fixed cosine and sine: no vectors, `dot`,
//     `unit` or `abval`, and no sines, cosines or matrices for CDU*NBSM, so `$imu::cdus` isn't
//     read and the PIPA's thrust axis stands for the |ΔV| Luminary measures;
//   - no landing radar update of the altitude, no MINFORCE / MAXFORCE beyond the throttle's range,
//     no PIPA bias, and noun 60 isn't shown.
//
// The test flies a scripted descent: `PLANT` is the LM, taking the throttle's pulses and applying
// the thrust and gravity every 20 cs, and counting the PIPA's pulses into PIPAX. The `input:`
// lines are the crew: ATT HOLD from 0.1 s, and the ROD switch clicked down at 1 s, which enters
// P66 at P64's pass at 2 s, and at 3 s and 4 s (after EPOCH). At 8.75 s, `finish` checks that the
// LM descends at the commanded rate, about 1.1 m/s at the entry less 3 ft/s, and that navigation's
// rate is within 0.125 m/s and its altitude within 3 m of the truth. The slots, for a look, are the
// commanded rate, navigation's rate and the true rate in cm/s, navigation's altitude and the true
// altitude in metres, and the engine's thrust in newtons. They aren't `expect:`ed: a PIPA reading
// is timed by the clock, in whole cs, and the cs a job reads it in moves with how long the code
// before took, so two builds (poisoned and not) navigate a few cm/s apart.

type Rate     = sp<B9, m/s>;                  // HDOTDISP, VDGVERT
type Vel      = dp<B9, m/s>;                  // the velocity navigation integrates
type Altitude = dp<B14, m>;                   // to 1/16384 m: a 10 cs step at 0.1 m/s is 0.01 m
type Accel    = sp<B4, m/s2>;
type Thrust   = sp<B16, N> in 4_500.0N .. 27_000.0N;
type Mass     = sp<B15, kg>;
type Cmd      = Rate in -10.0m/s .. 3.0m/s;   // the commanded rate's limits
type Frac     = sp<B0>;                       // a direction cosine
type Step     = sp<B2, s>;                    // the time between two passes

const RODSCALE: sp<B0, m/s> = ~0.3048m/s;     // 1 ft/s a click
const KPIP:     sp<B-6, m/s> = ~0.01m/s;      // a PIPA pulse
const INV_TAU:  sp<B0, Hz>  = ~0.6667Hz;      // 1 / TAUROD, 1.5 s
const LAG_TAU:  sp<B0>      = 0.25;           // LAG/TAU: the engine's lag over the response time
const LUNAR_G:  Accel       = ~1.62m/s2;
const VE:       sp<B12, m/s> = 3_050.0m/s;    // the DPS's exhaust velocity
const LM_MASS:  Mass        = 7_500.0kg;
const COS_TILT: Frac        = ~0.96;          // the IMU: the thrust axis's cosine with the vertical
const SIN_TILT: Frac        = ~0.28;          //   and its sine, in the one horizontal axis this models

// ── Navigation ──────────────────────────────────────────────────────────────

// The state navigation keeps, and the PIPA reading it's valid at: PIPA X (the thrust axis), a
// running total of pulses, and the time it was read.
type Nav = {
    h:      Altitude,
    hdot:   Vel,
    vh:     Vel,       // the horizontal velocity, in the tilt's plane
    pulses: int,
    at:     time,
};

// The time between two PIPA readings, in seconds: `as` converts the cs, multiplying by 1/100.
sub elapsed(from: time, to: time) -> Step {
    return saturate(wrap(to - from) as Step);
}

// Bring `nav` up to the PIPA: its pulses since, along the thrust axis, and gravity's part.
sub integrate(nav: Nav) -> Nav {
    let p = $pipa::read();
    let dv = KPIP * wrap(p.x - nav.pulses);
    let dt = elapsed(from: nav.at, to: p.at);
    let hdot = saturate(nav.hdot + dv * COS_TILT - LUNAR_G * dt);
    return Nav {
        h:      saturate(nav.h + saturate((nav.hdot + hdot) / 2) * dt),   // at the mean rate
        hdot:   hdot,
        vh:     saturate(nav.vh + dv * SIN_TILT),
        pulses: p.x,
        at:     p.at,
    };
}

// ── P64, stubbed: navigation and the switch to P66 ──────────────────────────

var nav: Nav = Nav { h: 120.0m, hdot: -1.0m/s, vh: 0.0m/s, pulses: 0, at: 0cs };   // SERVICER's
var p64_clicks: int = 0;      // SERVICER's: the switch's total when P64 began

job SERVICER (priority: 20, period: 200cs) {
    // P63 left the throttle at 12 000 N, the hover thrust. Navigation starts from the PIPA 3 cs
    // into the world, as every later reading is 3 cs after a step of PLANT's.
    state start () {
        $dps::set_thrust(value: 12_000.0N);
        p64_clicks = $lm::rod_clicks();
        goto wait_until(time: EPOCH + 3cs) then goto navigate;
    }
}

state navigate () {
    let r = $pipa::read();
    let n = Nav { h: 120.0m, hdot: -1.0m/s, vh: 0.0m/s, pulses: r.x, at: r.at };
    goto pass(n: n, due: EPOCH + 203cs);
}

// Every 2 s: navigate, then as GUILDENSTERN does, enter P66 in ATT HOLD once the switch has
// been clicked.
state pass (n: Nav, due: time) {
    let next = integrate(nav: n);
    nav = next;
    n60 = N60 { vh: saturate(next.vh as Rate), hdot: saturate(next.hdot as Rate), h: next.h };
    if $lm::att_hold() and $lm::rod_clicks() != p64_clicks {
        goto $program::select(next: P66);
    }
    goto wait_until(time: due) then goto pass(n: next, due: due + 200cs);
}

// ── P66 ─────────────────────────────────────────────────────────────────────

type N60 = { vh: Rate, hdot: Rate, h: Altitude };
var n60: N60 = N60 { vh: 0.0m/s, hdot: 0.0m/s, h: 0.0m };   // SERVICER's in P64, ROD's in P66: noun 60
var vdg: Rate = 0.0m/s;      // ROD's: VDGVERT, the commanded rate, for the downlink

job ROD (priority: 22, period: 100cs) {
    // STARTP66: hold the rate it's descending at. The click that entered P66 counts, since
    // RODCOMP adds RODCOUNT, which P64 didn't zero.
    state start () {
        let n = nav;
        goto wait_until(time: EPOCH + 303cs) then goto rodcomp(
            nav: n, vdgvert: saturate((n.hdot as Rate) as Cmd), clicks_seen: p64_clicks,
            mass: LM_MASS, due: EPOCH + 303cs);
    }
}

// RODCOMP, every second.
state rodcomp (nav: Nav, vdgvert: Cmd, clicks_seen: int, mass: Mass, due: time) {
    // The crew's clicks since the last pass move the commanded rate.
    let clicks = $lm::rod_clicks();
    let cmd = saturate((vdgvert + RODSCALE * wrap(clicks - clicks_seen)) as Cmd);

    let n = integrate(nav: nav);
    let dt = elapsed(from: nav.at, to: n.at);

    // The acceleration that brings the rate to the command in TAUROD, along the thrust axis.
    let up  = saturate(((cmd - n.hdot) * INV_TAU) as Accel) + LUNAR_G;
    let afc = saturate((up / COS_TILT) as Accel);
    // Lag compensation, from the acceleration the PIPA measured.
    let measured = saturate((KPIP * wrap(n.pulses - nav.pulses) / dt) as Accel);
    let lagged = saturate((afc + (afc - measured) * LAG_TAU) as Accel);
    // Mass times acceleration, into the throttling range (Luminary clamps the acceleration to
    // MINFORCE / MASS .. MAXFORCE / MASS, the same thing).
    let f: Thrust = saturate(mass * lagged);
    $dps::set_thrust(value: f);
    // The propellant the last second burnt.
    let m = saturate(mass - (f / VE * dt) as Mass);

    n60 = N60 { vh: saturate(n.vh as Rate), hdot: saturate(n.hdot as Rate), h: n.h };
    vdg = cmd;

    goto wait_until(time: due + 100cs) then goto rodcomp(
        nav: n, vdgvert: cmd, clicks_seen: clicks, mass: m, due: due + 100cs);
}

job SAFING (priority: 30) {
    state start () {
        goto $tests::fail(code: 9);
    }
}

program P64 (number: 64, abort: SAFE) { SERVICER }
program P66 (number: 66, abort: SAFE) { ROD }
program SAFE (number: 71) { SAFING }

// ── The world, for the test ─────────────────────────────────────────────────

// The LM as the test flies it: every 20 cs PLANT takes the pulses the throttle sent (the THRUST
// counter, which yaAGC doesn't drain), applies the thrust and gravity, keeps the true altitude
// and rate, and counts the PIPA's pulses along the thrust axis into PIPAX.
const PLANT_DT: sp<B0, s> = ~0.2s;
const PER_PULSE: sp<B4, N> = ~12.532N;   // the throttle: 1 / BITPERF newtons a pulse

// The time the test's world starts: PLANT steps at EPOCH + 20 cs, 40 cs, ..., and every job
// wakes 3 cs after a step, so the PIPA it reads and when its throttle command reaches PLANT
// don't depend on how long the code before took, though the cs the reading is timed at can.
const EPOCH: time = 20cs;

type Pulses = int in 0 .. 3_500;
var engine: Pulses = 0;               // PLANT's: the throttle's position, in pulses
var dv_left: dp<B-6, m/s> = 0.0m/s;   // PLANT's: what the PIPA hasn't counted yet
var true_hdot: Vel = -1.0m/s;         // PLANT's
var true_h: Altitude = 120.0m;        // PLANT's

// The engine's thrust, in newtons.
sub thrust() -> Thrust {
    return saturate((PER_PULSE * engine) as Thrust);
}

task PLANT (every: 20cs) {
    sub run() {
        var sent: int = 0;
        var pulses: int = 0;
        @asm(effect: repeatable) CA (sent);     // 0: take the pulses sent and zero the counter
        @asm(effect: repeatable) XCH THRUST;
        @asm(effect: repeatable) TS (sent);
        engine = saturate((engine + sent) as Pulses);
        let a = saturate((thrust() / LM_MASS) as Accel);
        let dv = saturate(dv_left + a * PLANT_DT);
        let n = saturate((dv / KPIP) as int);
        dv_left = saturate((dv - KPIP * n) as dp<B-6, m/s>);
        @asm(effect: repeatable) CA PIPAX;
        @asm(effect: repeatable) TS (pulses);
        pulses = wrap(pulses + n);
        @asm(effect: repeatable) CA (pulses);
        @asm(effect: repeatable) TS PIPAX;
        true_hdot = saturate(true_hdot + a * PLANT_DT * COS_TILT - LUNAR_G * PLANT_DT);
        true_h = saturate(true_h + true_hdot * PLANT_DT);
    }
}

job CHECK (priority: 10) {
    state start () {
        goto wait_until(time: EPOCH + 875cs) then goto finish;
    }
}

// At 9 s, 5 s after the last click: the LM descends at the commanded rate, and navigation
// agrees with the truth.
state finish () {
    $tests::set_raw(slot: 0, value: (vdg * 100) as int);
    $tests::set_raw(slot: 1, value: (n60.hdot * 100) as int);
    $tests::set_raw(slot: 2, value: (true_hdot * 100) as int);
    $tests::set_raw(slot: 3, value: (n60.h as sp<B14, m>) as int);
    $tests::set_raw(slot: 4, value: (true_h as sp<B14, m>) as int);
    $tests::set_raw(slot: 5, value: (thrust() as sp<B16, N>) as int);
    $core::disarm(PLANT);
    $core::stop(ROD);
    if abs(true_hdot - vdg) > 0.125m/s {
        goto $tests::fail(code: 1);
    }
    if abs(n60.hdot - true_hdot) > 0.125m/s {
        goto $tests::fail(code: 4);
    }
    if abs(n60.h - true_h) > 3.0m {
        goto $tests::fail(code: 2);
    }
    goto $tests::pass;
}

state main () {
    // The world starts at EPOCH, a constant: so it must be in the future here.
    if $clock::now() >= EPOCH {
        goto $tests::fail(code: 3);
    }
    $core::arm(PLANT, at: EPOCH + 20cs);
    $core::start(CHECK);
    goto $program::select(next: P64);
}
