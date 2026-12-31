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
// mass, which it then lowers by the propellant that burnt. Noun 60 is a `var`.
//
// Simplified against Luminary, until the language has what they need:
//   - one horizontal axis, and the IMU's attitude as a fixed cosine and sine: no vectors, `dot`,
//     `unit` or `abval`, and no matrices for CDU*NBSM, so the PIPA's thrust axis stands for the
//     |ΔV| Luminary measures;
//   - the PIPA, the ROD switch, ATT HOLD and the throttle are module-level `var`s, not `$pipa`,
//     `$lm` and `$dps::set_thrust`, and the PIPA and the clock aren't read together;
//   - no landing radar update of the altitude, no MINFORCE / MAXFORCE beyond the throttle's range,
//     no PIPA bias, and noun 60 isn't shown;
//   - `ROD` starts with `wait(for:)`: a `wait_until` there makes the overlay verifier panic.
//
// The test flies a scripted descent: `PLANT` is the LM, applying the throttle and gravity every
// 10 cs and counting the PIPA's pulses; `CREW` clicks the ROD switch down at 1 s, which enters
// P66 at P64's pass at 2 s, and at 3 s and 4 s. At 9 s, `finish` checks that the LM descends at
// the commanded rate, 1.12 m/s at the entry less 3 ft/s, and that navigation's altitude is within
// 3 m of the truth. The slots are the commanded rate, navigation's rate and the true rate in cm/s,
// then navigation's altitude and the true altitude in metres. They move by a few cm/s between
// runs of the suite, so the test checks the tolerances, not the values.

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
const CS:       sp<B-6, s>  = ~0.01s;       // a centisecond in seconds (E0140: no cs-to-s conversion)

// ── Hardware, stubbed ───────────────────────────────────────────────────────

var pipa_x: int = 0;          // PLANT's: PIPA X (the thrust axis), a running total of pulses
var clicks_total: int = 0;    // CREW's: the ROD switch, +1 or −1 a click (DESCBITS' RODCOUNT)
var att_hold: bool = true;    // the mode control switch: ATT HOLD, not AUTO (channel 31 bit 13)
var cos_tilt: Frac = ~0.96;   // the IMU: the thrust axis's cosine with the local vertical
var sin_tilt: Frac = ~0.28;   //   and its sine, in the one horizontal axis this models

var thrust: Thrust = 12_000.0N;   // ROD's: the throttle command

// ── Navigation ──────────────────────────────────────────────────────────────

// The state navigation keeps, and the PIPA total and time it's valid at.
type Nav = {
    h:     Altitude,
    hdot:  Vel,
    vh:    Vel,       // the horizontal velocity, in the tilt's plane
    pipa:  int,
    at:    time,
};

// Bring `nav` up to now: the PIPA's pulses since, along the thrust axis, and gravity's part.
sub integrate(nav: Nav) -> Nav {
    let pipa = pipa_x;
    let now = $clock::now();
    let dv = KPIP * wrap(pipa - nav.pipa);
    let cs = saturate((now - nav.at) as sp<B9, cs>);
    let dt = saturate(((cs as sp<B9>) * CS) as Step);
    let hdot = saturate(nav.hdot + dv * cos_tilt - LUNAR_G * dt);
    return Nav {
        h:    saturate(nav.h + saturate((nav.hdot + hdot) / 2) * dt),   // at the mean rate
        hdot: hdot,
        vh:   saturate(nav.vh + dv * sin_tilt),
        pipa: pipa,
        at:   now,
    };
}

// ── P64, stubbed: navigation and the switch to P66 ──────────────────────────

var nav: Nav = Nav { h: 120.0m, hdot: -1.0m/s, vh: 0.0m/s, pipa: 0, at: 0cs };   // SERVICER's
var p64_clicks: int = 0;      // SERVICER's: the switch's total when P64 began

job SERVICER (priority: 20) {
    state start () {
        p64_clicks = clicks_total;
        goto pass(n: Nav { h: 120.0m, hdot: -1.0m/s, vh: 0.0m/s, pipa: pipa_x, at: $clock::now() });
    }
}

// Every 2 s: navigate, then as GUILDENSTERN does, enter P66 in ATT HOLD once the switch has
// been clicked.
state pass (n: Nav) {
    let next = integrate(nav: n);
    nav = next;
    if att_hold and clicks_total != p64_clicks {
        goto $program::select(next: P66);
    }
    goto wait_until(time: n.at + 200cs) then goto pass(n: next);
}

// ── P66 ─────────────────────────────────────────────────────────────────────

type N60 = { vh: Rate, hdot: Rate, h: Altitude };
var n60: N60 = N60 { vh: 0.0m/s, hdot: 0.0m/s, h: 0.0m };   // ROD's: noun 60, for the DSKY
var vdg: Rate = 0.0m/s;      // ROD's: VDGVERT, the commanded rate, for the downlink

job ROD (priority: 22) {
    // STARTP66: hold the rate it's descending at. The click that entered P66 counts, since
    // RODCOMP adds RODCOUNT, which P64 didn't zero.
    state start () {
        let n = nav;
        goto wait(for: 100cs) then goto rodcomp(
            nav: n, vdgvert: saturate((n.hdot as Rate) as Cmd), clicks_seen: p64_clicks,
            mass: LM_MASS, due: $clock::now() + 200cs);
    }
}

// RODCOMP, every second.
state rodcomp (nav: Nav, vdgvert: Cmd, clicks_seen: int, mass: Mass, due: time) {
    // The crew's clicks since the last pass move the commanded rate.
    let clicks = clicks_total;
    let cmd = saturate((vdgvert + RODSCALE * wrap(clicks - clicks_seen)) as Cmd);

    let n = integrate(nav: nav);
    let dt = saturate((((n.at - nav.at) as sp<B9, cs> as sp<B9>) * CS) as Step);

    // The acceleration that brings the rate to the command in TAUROD, along the thrust axis.
    let up  = saturate(((cmd - n.hdot) * INV_TAU) as Accel) + LUNAR_G;
    let afc = saturate((up / cos_tilt) as Accel);
    // Lag compensation, from the acceleration the PIPA measured.
    let measured = saturate((KPIP * wrap(n.pipa - nav.pipa) / dt) as Accel);
    let lagged = saturate((afc + (afc - measured) * LAG_TAU) as Accel);
    // Mass times acceleration, into the throttling range (Luminary clamps the acceleration to
    // MINFORCE / MASS .. MAXFORCE / MASS, the same thing).
    let f = saturate((mass * lagged) as Thrust);
    thrust = f;
    // The propellant the last second burnt.
    let m = saturate(mass - (f / VE * dt) as Mass);

    n60 = N60 { vh: saturate(n.vh as Rate), hdot: saturate(n.hdot as Rate), h: n.h };
    vdg = cmd;

    goto wait_until(time: due) then goto rodcomp(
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

// The LM as the test flies it: PLANT applies the throttle command and gravity every 10 cs,
// keeps the true altitude and rate, and counts the PIPA's pulses along the thrust axis.
const PLANT_DT: sp<B0, s> = ~0.1s;

var dv_left: dp<B-6, m/s> = 0.0m/s;   // PLANT's: what the PIPA hasn't counted yet
var true_hdot: Vel = -1.0m/s;         // PLANT's
var true_h: Altitude = 120.0m;        // PLANT's

task PLANT (every: 10cs) {
    sub run() {
        let a = saturate((thrust / LM_MASS) as Accel);
        let dv = saturate(dv_left + a * PLANT_DT);
        let n = saturate((dv / KPIP) as int);
        dv_left = saturate((dv - KPIP * n) as dp<B-6, m/s>);
        pipa_x = wrap(pipa_x + n);
        true_hdot = saturate(true_hdot + a * PLANT_DT * cos_tilt - LUNAR_G * PLANT_DT);
        true_h = saturate(true_h + true_hdot * PLANT_DT);
    }
}

// The crew: a click down at 1 s, which enters P66 at the next pass, and two more at 3 s and 4 s.
type Ticks = int in 0 .. 100;
var ticks: Ticks = 0;     // CREW's

task CREW (every: 100cs) {
    sub run() {
        ticks = saturate((ticks + 1) as Ticks);
        if ticks == 1 or ticks == 3 or ticks == 4 {
            clicks_total = wrap(clicks_total - 1);
        }
    }
}

job CHECK (priority: 10) {
    state start () {
        goto wait(for: 900cs) then goto finish;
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
    $tests::set_raw(slot: 5, value: (thrust as sp<B16, N>) as int);
    $core::disarm(PLANT);
    $core::disarm(CREW);
    $core::stop(ROD);
    if abs(true_hdot - vdg) > 0.125m/s {
        goto $tests::fail(code: 1);
    }
    if abs(n60.h - true_h) > 3.0m {
        goto $tests::fail(code: 2);
    }
    goto $tests::pass;
}

state main () {
    let now = $clock::now();
    $core::arm(PLANT, at: now);
    $core::arm(CREW, at: now + 100cs);
    $core::start(CHECK);
    goto $program::select(next: P64);
}
