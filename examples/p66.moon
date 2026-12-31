// expect: TESTW0 = -203
// expect: TESTW1 = -200
// expect: TESTW2 = -202
// expect: TESTW3 = 107
// expect: TESTW4 = 106
// expect: TESTW5 = 12460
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
// mass, which it then lowers by the propellant that burnt. Noun 60 is a `var`.
//
// Simplified against Luminary, until the language has what they need:
//   - one horizontal axis, and the IMU's attitude as a fixed cosine and sine: no vectors, `dot`,
//     `unit` or `abval`, and no matrices for CDU*NBSM, so the PIPA's thrust axis stands for the
//     |ΔV| Luminary measures;
//   - the PIPA, the ROD switch, ATT HOLD and the throttle are module-level `var`s, not `$pipa`,
//     `$lm` and `$dps::set_thrust`, and the PIPA's time is the count of PLANT's steps;
//   - no landing radar update of the altitude, no MINFORCE / MAXFORCE beyond the throttle's range,
//     no PIPA bias, and noun 60 isn't shown;
//   - `ROD` has one `wait_until`, in a state of its own: a second makes the overlay verifier panic.
//
// The test flies a scripted descent: `PLANT` is the LM, applying the throttle and gravity every
// 10 cs and counting the PIPA's pulses; `CREW` clicks the ROD switch down at 1 s, which enters
// P66 at P64's pass at 2 s, and at 3 s and 4 s. At 8.75 s, `finish` checks that the LM descends
// at the commanded rate, 1.12 m/s at the entry less 3 ft/s, and that navigation's altitude is
// within 3 m of the truth. The slots are the commanded rate, navigation's rate and the true rate
// in cm/s, navigation's altitude and the true altitude in metres, and the thrust in newtons.
// Every job wakes 3 cs after one of PLANT's steps, so every build flies the same descent: the
// values are exact.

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

// ── Hardware, stubbed ───────────────────────────────────────────────────────

// PLANT's: PIPA X (the thrust axis), a running total of pulses, and the number of PLANT's steps
// it counts: read together, as RODCOMP reads the PIPAs and TIME under INHINT.
type Pipa = { pulses: int, step: int };
var pipa: Pipa = Pipa { pulses: 0, step: 0 };
var clicks_total: int = 0;    // CREW's: the ROD switch, +1 or −1 a click (DESCBITS' RODCOUNT)
var att_hold: bool = true;    // the mode control switch: ATT HOLD, not AUTO (channel 31 bit 13)
var cos_tilt: Frac = ~0.96;   // the IMU: the thrust axis's cosine with the local vertical
var sin_tilt: Frac = ~0.28;   //   and its sine, in the one horizontal axis this models

var thrust: Thrust = 12_000.0N;   // ROD's: the throttle command

// ── Navigation ──────────────────────────────────────────────────────────────

// The state navigation keeps, and the PIPA reading it's valid at.
type Nav = {
    h:     Altitude,
    hdot:  Vel,
    vh:    Vel,       // the horizontal velocity, in the tilt's plane
    pipa:  Pipa,
};

// The time between two PIPA readings.
sub elapsed(from: Pipa, to: Pipa) -> Step {
    return saturate((PLANT_DT * wrap(to.step - from.step)) as Step);
}

// Bring `nav` up to the PIPA's last reading: its pulses since, along the thrust axis, and
// gravity's part.
sub integrate(nav: Nav) -> Nav {
    let p = pipa;
    let dv = KPIP * wrap(p.pulses - nav.pipa.pulses);
    let dt = elapsed(from: nav.pipa, to: p);
    let hdot = saturate(nav.hdot + dv * cos_tilt - LUNAR_G * dt);
    return Nav {
        h:    saturate(nav.h + saturate((nav.hdot + hdot) / 2) * dt),   // at the mean rate
        hdot: hdot,
        vh:   saturate(nav.vh + dv * sin_tilt),
        pipa: p,
    };
}

// ── P64, stubbed: navigation and the switch to P66 ──────────────────────────

var nav: Nav = Nav { h: 120.0m, hdot: -1.0m/s, vh: 0.0m/s, pipa: Pipa { pulses: 0, step: 0 } };   // SERVICER's
var p64_clicks: int = 0;      // SERVICER's: the switch's total when P64 began

job SERVICER (priority: 20) {
    state start () {
        p64_clicks = clicks_total;
        let n = Nav { h: 120.0m, hdot: -1.0m/s, vh: 0.0m/s, pipa: Pipa { pulses: 0, step: 0 } };
        goto pass(n: n, due: EPOCH + 203cs);
    }
}

// Every 2 s: navigate, then as GUILDENSTERN does, enter P66 in ATT HOLD once the switch has
// been clicked.
state pass (n: Nav, due: time) {
    let next = integrate(nav: n);
    nav = next;
    if att_hold and clicks_total != p64_clicks {
        goto $program::select(next: P66);
    }
    goto wait_until(time: due) then goto pass(n: next, due: due + 200cs);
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
        goto rodwait(nav: n, vdgvert: saturate((n.hdot as Rate) as Cmd), clicks_seen: p64_clicks,
            mass: LM_MASS, due: EPOCH + 303cs);
    }
}

// Waits for RODCOMP's next pass. One state for every wait: a second `wait_until` in `ROD` makes
// the overlay verifier panic.
state rodwait (nav: Nav, vdgvert: Cmd, clicks_seen: int, mass: Mass, due: time) {
    goto wait_until(time: due) then goto rodcomp(
        nav: nav, vdgvert: vdgvert, clicks_seen: clicks_seen, mass: mass, due: due);
}

// RODCOMP, every second.
state rodcomp (nav: Nav, vdgvert: Cmd, clicks_seen: int, mass: Mass, due: time) {
    // The crew's clicks since the last pass move the commanded rate.
    let clicks = clicks_total;
    let cmd = saturate((vdgvert + RODSCALE * wrap(clicks - clicks_seen)) as Cmd);

    let n = integrate(nav: nav);
    let dt = elapsed(from: nav.pipa, to: n.pipa);

    // The acceleration that brings the rate to the command in TAUROD, along the thrust axis.
    let up  = saturate(((cmd - n.hdot) * INV_TAU) as Accel) + LUNAR_G;
    let afc = saturate((up / cos_tilt) as Accel);
    // Lag compensation, from the acceleration the PIPA measured.
    let measured = saturate((KPIP * wrap(n.pipa.pulses - nav.pipa.pulses) / dt) as Accel);
    let lagged = saturate((afc + (afc - measured) * LAG_TAU) as Accel);
    // Mass times acceleration, into the throttling range (Luminary clamps the acceleration to
    // MINFORCE / MASS .. MAXFORCE / MASS, the same thing).
    let f = saturate((mass * lagged) as Thrust);
    thrust = f;
    // The propellant the last second burnt.
    let m = saturate(mass - (f / VE * dt) as Mass);

    n60 = N60 { vh: saturate(n.vh as Rate), hdot: saturate(n.hdot as Rate), h: n.h };
    vdg = cmd;

    goto rodwait(nav: n, vdgvert: cmd, clicks_seen: clicks, mass: m, due: due + 100cs);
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

// The time the test's world starts: PLANT steps at EPOCH + 10 cs, 20 cs, ..., and every job
// wakes 3 cs after a step, so what it reads (the PIPA, the clicks) and when its throttle
// command reaches PLANT don't depend on how long the code before took: every build of the
// program flies the same descent.
const EPOCH: time = 20cs;

var dv_left: dp<B-6, m/s> = 0.0m/s;   // PLANT's: what the PIPA hasn't counted yet
var true_hdot: Vel = -1.0m/s;         // PLANT's
var true_h: Altitude = 120.0m;        // PLANT's

task PLANT (every: 10cs) {
    sub run() {
        let a = saturate((thrust / LM_MASS) as Accel);
        let dv = saturate(dv_left + a * PLANT_DT);
        let n = saturate((dv / KPIP) as int);
        dv_left = saturate((dv - KPIP * n) as dp<B-6, m/s>);
        pipa = Pipa { pulses: wrap(pipa.pulses + n), step: wrap(pipa.step + 1) };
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
    // The world starts at EPOCH, a constant: so it must be in the future here.
    if $clock::now() >= EPOCH {
        goto $tests::fail(code: 3);
    }
    $core::arm(PLANT, at: EPOCH + 10cs);
    $core::arm(CREW, at: EPOCH + 100cs);
    $core::start(CHECK);
    goto $program::select(next: P64);
}
