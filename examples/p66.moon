// world: altitude 120m, velocity -1 0 0 m/s, mass 7500kg
// expect-world: rate -2.05 .. -1.8 m/s, altitude 104 .. 110 m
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
// (1.5 s), compensates for the engine's lag from the acceleration the PIPA measured, and commands
// the thrust that gives it at the LM's mass, which it then lowers by the propellant that burnt.
// Noun 60 is a `var`, which both programs write, as Luminary sets HDOTDISP in P64 and P66: their
// jobs never run together. The hardware is the stdlib's: `$pipa::read` for the PIPA and the time
// it was read, `$lm` for the ROD switch and ATT HOLD, and `$dps` for the engine and the throttle.
//
// Simplified against Luminary, until the language and the test world have what they need:
//   - the thrust axis is vertical, stable-member X, as the harness's world flies it: no
//     vectors, `dot`, `unit` or `abval`, and no sines, cosines or matrices for CDU*NBSM, so
//     `$imu::cdus` isn't read, there's no division by the thrust axis's cosine with the vertical,
//     and PIPA X stands for the |ΔV| Luminary measures; noun 60's horizontal rate is PIPA Y's;
//   - no landing radar update of the altitude, no MINFORCE / MAXFORCE beyond the throttle's range,
//     no PIPA bias, and noun 60 isn't shown.
//
// The test flies the descent in the harness's world (crates/harness/src/world.rs), outside the
// rope: the LM starts 120 m up, descending at 1 m/s, the throttle's pulses drive its engine, and
// its PIPAs count what it senses. The `input:` lines are the crew: ATT HOLD from 0.1 s, and the
// ROD switch clicked down at 1.2 s, which enters P66 at P64's pass at 2 s, and at 3.2 s and 4.2 s.
// At 8.75 s `finish` checks that navigation's rate is within 0.125 m/s of the commanded rate,
// about 1 m/s at the entry less 3 ft/s, and the `expect-world:` line that the LM truly descends
// at it, at the altitude the flight gives. The slots, for a look, are the commanded rate and
// navigation's rate in cm/s and navigation's altitude in metres. They aren't `expect:`ed: a PIPA
// reading is timed by the clock, in whole cs, and the cs a job reads it in moves with how long the
// code before took, so two builds (poisoned and not) navigate a few cm/s apart.

type Rate     = sp<B9, m/s>;                  // HDOTDISP, VDGVERT
type Vel      = dp<B9, m/s>;                  // the velocity navigation integrates
type Altitude = dp<B14, m>;                   // to 1/16384 m: a 10 cs step at 0.1 m/s is 0.01 m
type Accel    = sp<B4, m/s2>;
type Thrust   = sp<B16, N> in 4_500.0N .. 27_000.0N;
type Mass     = sp<B15, kg>;
type Cmd      = Rate in -10.0m/s .. 3.0m/s;   // the commanded rate's limits
type Step     = sp<B2, s>;                    // the time between two passes

const RODSCALE: sp<B0, m/s> = ~0.3048m/s;     // 1 ft/s a click
const KPIP:     sp<B-6, m/s> = ~0.01m/s;      // a PIPA pulse
const INV_TAU:  sp<B0, Hz>  = ~0.6667Hz;      // 1 / TAUROD, 1.5 s
const LAG_TAU:  sp<B0>      = 0.25;           // LAG/TAU: the engine's lag over the response time
const LUNAR_G:  Accel       = ~1.62m/s2;
const VE:       sp<B12, m/s> = 3_050.0m/s;    // the DPS's exhaust velocity
const LM_MASS:  Mass        = 7_500.0kg;

// ── Navigation ──────────────────────────────────────────────────────────────

// The state navigation keeps, and the PIPA reading it's valid at: running totals of PIPA X's
// (up, the thrust axis) and PIPA Y's pulses, and the time it was read.
type Nav = {
    h:      Altitude,
    hdot:   Vel,
    vh:     Vel,       // the horizontal velocity, along stable-member Y
    pulses: int,
    across: int,
    at:     time,
};

// The time between two PIPA readings, in seconds: `as` converts the cs, multiplying by 1/100.
sub elapsed(from: time, to: time) -> Step {
    return saturate(wrap(to - from) as Step);
}

// Bring `nav` up to the PIPA: its pulses since, and gravity's part.
sub integrate(nav: Nav) -> Nav {
    let p = $pipa::read();
    let dv = KPIP * wrap(p.x - nav.pulses);
    let dt = elapsed(from: nav.at, to: p.at);
    let hdot = saturate(nav.hdot + dv - LUNAR_G * dt);
    return Nav {
        h:      saturate(nav.h + saturate((nav.hdot + hdot) / 2) * dt),   // at the mean rate
        hdot:   hdot,
        vh:     saturate(nav.vh + KPIP * wrap(p.y - nav.across)),
        pulses: p.x,
        across: p.y,
        at:     p.at,
    };
}

// ── P64, stubbed: navigation and the switch to P66 ──────────────────────────

var nav: Nav = Nav { h: 120.0m, hdot: -1.0m/s, vh: 0.0m/s, pulses: 0, across: 0, at: 0cs };   // SERVICER's
var p64_clicks: int = 0;      // SERVICER's: the switch's total when P64 began

job SERVICER (priority: 20, period: 200cs) {
    // P63 left the engine on and the throttle at 12 000 N, about the hover thrust. `nav` starts
    // as the world does, with the clock and the PIPAs at zero.
    state start () {
        $dps::engine_on();
        $dps::set_thrust(value: 12_000.0N);
        p64_clicks = $lm::rod_clicks();
        goto pass(n: nav, due: 200cs);
    }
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
        goto wait_until(time: 300cs) then goto rodcomp(
            nav: n, vdgvert: saturate((n.hdot as Rate) as Cmd), clicks_seen: p64_clicks,
            mass: LM_MASS, due: 300cs);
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
    let afc = saturate(((cmd - n.hdot) * INV_TAU) as Accel) + LUNAR_G;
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

// ── The check ───────────────────────────────────────────────────────────────

job CHECK (priority: 10) {
    state start () {
        goto wait_until(time: 875cs) then goto finish;
    }
}

// At 8.75 s, 4.5 s after the last click: navigation has the LM descending at the commanded
// rate. The world's truth is the `expect-world:` line's to check: the rope can't read it.
state finish () {
    $tests::set_raw(slot: 0, value: (vdg * 100) as int);
    $tests::set_raw(slot: 1, value: (n60.hdot * 100) as int);
    $tests::set_raw(slot: 2, value: (n60.h as sp<B14, m>) as int);
    $core::stop(ROD);
    if abs(n60.hdot - vdg) > 0.125m/s {
        goto $tests::fail(code: 1);
    }
    goto $tests::pass;
}

state main () {
    $core::start(CHECK);
    goto $program::select(next: P64);
}
