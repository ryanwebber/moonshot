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
// it was read, `$lm` for the ROD switch, ATT HOLD and the RHC, `$rcs` for the jets and the
// isolation valves, and `$dps` for the engine and the throttle.
//
// Simplified against Luminary, until the language and the test world have what they need:
//   - the thrust axis is vertical, stable-member X, as the harness's world flies it: no
//     vectors, `dot`, `unit` or `abval`, and no sines, cosines or matrices for CDU*NBSM, so
//     navigation doesn't read the CDUs (only the DAP does), there's no division by the thrust
//     axis's cosine with the vertical, and PIPA X stands for the |ΔV| Luminary measures; noun
//     60's horizontal rate is PIPA Y's;
//   - no landing radar update of the altitude, no MINFORCE / MAXFORCE beyond the throttle's range,
//     and no PIPA bias.
//
// This file is the flight program: `moonshot build --rope p66.bin examples/p66.moon` builds the
// rope NASSP flies, with no test code in it. Its test is p66.test.moon, the test side, which the
// test build adds to this same code (docs/testing.md): the harness's world, the crew's inputs and
// the check.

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

// The time between two PIPA readings, in seconds: `as` converts the cs, multiplying by 1/100,
// through sp<B14, cs> first, since the dp<B22, s> product of a dp<B28, cs> counts 1/64 s (W0009).
sub elapsed(from: time, to: time) -> Step {
    return saturate(saturate(wrap(to - from) as sp<B14, cs>) as Step);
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
        let open = $rcs::open();
        jets5 = open.ch5;
        jets6 = open.ch6;
        commanded = Cdus { x: 0.0rev, y: 0.0rev, z: 0.0rev };
        goto pass(n: nav, due: 200cs);
    }
}

// Every 2 s: navigate, then as GUILDENSTERN does, enter P66 in ATT HOLD once the switch has
// been clicked.
state pass (n: Nav, due: time) {
    let next = integrate(nav: n);
    nav = next;
    let open = $rcs::open();
    jets5 = open.ch5;
    jets6 = open.ch6;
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

// Above the DSKY job (24): below it, a key's work and DOWNRUPT's 5% hold ROD's wake past its
// 100 cs period (E1008).
job ROD (priority: 25, period: 100cs) {
    // STARTP66: hold the rate it's descending at. The click that entered P66 counts, since
    // RODCOMP adds RODCOUNT, which P64 didn't zero.
    state start () {
        let n = nav;
        commanded = Cdus { x: 0.0rev, y: 0.0rev, z: 0.0rev };
        let open = $rcs::open();
        jets5 = open.ch5;
        jets6 = open.ch6;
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
    let open = $rcs::open();
    jets5 = open.ch5;
    jets6 = open.ch6;

    goto wait_until(time: due + 100cs) then goto rodcomp(
        nav: n, vdgvert: cmd, clicks_seen: clicks, mass: m, due: due + 100cs);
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

// ── The DAP ─────────────────────────────────────────────────────────────────

// The digital autopilot's attitude hold, a T5 task every 100 ms that both programs list
// (tests/programs/dap_hold.moon tests it alone, and says how it works). Guidance commands the
// attitude: here P64 and P66 both hold the thrust axis vertical, stable-member X, as the
// simplifications above need. With the RHC out of detent the crew commands a rate instead, a
// fixed one about each axis the stick is pushed along, as Luminary's ATT HOLD does with the
// stick's switches (its proportional rate reads the RHC's counters, which we don't), and once
// it is let go the DAP holds the attitude it was at. It fires only the jets the isolation
// valves leave: a U or V pair with a jet closed fires the other alone.

type Angle = $imu::Angle;
type Cdus  = $imu::Cdus;
type Jets  = $rcs::Jets;
type Turn  = sp<B-4, rev/s>;
type Gain  = sp<B7, s2/rev>;
type Fire  = $rcs::Torque;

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
// The RHC commands 2 deg/s about P, and about U and V 1 deg/s for each of pitch and roll (halved,
// as U and V are), held to within half a kick.
const P_RHC:     Turn  = ~2.0deg/s;
const P_SLACK:   Turn  = ~0.53deg/s;
const UV_RHC:    Turn  = ~1.0deg/s;
const UV_SLACK:  Turn  = ~0.23deg/s;

var commanded: Cdus = Cdus { x: 0.0rev, y: 0.0rev, z: 0.0rev };   // SERVICER's in P64, ROD's in P66
var last_x: Angle = 0.0rev;   // DAP's: the last cycle's CDUs and time
var last_y: Angle = 0.0rev;
var last_z: Angle = 0.0rev;
var last_at: time = 0cs;
var fired_p: bool = false;   // DAP's: whether each axis fired last cycle
var fired_u: bool = false;
var fired_v: bool = false;
var hold_x: Angle = 0.0rev;   // DAP's: the CDUs where the crew last let the RHC go
var hold_y: Angle = 0.0rev;
var hold_z: Angle = 0.0rev;
var manual: bool = false;     // DAP's: whether the crew has steered, so the DAP holds there
var rate_p: Turn = 0.0rev/s;  // DAP's: the body rates, for the downlist
var rate_q: Turn = 0.0rev/s;
var rate_r: Turn = 0.0rev/s;
// The jets the crew's isolation valves leave (channel 32), which the DAP fires with: SERVICER
// reads them each pass and ROD each second, as Luminary's RCSMON does every 480 ms. Decoding them
// in the DAP every cycle, or in a task of its own, would take ROD's wake past its second.
var jets5: int = 0o377;       // SERVICER's in P64, ROD's in P66
var jets6: int = 0o377;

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

// Out of detent: the stick's rate, and the attitude to hold once it's let go.
sub steer(c: Cdus, wp: Turn, wu: Turn, wv: Turn) {
    let s = $lm::rhc();
    hold_x = c.x;
    hold_y = c.y;
    hold_z = c.z;
    manual = true;
    var p = Fire::None;
    var u = Fire::None;
    var v = Fire::None;
    if not fired_p {
        p = chase(w: wp, n: s.yaw, rate: P_RHC, slack: P_SLACK);
    }
    if not fired_u {
        u = chase(w: wu, n: clamp(s.pitch + s.roll, lo: -2, hi: 2), rate: UV_RHC, slack: UV_SLACK);
    }
    if not fired_v {
        v = chase(w: wv, n: clamp(s.roll - s.pitch, lo: -2, hi: 2), rate: UV_RHC, slack: UV_SLACK);
    }
    fire(p: p, u: u, v: v);
}

// Fires what the cycle chose, with the jets the valves leave, and keeps it for the next cycle.
sub fire(p: Fire, u: Fire, v: Fire) {
    fired_p = p != Fire::None;
    fired_u = u != Fire::None;
    fired_v = v != Fire::None;
    $rcs::fire_axes(jets: Jets { ch5: jets5, ch6: jets6 }, p: p, u: u, v: v);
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
            fired_p = false;
            fired_u = false;
            fired_v = false;
            $rcs::off();
            return;
        }
        let m = $att::gimbal_to_body(cdus: c);
        let d = $att::to_body(m: m, d: Cdus { x: wrap(c.x - before.x), y: wrap(c.y - before.y), z: wrap(c.z - before.z) });
        let wp = saturate((d.p * PER_CYCLE) as Turn);
        let du: Angle = d.q / 2 + d.r / 2;   // U and V: body Y and Z turned 45°, halved
        let dv: Angle = d.r / 2 - d.q / 2;
        let wu = saturate((du * PER_CYCLE) as Turn);
        let wv = saturate((dv * PER_CYCLE) as Turn);
        rate_p = wp;
        rate_q = saturate((d.q * PER_CYCLE) as Turn);
        rate_r = saturate((d.r * PER_CYCLE) as Turn);
        if $lm::rhc_out() {
            steer(c: c, wp: wp, wu: wu, wv: wv);
            return;
        }
        var p = Fire::None;
        var u = Fire::None;
        var v = Fire::None;
        var want = commanded;
        if manual {
            want = Cdus { x: hold_x, y: hold_y, z: hold_z };
        }
        let e = $att::to_body(m: m, d: Cdus { x: wrap(want.x - c.x), y: wrap(want.y - c.y), z: wrap(want.z - c.z) });
        if not fired_p {
            p = decide(e: e.p, w: wp, over: P_OVER, under: P_UNDER, brake: P_BRAKE, band: P_BAND);
        }
        let eu: Angle = e.q / 2 + e.r / 2;
        let ev: Angle = e.r / 2 - e.q / 2;
        if not fired_u {
            u = decide(e: eu, w: wu, over: UV_OVER, under: UV_UNDER, brake: UV_BRAKE, band: UV_BAND);
        }
        if not fired_v {
            v = decide(e: ev, w: wv, over: UV_OVER, under: UV_UNDER, brake: UV_BRAKE, band: UV_BAND);
        }
        fire(p: p, u: u, v: v);
    }
}


program P64 (number: 64, abort: SAFE) { SERVICER, DAP }
program P66 (number: 66, abort: SAFE) { ROD, DAP }
program SAFE (number: 71) { SAFING }

// What the DAP puts on the LM descent list (semantics 9.5), a word each: the attitude it holds
// and the body rates it measured. OMEGAP and OMEGAQ share a slot but not a var, so the
// compiler sends them through a stub of its own.
downlist {
    CDUXD: commanded.x,
    CDUYD: commanded.y,
    CDUZD: commanded.z,
    OMEGAP: rate_p,
    OMEGAQ: rate_q,
    OMEGAR: rate_r,
}

// ── The DSKY ────────────────────────────────────────────────────────────────

const TENTHS_FT_S: sp<B6, s/m> = ~32.8084s/m;   // m/s to tenths of a ft/s: XXXX.X
const FT_PER_M:    sp<B2>      = ~3.28084;      // XXXXX ft

// V06 N60 and V16 N60, as Luminary's noun 60: R1 the horizontal rate, R2 the altitude rate, both
// in tenths of a ft/s, R3 the altitude in feet. N63 is Luminary's too, less R1, the landing
// radar's altitude less navigation's, which is blank: there's no radar update yet.
sub noun(number: $dsky::NounNumber) -> bool {
    let n = n60;
    if number == 60 {
        $dsky::set(register: 1, value: Some((n.vh * TENTHS_FT_S) as $dsky::Digits));
    } else if number == 63 {
        $dsky::set(register: 1, value: None);
    } else {
        return $dsky::standard(number: number);
    }
    $dsky::set(register: 2, value: Some((n.hdot * TENTHS_FT_S) as $dsky::Digits));
    $dsky::set(register: 3, value: Some(((n.h / 1m) as sp<B14> * FT_PER_M) as $dsky::Digits));
    return true;
}

// Noun 60 and 63 are navigation's, so the crew loads nothing.
sub load(number: $dsky::NounNumber) -> bool {
    return false;
}

// No extended verbs.
sub verb(number: $dsky::VerbNumber) -> bool {
    return false;
}

// V37 64 or 66 selects that program; any other lights OPR ERR. Pinball runs a V37 at most once
// each 30 s after any select: one keyed sooner waits, its verb and noun held on the DSKY.
state change_program (number: $dsky::ProgramNumber) {
    if number == 64 { goto $program::select(next: P64); }
    if number == 66 { goto $program::select(next: P66); }
    $dsky::oper_err();
    done;
}

state main () {
    goto $program::select(next: P64);
}
