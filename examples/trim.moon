// world: altitude 1000m, mass 7500kg, cog 0.02 0.01 m
// expect-world: holds 0 0 0 deg within 1.2 deg from 2s, trim-pitch 0.15 .. 0.5 deg, trim-roll -0.8 .. -0.3 deg, jet-time 1.2 .. 2.5 s
//
// The DAP with GTS, the trim gimbal (docs/nassp.md gap 1b), at hover: the CoG is 2 cm and 1 cm off
// the thrust axis, so the thrust torques the LM. The DAP is tests/programs/dap_hold.moon's, which
// holds the attitude against the torque with the U and V jets, and it drives the gimbal until
// they no longer need to. The gimbal that trims the offset out puts the thrust through the CoG,
// 1.49 m above the gimbal: 0.38 deg in pitch and -0.77 deg in roll.
//
// The trim law (`trim`) is simple, not Luminary's: the DAP counts the pitch and roll firings over
// a 2 s window, +1 for each + pair, and at the window's end drives each axis toward the side its
// jets fired on. Net + pitch firings mean a - pitch torque the jets hold against, and a + pitch
// drive tilts the thrust to give + pitch torque. The drive a net firing is worth falls with the
// thrust (`drive_for`); the DAP takes half of it, so a window's drive doesn't overshoot, and
// doesn't count the firings while it drives, which are the old trim's. A window with one net
// firing or none drives nothing: the limit cycle alone leaves that much.
//
// Stated bounds: the gimbal ends the 9 s run 0.30 deg in pitch and -0.52 in roll (measured), and
// the jets fire for 1.88 s, where without the trim they fire for 2.81 s. Over 30 s (measured with
// a longer run): 3.8 jet-s against 9.7, and the gimbal within 0.1 deg of the CoG's. At 40 kN and
// 15 t, as from PDI, with the CoG 1 cm and 0.5 cm off, it ends within 0.05 deg in 30 s (the
// hold strays to 1.5 deg at 3 s there, trimmed or not: the jets push 15 t half as hard).
//
// What it costs: the trim takes the DAP's longest run from 2840 mct to 3527 (`moonshot report`),
// most of it the division by the thrust at a window's end. examples/p66.moon doesn't trim yet for
// that reason: its ROD job's response bound has about 9000 mct to spare in its 100 cs, and ten
// DAP runs in it, each longer, spend more than that (a job for the trim instead costs ROD its
// blocking and the scheduler's per-job dispatch, and is over too).
//
// A restart stops the drive (GOJAM clears channel 12), and the DAP's next run finds its last
// reading old and starts the trim's window again (tests/programs/restart/dap_trim.moon).

type Angle = $imu::Angle;
type Cdus  = $imu::Cdus;
type Rate  = sp<B-4, rev/s>;
type Gain  = sp<B7, s2/rev>;
type Fire  = int in -1 .. 1;

const PER_CYCLE: sp<B4, Hz> = 10.0Hz;
const LEAD:      sp<B0, s> = ~0.2s;
// P: 4 jets, a kick of 1.06 deg/s a firing; U and V: 2 jets, 0.46 deg/s. MAX_RATE is 2 deg/s,
// and OVER and UNDER are it plus and less half a kick. BRAKE is 1/(2 · the kick's deg/s²).
const P_BAND:    Angle = ~1.0deg;
const P_OVER:    Rate  = ~2.53deg/s;
const P_UNDER:   Rate  = ~1.47deg/s;
const P_BRAKE:   Gain  = ~33.6s2/rev;
const UV_BAND:   Angle = ~0.5deg;
const UV_OVER:   Rate  = ~2.23deg/s;
const UV_UNDER:  Rate  = ~1.77deg/s;
const UV_BRAKE:  Gain  = ~78.3s2/rev;

var commanded: Cdus = Cdus { x: 0.0rev, y: 0.0rev, z: 0.0rev };   // MAIN's: guidance's attitude
var last_x: Angle = 0.0rev;   // DAP's: the last cycle's CDUs and time
var last_y: Angle = 0.0rev;
var last_z: Angle = 0.0rev;
var last_at: time = 0cs;
var fired_p: Fire = 0;        // DAP's: what each axis fired last cycle
var fired_u: Fire = 0;
var fired_v: Fire = 0;

sub decide(e: Angle, w: Rate, over: Rate, under: Rate, brake: Gain, band: Angle) -> Fire {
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

type Count = int in -40 .. 40;

const GTS_WINDOW: int = 20;   // cycles: 2 s
type Thrust = $dps::Thrust;
const GTS_PER: sp<B16, N> = 48_000.0N;   // cycles of drive a net firing, times the thrust

var thrust: Thrust = 0.0N;         // BURN's: the thrust it commanded

var window: int in 0 .. 20 = 0;   // DAP's: the window's cycles so far,
var net_q: Count = 0;             //   its net pitch and roll firings,
var net_r: Count = 0;
var drive_q: Count = 0;           //   and the drive each axis has left, cycles, signed
var drive_r: Count = 0;

// The drive for one window's net firings at thrust `f`, cycles. The gimbal's torque grows with the
// thrust and the jets' doesn't, so the drive a firing is worth falls with it: about 8 cycles at
// the hover's 12 kN, 2.4 at 40 kN. GTS_PER takes half of that, so a window's drive never
// overshoots; with the engine near idle the gimbal does little, and it isn't driven.
sub drive_for(net: Count, f: Thrust) -> Count {
    if abs(net) < 2 or f < 4_000.0N {
        return 0;
    }
    let per: sp<B5> = saturate(GTS_PER / f);
    return clamp(saturate((net * per) as int), lo: -20, hi: 20);   // at most 2 s, as Luminary's TIMEGMBL
}

sub drive(n: Count) -> $dps::Drive {
    if n > 0 {
        return $dps::Drive::Plus;
    }
    if n < 0 {
        return $dps::Drive::Minus;
    }
    return $dps::Drive::Hold;
}

// One cycle of drive spent.
sub toward_zero(n: Count) -> Count {
    if n > 0 {
        return clamp(n - 1, lo: 0, hi: 40);
    }
    if n < 0 {
        return clamp(n + 1, lo: -40, hi: 0);
    }
    return 0;
}

// One cycle of the trim: counts this cycle's pitch and roll firings, q and r, and drives.
sub trim(q: int in -2 .. 2, r: int in -2 .. 2) {
    $dps::trim(pitch: drive(n: drive_q), roll: drive(n: drive_r));
    if drive_q != 0 or drive_r != 0 {
        // Driving: the firings now are the old trim's, so they aren't counted.
        drive_q = toward_zero(n: drive_q);
        drive_r = toward_zero(n: drive_r);
        return;
    }
    net_q = clamp(net_q + q, lo: -40, hi: 40);
    net_r = clamp(net_r + r, lo: -40, hi: 40);
    window = clamp(window + 1, lo: 0, hi: GTS_WINDOW);
    if window == GTS_WINDOW {
        drive_q = drive_for(net: net_q, f: thrust);
        drive_r = drive_for(net: net_r, f: thrust);
        net_q = 0;
        net_r = 0;
        window = 0;
    }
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
            window = 0;
            net_q = 0;
            net_r = 0;
            drive_q = 0;
            drive_r = 0;
            $rcs::off();
            $dps::trim(pitch: $dps::Drive::Hold, roll: $dps::Drive::Hold);
            return;
        }
        let want = commanded;
        let m = $att::gimbal_to_body(cdus: c);
        let e = $att::to_body(m: m, d: Cdus { x: wrap(want.x - c.x), y: wrap(want.y - c.y), z: wrap(want.z - c.z) });
        let d = $att::to_body(m: m, d: Cdus { x: wrap(c.x - before.x), y: wrap(c.y - before.y), z: wrap(c.z - before.z) });
        var p: Fire = 0;
        var u: Fire = 0;
        var v: Fire = 0;
        if fired_p == 0 {
            p = decide(e: e.p, w: saturate((d.p * PER_CYCLE) as Rate), over: P_OVER, under: P_UNDER, brake: P_BRAKE, band: P_BAND);
        }
        let eu: Angle = e.q / 2 + e.r / 2;   // U and V: body Y and Z turned 45°, halved
        let ev: Angle = e.r / 2 - e.q / 2;
        let du: Angle = d.q / 2 + d.r / 2;
        let dv: Angle = d.r / 2 - d.q / 2;
        if fired_u == 0 {
            u = decide(e: eu, w: saturate((du * PER_CYCLE) as Rate), over: UV_OVER, under: UV_UNDER, brake: UV_BRAKE, band: UV_BAND);
        }
        if fired_v == 0 {
            v = decide(e: ev, w: saturate((dv * PER_CYCLE) as Rate), over: UV_OVER, under: UV_UNDER, brake: UV_BRAKE, band: UV_BAND);
        }
        fired_p = p;
        fired_u = u;
        fired_v = v;
        let q = clamp(u - v, lo: -2, hi: 2);
        let r = clamp(u + v, lo: -2, hi: 2);
        $rcs::fire(yaw: torque(n: p), pitch: torque(n: q), roll: torque(n: r));
        trim(q: q, r: r);
    }
}

// The engine at about the hover thrust, 7500 kg in lunar gravity.
job BURN (priority: 20) {
    state start () {
        $dps::engine_on();
        thrust = 12_152.0N;
        $dps::set_thrust(value: thrust);
        done;
    }
}

program P66 (number: 66) { BURN, DAP }

state main () {
    commanded = Cdus { x: 0.0rev, y: 0.0rev, z: 0.0rev };
    $core::select(P66);   // which starts BURN and arms DAP
    goto wait(for: 900cs) then goto check;
}

state check () {
    $core::select(P00);
    $core::disarm(DAP);
    goto $tests::pass;
}
