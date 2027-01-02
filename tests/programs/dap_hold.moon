// world: altitude 1000m, rate 1 -2 0.5 deg/s
// expect-world: holds 0 10 0 deg within 1.2 deg from 4s, needles 0 10 0 deg within 1 deg from 1s, jet-time 3.5 .. 7.5 s
//
// The DAP (docs/nassp.md gap 1a) against the harness's world: the LM starts level, turning at
// 1, -2 and 0.5 deg/s, and guidance (MAIN) commands it 10 deg about the inner gimbal at once.
// DAP, a T5 task, runs every 100 ms: it reads the CDUs, takes the attitude error and the rate
// (the CDUs' change over the cycle) in body axes, and for each axis decides to fire for the
// whole next 100 ms, or not. The axes are Luminary's: P (yaw, body X) on the 4 yaw jets, and
// U and V (body Y and Z turned 45°) on one jet pair each, which $rcs::fire gets as pitch and roll.
//
// The law, per axis, is a phase plane. Outside ±MAX_RATE by more than half a firing's kick, fire
// against the rate. Otherwise fire toward the error when the error the LM will have once it
// brakes at one firing a cycle, e - w|w|·BRAKE - w·LEAD, is outside the deadband, unless the
// rate is already within half a kick of MAX_RATE that way. An axis that fired last cycle sits
// this one out: the CDUs measure the rate over the cycle, and one firing changes it by more than
// the law's margin, so firing again on a stale rate chatters. DEADBAND is the P axis's: U and V
// each turn the LM about an axis at 45° to Y and Z, so half the pitch or roll error is theirs.
//
// Stated bounds: within 1.2 deg of the commanded attitude from 4 s on, with 3.5 to 7.5 jet-s in
// the 9 s run (about 0.16 kg of RCS propellant a jet-second). 4.65 is measured, and 5.5, 6.0, 6.5
// or 6.7 in the test's other builds, or with MAIN's select up to 1000 loop turns later: the total
// is a step function of when the DAP's cycles fall, as a decision either side of its threshold
// fires or skips a whole 100 ms, and that firing changes the ones after it. From rest at the
// commanded attitude the limit cycle costs about 9 jet-s a minute, 1.5 kg.
//
// After each decision the DAP shows its error on the FDAI needles ($fdai, docs/nassp.md gap 13).
// They show the error of the last cycle, a change going out in bursts of 24 steps each 75 ms or
// so: from 1 s on, once the counters are enabled and the first count is out, they are within 1 deg
// of the error now (0.5 to 0.6 measured), the rate, up to 4 deg/s here, times 175 ms, and a step.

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
        $rcs::fire(yaw: torque(n: p), pitch: torque(n: clamp(u - v, lo: -2, hi: 2)), roll: torque(n: clamp(u + v, lo: -2, hi: 2)));
        $fdai::show(e: e);
    }
}

program P66 (number: 66) { DAP }

state main () {
    commanded = Cdus { x: 0.0rev, y: ~10.0deg, z: 0.0rev };
    $core::select(P66);   // which arms DAP
    goto wait(for: 900cs) then goto check;
}

state check () {
    $core::select(P00);
    $core::disarm(DAP);
    goto $tests::pass;
}
