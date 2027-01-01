// The DAP across restarts, in the harness's world: tests/programs/dap_hold.moon's DAP holding
// the attitude the LM starts at while it turns at 3 deg/s in yaw, past the DAP's 2 deg/s limit.
// Undisturbed, in the 40 cs run, it fires the 4 yaw jets against the rate at its second cycle,
// skips the next (a firing lasts a whole cycle) and starts to brake at the fourth, which the end
// cuts short; tests/programs/dap_hold.moon holds the attitude for longer, without restarts. The
// run is short because the full sweep's cost grows with the square of its length. A restart in a
// run drops its stores, so the next run finds the last reading 20 cs old, turns the jets off and
// measures afresh; a restart shifts the DAP's phase, so it can cut a firing short or delay one.
// Every run stays within 1.5 deg, with 0.05 to 0.8 jet-s (one jet stuck on for the run would add 0.4).
// world: altitude 1000m, rate 3 0 0 deg/s
// expect-world: holds 0 0 0 deg within 1.5 deg from 0s, jet-time 0.05 .. 0.8 s
// restart-at: DAP.run.entry, hit 3
// restart-at: DAP.run.body, hit 3
// restart-at: DAP.run.save, hit 3, after 6 cycles
// restart-at: wait.entry, hit 1, after 2000 cycles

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
    commanded = Cdus { x: 0.0rev, y: 0.0rev, z: 0.0rev };
    $core::select(P66);   // which arms DAP
    goto wait(for: 40cs) then goto check;
}

state check () {
    $core::select(P00);
    $core::disarm(DAP);
    goto $tests::pass;
}
