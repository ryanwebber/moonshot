// P66 alone across restarts, in the harness's world: examples/p66.moon's ROD, selected as P66
// (Luminary's RODFLAG), with the LM 120 m up descending at 1 m/s, the real PIPA and ROD switch,
// and the throttle draining into the world's engine as NASSP's does. Three passes, at ROD's start
// and at 15 and 30 cs of AGC time, and the run ends at 40 cs; the crew clicks the switch down at
// 2 cs and 17 cs. ROD's state is in its parameters: a restart anywhere in a pass reruns it from
// the same navigation, clicks seen and mass, reading the PIPA afresh, so `finish` finds each click
// counted at most once and the commanded rate moved 1 ft/s for each, and the `expect-world:` line
// holds. As in examples/p66.moon, rodcomp requires ROD's mass above DRY_MASS, checked in the arm
// after each wait, which a restart runs again on the same saved mass. At most once: a GOJAM
// between a click and MARKRUPT's ADS RODCOUNT loses it, as on the AGC, whose restart drops an
// interrupt waiting or in service (a window of a few ms here, at 2 and 17 cs). The passes are
// 15 cs apart, not examples/p66.moon's 1 s, to keep the full sweep short (its cost grows with the
// square of the run). The slots are the commanded rate and navigation's rate in cm/s, and
// navigation's altitude in metres.
// world: altitude 120m, velocity -1 0 0 m/s, mass 7500kg
// expect-world: rate -1.25 .. -1.05 m/s, altitude 119.4 .. 119.7 m
// input: 2cs 16 00100
// input: 7cs 16 00000
// input: 17cs 16 00100
// input: 22cs 16 00000
// restart-at: ROD.start.body, hit 1
// restart-at: ROD::rodcomp.body, hit 2
// restart-at: ROD::rodcomp.save, hit 2, after 6 cycles
// restart-at: ROD::rodcomp.then.reached.body, hit 1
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

const RODSCALE: sp<B0, m/s> = ~0.3048m/s;
const KPIP:     sp<B-6, m/s> = ~0.01m/s;
const INV_TAU:  sp<B0, Hz>  = ~0.6667Hz;
const LAG_TAU:  sp<B0>      = 0.25;
const LUNAR_G:  Accel       = ~1.62m/s2;
const VE:       sp<B12, m/s> = 3_050.0m/s;
const LM_MASS:  Mass        = 7_500.0kg;
const DRY_MASS: Mass        = 6_750.0kg;
const ALM_NO_FUEL: int      = 0o1410;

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

var vdg: Rate = 0.0m/s;           // ROD's
var hdot_shown: Rate = 0.0m/s;    // ROD's: noun 60's rate
var h_shown: Altitude = 0.0m;     // ROD's: noun 60's altitude

// Above the DSKY job (24), as the crew's keys at their 20 cs would hold a wake past its 15 cs at 22
// (examples/p66.moon's ROD, at 100 cs, can wait for them).
job ROD (priority: 25, period: 15cs) {
    // STARTP66: hold the rate it's descending at, navigation as the world starts.
    state start () {
        $dps::engine_on();
        goto rodcomp(nav: Nav { h: 120.0m, hdot: -1.0m/s, pulses: 0, at: 0cs }, vdgvert: -1.0m/s,
            clicks_seen: 0, mass: LM_MASS, pass: 0);
    }
}

state rodcomp (
    nav: Nav,
    vdgvert: Cmd,
    clicks_seen: int,
    mass: Mass,
    pass: Pass,
) requires {
    mass > DRY_MASS,
} {
    let clicks = $lm::rod_clicks();
    let cmd = saturate((vdgvert + RODSCALE * wrap(clicks - clicks_seen)) as Cmd);

    let n = integrate(nav: nav);
    let dt = elapsed(from: nav.at, to: n.at);

    let afc = saturate(((cmd - n.hdot) * INV_TAU) as Accel) + LUNAR_G;
    var lagged: Accel = afc;
    if pass > 0 {
        let measured = saturate((KPIP * wrap(n.pulses - nav.pulses) / dt) as Accel);
        lagged = saturate((afc + (afc - measured) * LAG_TAU) as Accel);
    }
    let f = saturate((mass * lagged) as Thrust);
    $dps::set_thrust(value: f);
    let m = saturate(mass - (f / VE * dt) as Mass);

    hdot_shown = saturate(n.hdot as Rate);
    h_shown = n.h;
    vdg = cmd;

    if pass == 2 {
        goto finish(clicks: clicks);
    }
    goto wait_until(time: 15cs * (pass + 1)) then {
        reached => {
            goto rodcomp(
                nav: n, vdgvert: cmd, clicks_seen: clicks, mass: m, pass: saturate((pass + 1) as Pass),
            ) else {
                goto abort(alarm: ALM_NO_FUEL);
            }
        },
    }
}

state finish (clicks: int) {
    // Each click counted at most once: a GOJAM before MARKRUPT's ADS RODCOUNT loses it,
    // as on the AGC, but nothing counts one twice, and the command moved by each click once.
    if clicks < -2 or clicks > -1 {
        goto $tests::fail(code: 1);
    }
    // The commanded rate, in cm/s, 1 m/s down and 1 ft/s more a click, in whole 1/32 m/s.
    let cms = (vdg * 100) as int;
    if (clicks == -2 and cms != -156) or (clicks == -1 and cms != -128) {
        goto $tests::fail(code: 2);
    }
    $tests::set_raw(slot: 0, value: (vdg * 100) as int);
    $tests::set_raw(slot: 1, value: (hdot_shown * 100) as int);
    $tests::set_raw(slot: 2, value: (h_shown as sp<B14, m>) as int);
    goto wait_until(time: 40cs) then goto $tests::pass;
}

job SAFING (priority: 30) {
    state start () {
        goto $tests::fail(code: 9);
    }
}

program P66 (number: 66, abort: SAFE) { ROD }
program SAFE (number: 71) { SAFING }

state main () {
    goto $program::select(next: P66);
}
