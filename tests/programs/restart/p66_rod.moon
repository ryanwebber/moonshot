// P66 alone across restarts: examples/p66.moon's ROD, selected as P66 (Luminary's RODFLAG), with
// the PIPA and the ROD switch stubbed as functions of the pass instead of a world that runs on
// the clock, so a restart that makes a pass late doesn't change what it reads. ROD's state is in
// its parameters: a restart anywhere in a pass reruns it from the same navigation, clicks seen
// and mass, so every run ends with the values below, the switch's clicks counted once and each
// pass's propellant burnt once. Passes are 1 cs apart; the stub calls each one 1 s of flight.
// The throttle is $dps::set_thrust: each pass commands it, and since yaAGC drains THRUST
// only in a world, the counter ends holding the last command, sent once. The slots are the commanded rate,
// navigation's rate in cm/s and altitude in metres, the throttle counter in pulses and the mass
// in kg.
// expect: TESTW0 = -156
// expect: TESTW1 = -134
// expect: TESTW2 = 117
// expect: TESTW3 = 932
// expect: TESTW4 = 7494
// restart-at: ROD.start.body, hit 1
// restart-at: ROD::rodcomp.body, hit 2
// restart-at: ROD::rodcomp.save, hit 2, after 6 cycles
// restart-at: ROD::rodcomp.then.elapsed.body, hit 1
// restart-at: $program::select.save, hit 1, after 6 cycles
// expect-timing: E1006

type Rate     = sp<B9, m/s>;
type Vel      = dp<B9, m/s>;
type Altitude = dp<B14, m>;
type Accel    = sp<B4, m/s2>;
type Thrust   = sp<B16, N> in 4_500.0N .. 27_000.0N;
type Mass     = sp<B15, kg>;
type Cmd      = Rate in -10.0m/s .. 3.0m/s;
type Frac     = sp<B0>;
type Step     = sp<B2, s>;
type Pass     = int in 0 .. 2;

const RODSCALE: sp<B0, m/s> = ~0.3048m/s;
const KPIP:     sp<B-6, m/s> = ~0.01m/s;
const INV_TAU:  sp<B0, Hz>  = ~0.6667Hz;
const LAG_TAU:  sp<B0>      = 0.25;
const LUNAR_G:  Accel       = ~1.62m/s2;
const VE:       sp<B12, m/s> = 3_050.0m/s;
const LM_MASS:  Mass        = 7_500.0kg;
const COS_TILT: Frac        = ~0.96;
const STEP_DT:  sp<B0, s>   = ~0.1s;

type Pipa = { pulses: int, step: int };
type Nav = { h: Altitude, hdot: Vel, pipa: Pipa };

// The stubs: the PIPA counts 150 pulses a pass (1.5 m/s along the thrust axis in 10 steps), and
// the crew clicks the switch down once before the first pass and once before the second.
sub pipa_at(pass: Pass) -> Pipa {
    return Pipa { pulses: (150 * pass) as int, step: (10 * pass) as int };
}

sub clicks_at(pass: Pass) -> int {
    if pass >= 2 {
        return -2;
    }
    return -1;
}

sub elapsed(from: Pipa, to: Pipa) -> Step {
    return saturate((STEP_DT * wrap(to.step - from.step)) as Step);
}

sub integrate(nav: Nav, p: Pipa) -> Nav {
    let dv = KPIP * wrap(p.pulses - nav.pipa.pulses);
    let dt = elapsed(from: nav.pipa, to: p);
    let hdot = saturate(nav.hdot + dv * COS_TILT - LUNAR_G * dt);
    return Nav {
        h:    saturate(nav.h + saturate((nav.hdot + hdot) / 2) * dt),
        hdot: hdot,
        pipa: p,
    };
}

var nav: Nav = Nav { h: 0.0m, hdot: 0.0m/s, pipa: Pipa { pulses: 0, step: 0 } };   // MAIN's, as P64
var vdg: Rate = 0.0m/s;           // ROD's
var hdot_shown: Rate = 0.0m/s;    // ROD's: noun 60's rate
var h_shown: Altitude = 0.0m;     // ROD's: noun 60's altitude

job ROD (priority: 22) {
    // STARTP66: hold the rate it's descending at.
    state start () {
        let n = nav;
        goto rodcomp(nav: n, vdgvert: saturate((n.hdot as Rate) as Cmd), clicks_seen: 0,
            mass: LM_MASS, pass: 1);
    }
}

state rodcomp (nav: Nav, vdgvert: Cmd, clicks_seen: int, mass: Mass, pass: Pass) {
    let clicks = clicks_at(pass: pass);
    let cmd = saturate((vdgvert + RODSCALE * wrap(clicks - clicks_seen)) as Cmd);

    let n = integrate(nav: nav, p: pipa_at(pass: pass));
    let dt = elapsed(from: nav.pipa, to: n.pipa);

    let up  = saturate(((cmd - n.hdot) * INV_TAU) as Accel) + LUNAR_G;
    let afc = saturate((up / COS_TILT) as Accel);
    let measured = saturate((KPIP * wrap(n.pipa.pulses - nav.pipa.pulses) / dt) as Accel);
    let lagged = saturate((afc + (afc - measured) * LAG_TAU) as Accel);
    let f = saturate((mass * lagged) as Thrust);
    $dps::set_thrust(value: f);
    let m = saturate(mass - (f / VE * dt) as Mass);

    hdot_shown = saturate(n.hdot as Rate);
    h_shown = n.h;
    vdg = cmd;

    if pass == 2 {
        goto finish(mass: m);
    }
    goto wait(for: 1cs) then goto rodcomp(
        nav: n, vdgvert: cmd, clicks_seen: clicks, mass: m, pass: saturate((pass + 1) as Pass));
}

state finish (mass: Mass) {
    $tests::set_raw(slot: 0, value: (vdg * 100) as int);
    $tests::set_raw(slot: 1, value: (hdot_shown * 100) as int);
    $tests::set_raw(slot: 2, value: (h_shown as sp<B14, m>) as int);
    var pulses: int = 0;
    @asm(effect: repeatable) CA THRUST;
    @asm(effect: repeatable) TS (pulses);
    $tests::set_raw(slot: 3, value: pulses);
    $tests::set_raw(slot: 4, value: (mass as sp<B15, kg>) as int);
    goto $tests::pass;
}

job SAFING (priority: 30) {
    state start () {
        goto $tests::fail(code: 9);
    }
}

program P66 (number: 66, abort: SAFE) { ROD }
program SAFE (number: 71) { SAFING }

// P64, stubbed: navigation as P66 finds it, 120 m up and descending at 1 m/s.
state main () {
    nav = Nav { h: 120.0m, hdot: -1.0m/s, pipa: Pipa { pulses: 0, step: 0 } };
    goto $program::select(next: P66);
}
