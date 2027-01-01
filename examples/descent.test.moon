// world: gravity central, altitude 15000m, velocity 0 0 1694 m/s, mass 15100kg, propellant 8200kg
// world: attitude 0 82 0 deg, cog 0.02 0.01 m, gimbal 0.3845 -0.769 deg
// expect-world: altitude 100 .. 300 m, rate -12 .. -3 m/s
// expect-world: velocity TESTW3 TESTW4 TESTW5 cm/s within 0.1 m/s, at TESTW6 cs from 690 s
// expect-dsky: VERB 16
// expect-dsky: NOUN 63
// expect-dsky: R1 blank
// max-time: 705s
// pad: sv = StateVector { position: [1_752_400.0m, 0.0m, 0.0m], velocity: [0.0m/s, 0.0m/s, 1_694.0m/s], at: 0cs }
// pad: RLS = [~1_663_082.72m, 0.0m, ~502_707.3m]
// pad: LEMMASS = 15_100.0kg
//
// The test side of descent.moon (docs/testing.md). The world's LM is at PDI: 15 km up at the
// perilune of a 15 km by 110 km orbit, 1694 m/s horizontal, 510 km short of the site on a round
// Moon, with 8200 kg of its 15 100 kg propellant. Its CoG is 2 cm and 1 cm off the thrust axis and
// the gimbal starts pointed through it (at PDI thrust the gimbal's 0.2 deg/s can't trim it in
// time). Guidance flies it to 10 s before low gate, 700 s after ignition, where `finish` checks
// that navigation has the LM within 1 km of low gate, a few hundred metres up and descending; the
// `expect-world:` lines check the world truly is, and that navigation's velocity is the world's
// within 0.1 m/s. V16 N63 is up from the throttle-up on.

const NEAR: dp<B24, m> = 1_000.0m;

job CHECK (priority: 10) {
    state start () {
        goto wait_until(time: 70_030cs) then goto finish;
    }
}

state finish () {
    let n = nav;
    let h = abs(n.r) - MOON_R;
    let t = targets.low;
    $tests::set_raw(slot: 0, value: saturate((h / 1m) as int));
    $tests::set_raw(slot: 1, value: saturate((abs(t.r - n.r) / 1m) as int));
    $tests::set_raw(slot: 3, value: saturate((n.v[0] * 100 / 1m/s) as int));
    $tests::set_raw(slot: 4, value: saturate((n.v[1] * 100 / 1m/s) as int));
    $tests::set_raw(slot: 5, value: saturate((n.v[2] * 100 / 1m/s) as int));
    $tests::set_raw(slot: 6, value: saturate(((n.at - 69_000cs) / 1cs) as int));
    $core::stop(SERVICER);
    $core::stop(GUIDE);
    $core::disarm(DAP);
    if abs(t.r - n.r) > NEAR {
        goto $tests::fail(code: 1);
    }
    if h < 150.0m or h > 600.0m or n63.hdot > 0.0m/s {
        goto $tests::fail(code: 2);
    }
    goto $tests::pass;
}

state test () {
    $core::start(CHECK);
    goto main;
}
