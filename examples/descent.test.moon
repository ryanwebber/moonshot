// world: gravity central, altitude 15000m, velocity 0 0 1694 m/s, mass 15100kg, propellant 8200kg
// world: attitude 0 82 0 deg, cog 0.02 0.01 m, gimbal 0.3845 -0.769 deg
// expect-world: altitude 0 .. 35 m, rate -1.5 .. -0.5 m/s, horizontal 0 .. 1 m/s
// expect-world: velocity TESTW3 TESTW4 TESTW5 cm/s within 0.1 m/s, at TESTW6 cs from 760 s
// expect-dsky: PROG 66
// max-time: 790s
// pad: sv = StateVector { position: [1_752_400.0m, 0.0m, 0.0m], velocity: [0.0m/s, 0.0m/s, 1_694.0m/s], at: 0cs }
// pad: RLS = [~1_663_082.72m, 0.0m, ~502_707.3m]
// pad: LEMMASS = 15_100.0kg
//
// The test side of descent.moon (docs/testing.md). The world's LM is at PDI: 15 km up at the
// perilune of a 15 km by 110 km orbit, 1694 m/s horizontal, 510 km short of the site on a round
// Moon, with 8200 kg of its 15 100 kg propellant. Its CoG is 2 cm and 1 cm off the thrust axis and
// the gimbal starts pointed through it (at PDI thrust the gimbal's 0.2 deg/s can't trim it in
// time).
//
// CHECK looks just after the handover, at 771 s (GUIDE's last pass is at 770.1 s): P66 has taken
// over from P64 (ROD holds the rate it found, 1 m/s down), and navigation has the LM over the
// site, 30 m up within 5 m and descending at 1 m/s. The `expect-world:` lines check the world
// truly is descending at about 1 m/s with next to no horizontal speed, and that navigation's
// velocity is the world's within 0.1 m/s. Its altitude isn't navigation's, and the world's LM
// can be anywhere from 0 to 30 m up: the harness counts the PIPAs once a 1/60 s frame, so
// navigation's velocity lags by up to a frame, and its position by that lag times the engine's
// Δv (17 m and 28 m high in two builds), by how each build lays out the code and so where in a
// frame its reads fall (there's no landing radar here to correct it).

const NEAR: dp<B10, m> = 5.0m;

job CHECK (priority: 10) {
    state start () {
        goto wait_until(time: 77_100cs) then goto finish;
    }
}

state finish () {
    let n = nav;
    $tests::set_raw(slot: 3, value: saturate((n.v[0] * 100 / 1m/s) as int));
    $tests::set_raw(slot: 4, value: saturate((n.v[1] * 100 / 1m/s) as int));
    $tests::set_raw(slot: 5, value: saturate((n.v[2] * 100 / 1m/s) as int));
    $tests::set_raw(slot: 6, value: saturate(((n.at - 76_000cs) / 1cs) as int));
    $core::stop(ROD);
    $core::disarm(DAP);
    if handover.mass == 0.0kg {
        goto $tests::fail(code: 1);
    }
    goto over_site;
}

// The teardown goes a stop a state, each with a check: a save commits its state's requests
// under the rupt lock, and one at a time keeps that short for the jobs above CHECK.

// Navigation's, at the handover: over the site, 30 m up, descending at 1 m/s.
state over_site () {
    $core::stop(SERVICER);
    let over = (RLS + (unit(RLS) * SITE_UP) as Position) as Position;
    if abs((over - nav.r) as vec<dp<B10, m>>) > NEAR {
        goto $tests::fail(code: 2);
    }
    goto verdict;
}

state verdict () {
    $core::stop(GUIDE);
    if n63.h < 25.0m or n63.h > 35.0m or n63.hdot < -1.5m/s or n63.hdot > -0.5m/s {
        goto $tests::fail(code: 3);
    }
    // P66's ROD has taken over: it holds the rate it found, about 1 m/s down.
    if vdg < -1.5m/s or vdg > -0.5m/s {
        goto $tests::fail(code: 4);
    }
    goto $tests::pass;
}

state test () {
    $core::start(CHECK);
    goto main;
}
