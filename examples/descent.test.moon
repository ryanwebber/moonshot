// world: gravity central, position -59958.906 0 -507047.469 m, velocity 490.1497 0 1621.5392 m/s, mass 15100kg, propellant 8200kg
// world: attitude 0 98.8187 0 deg, cog 0.02 0.01 m, gimbal 0.3845 -0.769 deg
// expect-world: altitude 27 .. 34 m, rate -1.5 .. -0.5 m/s, horizontal 0 .. 1 m/s
// expect-world: position TESTW0 TESTW1 TESTW2 m from 0 0 0 m within 6 m
// expect-world: velocity TESTW3 TESTW4 TESTW5 cm/s within 0.1 m/s, at TESTW6 cs from 760 s
// expect-dsky: PROG 66
// max-time: 790s
// pad: sv = StateVector { position: [~1_677_438.64m, 0.0m, ~-507_055.58m], velocity: [~490.1574m/s, 0.0m/s, ~1_621.5368m/s], at: 0cs }
// pad: RLS = [1_737_400.0m, 0.0m, 0.0m]
// pad: LEMMASS = 15_100.0kg
//
// The test side of descent.moon (docs/testing.md). The world's LM is at PDI: 15 km up at the
// perilune of a 15 km by 110 km orbit, 1694 m/s horizontal, 510 km short of the site on a round
// Moon, with 8200 kg of its 15 100 kg propellant. Its CoG is 2 cm and 1 cm off the thrust axis and
// the gimbal starts pointed through it (at PDI thrust the gimbal's 0.2 deg/s can't trim it in
// time). The stable member is aligned to the site, as Luminary's landing REFSMMAT is: X is the
// site's up and Z points downrange, so the world's origin is the site, on the surface, and the LM
// starts 16.8° round the Moon from it, pitched back by as much.
//
// CHECK looks just after the handover, at 771 s (GUIDE's last pass is at 770.1 s): P66 has taken
// over from P64 (ROD holds the rate it found, 1 m/s down), and navigation has the LM over the
// site, 30 m up within 5 m and descending at 1 m/s. The `expect-world:` lines check the world
// truly is descending at about 1 m/s with next to no horizontal speed, and navigation against the world:
// its position within 6 m (4.5 m or less in every code layout tried; as metres from the
// site, since the coordinates don't fit a word) and its velocity within 0.1 m/s. The world's LM
// ends 30 to 31 m up whatever the layout: where guidance puts it, with navigation about 1 m low
// (there's no landing radar here to correct it).
//
// The pad's state vector is the world's 5 ms before the start, not at it: the mission clock's
// first tick comes half a cs in (TIME1 steps halfway through the scaler's count), so the clock
// reads k cs at (k - 0.5) cs of the world's time, and 0cs is 5 ms before the world's start. At
// 1694 m/s, a pad taken at the start put navigation 9 m ahead.

const NEAR: dp<B10, m> = 5.0m;

job CHECK (priority: 10) {
    state start () {
        goto wait_until(time: 77_100cs) then goto finish;
    }
}

state finish () {
    let n = nav;
    let off = n.r - RLS;
    $tests::set_raw(slot: 0, value: saturate((off[0] / 1m) as int));
    $tests::set_raw(slot: 1, value: saturate((off[1] / 1m) as int));
    $tests::set_raw(slot: 2, value: saturate((off[2] / 1m) as int));
    $tests::set_raw(slot: 3, value: saturate((n.v[0] * 100 / 1m/s) as int));
    $tests::set_raw(slot: 4, value: saturate((n.v[1] * 100 / 1m/s) as int));
    $tests::set_raw(slot: 5, value: saturate((n.v[2] * 100 / 1m/s) as int));
    $tests::set_raw(slot: 6, value: saturate(((n.at - 76_000cs) / 1cs) as int));
    $core::disarm(DAPV);   // the DAP's slice that fires the jets
    if handover.mass == 0.0kg {
        goto $tests::fail(code: 1);
    }
    goto over_site;
}

// The teardown goes a stop or disarm a state: a save commits its state's requests under the rupt
// lock, and one at a time keeps that short for the jobs above CHECK. ROD goes last, so that the
// LM goes on descending at the rate it holds until the run ends.
state dap_read_off () {
    $core::disarm(DAPREAD);
    goto dap_err_off;
}

state dap_err_off () {
    $core::disarm(DAPERR);
    goto dap_rate_off;
}

state dap_rate_off () {
    $core::disarm(DAPRATE);
    goto dap_pu_off;
}

state dap_pu_off () {
    $core::disarm(DAPPU);
    goto rod_off;
}

state rod_off () {
    $core::stop(ROD);
    goto $tests::pass;
}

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
    goto dap_read_off;
}

state test () {
    $core::start(CHECK);
    goto main;
}
