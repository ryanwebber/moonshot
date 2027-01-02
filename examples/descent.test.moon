// world: gravity central, position -59958.906 0 -507047.469 m, velocity 490.1497 0 1621.5392 m/s, mass 15100kg, propellant 8200kg
// world: attitude 0 98.8187 0 deg, cog 0.02 0.01 m, gimbal 0.3845 -0.769 deg
// expect-world: altitude 27 .. 34 m, rate -1.5 .. -0.5 m/s, horizontal 0 .. 1 m/s
// expect-world: position TESTW0 TESTW1 TESTW2 m from 0 0 0 m within 15 m
// expect-world: velocity TESTW3 TESTW4 TESTW5 cm/s within 0.1 m/s, at TESTW6 cs from 760 s
// expect-dsky: PROG 66
// max-time: 790s
// pad: sv = StateVector { position: [~1_677_438.64m, 0.0m, ~-507_055.58m], velocity: [~490.1574m/s, 0.0m/s, ~1_621.5368m/s], at: 0cs }
// pad: RLS = [1_737_400.0m, 0.0m, 0.0m]
// pad: LEMMASS = 15_100.0kg
// pad: REFSMMAT = [[1.0, 0.0, 0.0], [0.0, 1.0, 0.0], [0.0, 0.0, 1.0]]
// pad: PBIAS = [0.0m/s2, 0.0m/s2, 0.0m/s2]
// pad: PIPASCF = [0.0, 0.0, 0.0]
//
// The test side of descent.moon (docs/testing.md). The world's LM is at PDI: 15 km up at the
// perilune of a 15 km by 110 km orbit, 1694 m/s horizontal, 510 km short of the site on a round
// Moon, with 8200 kg of its 15 100 kg propellant. Its CoG is 2 cm and 1 cm off the thrust axis and
// the gimbal starts pointed through it (at PDI thrust the gimbal's 0.2 deg/s can't trim it in
// time). The stable member is aligned to the site, as Luminary's landing REFSMMAT is: X is the
// site's up and Z points downrange, so the world's origin is the site, on the surface, and the LM
// starts 16.8° round the Moon from it, pitched back by as much. The pad's REFSMMAT is the identity
// and the IMU has no bias or scale error, so the landing radar only has the pad's and the
// integration's errors to correct; its antenna is at position 2 throughout.
//
// CHECK looks just after the handover, at 771 s (GUIDE's last pass is at 770.1 s): P66 has taken
// over from P64 (ROD holds the rate it found, about 0.7 m/s down), and navigation has the LM over
// the site, 30 m up within 5 m on each axis and descending. The `expect-world:` lines check the
// world truly is descending at about 1 m/s with next to no horizontal speed, and navigation
// against the world: its position within 15 m (as metres from the site, since the coordinates
// don't fit a word) and its velocity within 0.1 m/s. The radar's velocity counts are what holds
// the position back: a count of the Y beam is 0.37 m/s, and near the site, where the speeds
// along the beams hardly change, a count's error holds for tens of seconds. It ends 6 to 12 m
// off across and downrange by layout (4.5 m with no radar, which has no IMU error to correct
// here); the world's LM ends 30 to 31 m up, where guidance puts it.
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
    let r = n.r;
    let site = RLS;
    $tests::set_raw(slot: 0, value: saturate(((r[0] - site[0]) / 1m) as int));
    $tests::set_raw(slot: 1, value: saturate(((r[1] - site[1]) / 1m) as int));
    $tests::set_raw(slot: 2, value: saturate(((r[2] - site[2]) / 1m) as int));
    $tests::set_raw(slot: 3, value: saturate((n.v[0] * 100 / 1m/s) as int));
    $tests::set_raw(slot: 4, value: saturate((n.v[1] * 100 / 1m/s) as int));
    $tests::set_raw(slot: 5, value: saturate((n.v[2] * 100 / 1m/s) as int));
    $tests::set_raw(slot: 6, value: saturate(((n.at - 76_000cs) / 1cs) as int));
    $core::disarm(DAPFIRE);   // the DAP's task that fires the jets
    if handover_mass == 0.0kg {
        goto $tests::fail(code: 1);
    }
    goto over_site;
}

// The teardown goes a stop or disarm a state: a save commits its state's requests under the rupt
// lock, and one at a time keeps that short for the jobs above CHECK. ROD goes last, so that the
// LM goes on descending at the rate it holds until the run ends.
state dap_read_off () {
    $core::disarm(DAPREAD);
    goto rod_off;
}

state rod_off () {
    $core::stop(ROD);
    goto $tests::pass;
}

// Navigation's, at the handover: over the site, 30 m up within NEAR on each axis, the site's up
// being stable-member X. Axis by axis, not `abs` of the difference: vector arithmetic is the
// interpreter's, and a job that calls it takes 53 words more of erasable for its state, which
// the test build has no room for (E0818).
state over_site () {
    $core::stop(SERVICER);
    let r = nav.r;
    let site = RLS;
    let up: dp<B10, m> = saturate((r[0] - site[0] - SITE_UP) as dp<B10, m>);
    let across: dp<B10, m> = saturate((r[1] - site[1]) as dp<B10, m>);
    let down: dp<B10, m> = saturate((r[2] - site[2]) as dp<B10, m>);
    if abs(up) > NEAR or abs(across) > NEAR or abs(down) > NEAR {
        goto $tests::fail(code: 2);
    }
    goto verdict;
}

state verdict () {
    $core::stop(LRREAD);
    if fix.h < 25.0m or fix.h > 35.0m or fix.hdot < -1.5m/s or fix.hdot > -0.5m/s {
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
