// keys: V06N63EV06N60EV16N60E
// expect-dsky: VERB 16
// expect-dsky: NOUN 60
// expect-dsky: PROG 66
// expect-lights: none
// world: gravity central, altitude 2500m, velocity -1 0 0 m/s, mass 7500kg, attitude 2 -1 0 deg, rate 0.5 0.3 -0.2 deg/s, cog 0.02 0.01 m
// world: pipa-bias 0.4 -0.3 0.5 cm/s2, pipa-scale 300 -200 500 ppm
// expect-world: position TESTW0 TESTW1 TESTW2 m within 12 m, velocity TESTW3 TESTW4 TESTW5 cm/s within 0.3 m/s, at TESTW6 cs
// expect-world: rate -2.25 .. -1.95 m/s, altitude 2400 .. 2435 m, holds 0 0 0 deg within 1.2 deg from 3.5s to 5s, jet-time 12 .. 22 s
// expect-world: isolated-requests 0 .. 0
// expect-world: turns 2 0 0 deg/s within 1 deg/s from 5.5s to 6.5s, turns 0 0 0 deg/s within 1.2 deg/s from 7.5s
// max-time: 45s
// pad: REFSMMAT = [[0.5, ~0.8660254037844386, 0.0], [~-0.8660254037844386, 0.5, 0.0], [0.0, 0.0, 1.0]]
// pad: sv = StateVector { position: [~870_132.88m, ~1_507_114.3575m, 0.0m], velocity: [-0.5m/s, ~-0.8660254m/s, 0.0m/s], at: 0cs }
// pad: PBIAS = [~0.004m/s2, ~-0.003m/s2, ~0.005m/s2]
// pad: PIPASCF = [~0.0003, ~-0.0002, ~0.0005]
// input: 0cs 32 77776
// input: 10cs 31 67777
// input: 500cs 31 27773
// input: 650cs 31 67777
// input: 120cs 16 00100
// input: 125cs 16 00000
// input: 320cs 16 00100
// input: 325cs 16 00000
// input: 420cs 16 00100
// input: 425cs 16 00000
//
// The test side of p66.moon (docs/testing.md): what the test build adds to the flight program's
// code, which it leaves as it is. `MAIN` goes to `test` here, which starts the check and goes to
// the program's `main`.
//
// The test flies the descent in the harness's world (crates/harness/src/world.rs), outside the
// rope, with central gravity and PIPA bias and scale errors: the LM starts 2500 m up, descending
// at 1 m/s, 2 deg and 1 deg off level and turning slowly, with its CoG 2 cm and 1 cm off the
// thrust axis. The pad load's state vector puts it 366 m (1200 ft) higher, descending at the same
// rate, with the PIPA errors it compensates; SERVICER's landing radar updates bring navigation to
// the world's, and the first `expect-world:` line checks the rope's position within 12 m and its
// velocity within 0.3 m/s of the world's at 40 s, at the time navigation reports (5.3 m and
// 0.17 m/s measured). The DAP holds the LM level within 1.2 deg from 3.5 s to 5 s, with 12 to
// 22 jet-s of RCS over the flight (17.4 measured).
//
// The `input:` lines are the crew: isolation valve 1 closed from the start (channel 32 bit 1, A4D
// and A4R), which `isolated-requests` checks the DAP never asks to fire; ATT HOLD from 0.1 s; the
// ROD switch clicked down at 1.2 s, which enters P66 at GUILD's pass at 2 s, and at 3.2 s and
// 4.2 s; and the RHC out of detent to + yaw from 5 s to 6.5 s (channel 31 bits 15 and 3 clear).
// `turns` checks the LM yaws at 2 deg/s from 5.5 s to 6.5 s, and has stopped from 7.5 s, as the
// DAP holds where the stick was let go.
//
// The `keys:` line is the crew at their fastest, a key every 0.2 s from 0.1 s: 21 keys, V06
// N63, V06 N60 and V16 N60, through the handover and SERVICER's passes, with the DSKY job below
// SERVICER, GUILD and ROD. Pinball's queue and its key bucket hold 24 at that rate
// (runtime/pinball/pinball.agc, KEYRUPT1), and a lost key lights OPR ERR, which `expect-lights:
// none` fails; `expect-dsky:` checks the last monitor shows noun 60 in P66. (Each V06 is a
// display, not a monitor: a verb keyed over a monitor lights KEY REL.)
//
// At 40.75 s `finish` checks that navigation's rate is within 0.125 m/s of the commanded rate,
// about 1 m/s at the entry less 3 ft/s, and the `expect-world:` line that the LM truly descends
// at it, at the altitude the flight gives. Slots 0-6 are navigation's position, above the ground
// and across, in metres, its velocity in cm/s and its time, for `expect-world:`; 7 and 8, for a
// look, are the commanded rate and navigation's in cm/s. An abort would leave its alarm, which
// fails the test.

job CHECK (priority: 10) {
    state start () {
        goto wait_until(time: 4075cs) then goto finish;
    }
}

state finish () {
    let n = nav;
    $tests::set_raw(slot: 0, value: saturate(((n.r[0] - MOON_R) / 1m) as int));
    $tests::set_raw(slot: 1, value: saturate((n.r[1] / 1m) as int));
    $tests::set_raw(slot: 2, value: saturate((n.r[2] / 1m) as int));
    $tests::set_raw(slot: 3, value: saturate((n.v[0] * 100 / 1m/s) as int));
    $tests::set_raw(slot: 4, value: saturate((n.v[1] * 100 / 1m/s) as int));
    $tests::set_raw(slot: 5, value: saturate((n.v[2] * 100 / 1m/s) as int));
    $tests::set_raw(slot: 6, value: saturate((n.at / 1cs) as int));
    $tests::set_raw(slot: 7, value: (vdg * 100) as int);
    $tests::set_raw(slot: 8, value: (fix.hdot * 100) as int);
    if abs(fix.hdot - vdg) > 0.125m/s {
        goto $tests::fail(code: 1);
    }
    $core::select(SAFE);
    goto $tests::pass;
}

state test () {
    $core::start(CHECK);
    goto main;
}
