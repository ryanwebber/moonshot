// keys: V06N63EV06N60EV16N60E
// expect-dsky: VERB 16
// expect-dsky: NOUN 60
// expect-dsky: PROG 66
// expect-lights: none
// world: gravity central, altitude 152.4m, velocity -1.5 0 0 m/s, mass 7500kg, attitude 2 -1 0 deg, rate 0.5 0.3 -0.2 deg/s
// world: pipa-bias 0.4 -0.3 0.5 cm/s2, pipa-scale 300 -200 500 ppm
// expect-world: position TESTW0 TESTW1 TESTW2 m within 12 m, velocity TESTW3 TESTW4 TESTW5 cm/s within 0.3 m/s, at TESTW6 cs
// expect-world: touchdown 54 .. 62 s, touchdown-rate -1.2 .. -0.8 m/s, touchdown-horizontal 0 .. 1.2 m/s
// expect-world: rate 0 .. 0 m/s, altitude 0 .. 0.01 m, holds 0 0 0 deg within 1.2 deg from 3.5s to 5s, jet-time 5 .. 15 s
// expect-world: isolated-requests 0 .. 0, trim-pitch -0.3 .. 0.3 deg, trim-roll -0.3 .. 0.3 deg
// expect-world: turns 2 0 0 deg/s within 1 deg/s from 6s to 6.5s, turns 0 0 0 deg/s within 1.2 deg/s from 7.5s
// max-time: 70s
// pad: REFSMMAT = [[0.5, ~0.8660254037844386, 0.0], [~-0.8660254037844386, 0.5, 0.0], [0.0, 0.0, 1.0]]
// pad: sv = StateVector { position: [~868_791.44m, ~1_504_790.9153m, 0.0m], velocity: [-0.75m/s, ~-1.2990381m/s, 0.0m/s], at: 0cs }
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
// input: 820cs 16 00100
// input: 825cs 16 00000
// input: 920cs 16 00100
// input: 925cs 16 00000
// input: 1020cs 16 00100
// input: 1025cs 16 00000
// input: 3900cs 16 00040
// input: 3905cs 16 00000
// input: 4000cs 16 00040
// input: 4005cs 16 00000
// input: 4100cs 16 00040
// input: 4105cs 16 00000
// input: 4200cs 16 00040
// input: 4205cs 16 00000
// input: 4300cs 16 00040
// input: 4305cs 16 00000
// input: 4400cs 16 00040
// input: 4405cs 16 00000
// input: 4500cs 16 00040
// input: 4505cs 16 00000
// input: 4600cs 16 00040
// input: 4605cs 16 00000
// input: 6200cs 30 37777
//
// The test side of p66.moon (docs/testing.md): what the test build adds to the flight program's
// code, which it leaves as it is. `MAIN` goes to `test` here, which starts the check and goes to
// the program's `main`.
//
// The test flies from low gate to touchdown in the harness's world (crates/harness/src/world.rs),
// outside the rope, with central gravity and PIPA bias and scale errors: the LM starts 152 m
// (500 ft) up, descending at 1.5 m/s, 2 deg and 1 deg off level and turning slowly. The pad
// load's state vector puts it 30 m (100 ft) higher, descending at the same rate, with the PIPA
// errors it compensates; SERVICER's landing radar updates bring navigation to the world's. The
// DAP holds the LM level within 1.2 deg from 3.5 s to 5 s, with 5 to 15 jet-s of RCS over the
// flight (7.4 to 9.9 measured, by build; 13.4 with the one-task DAP). The flight is chaotic, so
// code layout moves jet-time: a few mct anywhere in the program change it by seconds.
//
// The CoG is on the thrust axis here, so p66's GTS trim (examples/p66.moon) has nothing to trim
// and `trim-pitch`/`trim-roll` check it leaves the gimbal near 0 (0.02 deg measured).
// p66_trims_an_off_axis_cog (crates/moonshot/tests/programs.rs) flies this test with the CoG
// 3.6 cm off, moving with the fuel.
//
// The `input:` lines are the crew: isolation valve 1 closed from the start (channel 32 bit 1, A4D
// and A4R), which `isolated-requests` checks the DAP never asks to fire; ATT HOLD from 0.1 s; the
// ROD switch clicked down at 1.2 s, which enters P66 at GUILD's pass at 2 s, and 5 times more
// from 3.2 s to 10.2 s, to descend at some 3.5 m/s; the RHC out of detent to + yaw from 5 s to
// 6.5 s (channel 31 bits 15 and 3 clear); the ROD switch clicked up 8 times from 39 s, some 30 m
// up, to come down at 1 m/s; and the engine disarmed (channel 30 bit 3 set) at 62 s, after
// touchdown. `turns` checks the LM yaws at 2 deg/s from 6 s to 6.5 s, and has stopped from
// 7.5 s, as the DAP holds where the stick was let go. The spin-up from 5 s takes two or three
// yaw firings, every other cycle, from whatever rate the hold left: up to 0.6 s.
//
// The `keys:` line is the crew at their fastest, a key every 0.2 s from 0.1 s: 21 keys, V06
// N63, V06 N60 and V16 N60, through the handover and SERVICER's passes, with the DSKY job below
// SERVICER, GUILD and ROD. Pinball's queue and its key bucket hold 24 at that rate
// (runtime/pinball/pinball.agc, KEYRUPT1), and a lost key lights OPR ERR, which `expect-lights:
// none` fails; `expect-dsky:` checks the last monitor shows noun 60 in P66. (Each V06 is a
// display, not a monitor: a verb keyed over a monitor lights KEY REL.)
//
// `touchdown` checks the LM reaches the surface at 54 to 62 s (59.2 measured; 56.3 with
// `--verify-analyses`, whose extra checks move ROD's passes against the clicks), descending at
// 0.8 to 1.2 m/s (1.0) and at most 1.2 m/s (4 ft/s, the LM's limit) across (0.56), and the
// world's end that it is down and at rest. At 65 s `finish` checks that navigation knows it is
// down, its rate within 0.125 m/s of 0; slots 0-6 are navigation's position, above the ground and
// across, in metres, its velocity in cm/s and its time, which `expect-world:` checks within 12 m
// and 0.3 m/s of the world's (6.2 m and 0.15 m/s measured); 7 and 8, for a look, are the
// commanded rate and navigation's in cm/s. An abort would leave its alarm, which fails the test.

job CHECK (priority: 10) {
    state start () {
        goto wait_until(time: 6500cs) then goto finish;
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
    if abs(fix.hdot) > 0.125m/s {
        goto $tests::fail(code: 1);
    }
    $core::select(SAFE);
    goto $tests::pass;
}

state test () {
    $core::start(CHECK);
    goto main;
}
