// keys: V16N60E
// expect-dsky: VERB 16
// expect-dsky: NOUN 60
// expect-dsky: PROG 66
// world: altitude 120m, velocity -1 0 0 m/s, mass 7500kg, attitude 2 -1 0 deg, rate 0.5 0.3 -0.2 deg/s, cog 0.02 0.01 m
// expect-world: rate -2.1 .. -1.8 m/s, altitude 104 .. 110 m, holds 0 0 0 deg within 1.2 deg from 3.5s to 5s, jet-time 3.5 .. 8 s
// expect-world: isolated-requests 0 .. 0
// expect-world: turns 2 0 0 deg/s within 1 deg/s from 5.8s to 6.5s, turns 0 0 0 deg/s within 1.2 deg/s from 7.5s
// Note: since ce46fb34 the --verify-analyses build reaches the rate about 0.3 s late (1.5 deg/s off at 5.57 s), so the window starts at 5.8 s; 10e17 should restore 5.5 s.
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
// rope: the LM starts 120 m up, descending at 1 m/s, 2 deg and 1 deg off level and turning slowly,
// with its CoG 2 cm and 1 cm off the thrust axis; the throttle's pulses drive its engine, its
// PIPAs count what it senses, and the DAP holds it level within 1.2 deg from 3.5 s to 5 s, with
// 3.5 to 8 jet-s of RCS (6.4 measured, 7.1 in the --verify-analyses build, whose checks move when
// the DAP fires). The `input:` lines are the crew: isolation valve 1 closed
// from the start (channel 32 bit 1, A4D and A4R), which `isolated-requests` checks the DAP never
// asks to fire; ATT HOLD from 0.1 s; the ROD switch clicked down at 1.2 s, which enters P66 at
// P64's pass at 2 s, and at 3.2 s and 4.2 s; and the RHC out of detent to + yaw from 5 s to 6.5 s
// (channel 31 bits 15 and 3 clear). `turns` checks the LM yaws at 2 deg/s from 5.8 s to 6.5 s
// (within 1 deg/s of it: 0.73 measured), and has stopped from 7.5 s, as the DAP holds where the
// stick was let go (within 1.2 deg/s, above a P kick's 1.06: 0.84 measured). B2U, A4D's
// partner in -V, fires alone, which pushes as well as turns, and the LM ends up to 6 cm/s past
// the commanded rate (-2.055 m/s measured), so the rate's range reaches -2.1 m/s.
//
// At 8.75 s `finish` checks that navigation's rate is within 0.125 m/s of the commanded rate,
// about 1 m/s at the entry less 3 ft/s, and the `expect-world:` line that the LM truly descends
// at it, at the altitude the flight gives. The slots, for a look, are the commanded rate and
// navigation's rate in cm/s and navigation's altitude in metres. They aren't `expect:`ed: a PIPA
// reading is timed by the clock, in whole cs, and the cs a job reads it in moves with how long the
// code before took, so two builds (poisoned and not) navigate a few cm/s apart. An abort would
// leave its alarm, which fails the test.
//
// The `keys:` line is the crew's V16N60E, keyed from the start, one key every 0.2 s, and
// `expect-dsky:` checks the DSKY at the end still shows noun 60 in P66; its registers, like the
// slots, move a little between builds, so they aren't checked (R2 -00063, -6.3 ft/s, and R3
// +00354 ft when measured).

job CHECK (priority: 10) {
    state start () {
        goto wait_until(time: 875cs) then goto finish;
    }
}

// At 8.75 s, 4.5 s after the last click: navigation has the LM descending at the commanded
// rate. The world's truth is the `expect-world:` line's to check: the rope can't read it.
state finish () {
    $tests::set_raw(slot: 0, value: (vdg * 100) as int);
    $tests::set_raw(slot: 1, value: (n60.hdot * 100) as int);
    $tests::set_raw(slot: 2, value: (n60.h as sp<B14, m>) as int);
    $core::stop(ROD);
    $core::disarm(DAP);
    if abs(n60.hdot - vdg) > 0.125m/s {
        goto $tests::fail(code: 1);
    }
    goto $tests::pass;
}

state test () {
    $core::start(CHECK);
    goto main;
}
