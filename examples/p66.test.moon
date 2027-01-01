// keys: V16N60E
// expect-dsky: VERB 16
// expect-dsky: NOUN 60
// expect-dsky: PROG 66
// world: altitude 120m, velocity -1 0 0 m/s, mass 7500kg, attitude 2 -1 0 deg, rate 0.5 0.3 -0.2 deg/s, cog 0.02 0.01 m
// expect-world: rate -2.05 .. -1.8 m/s, altitude 104 .. 110 m, holds 0 0 0 deg within 1.2 deg from 3s, jet-time 3.5 .. 6.5 s
// input: 10cs 31 67777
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
// PIPAs count what it senses, and the DAP holds it level within 1.2 deg from 3 s on, with 3.5 to
// 6.5 jet-s of RCS (4.65 measured). The `input:` lines are the crew: ATT HOLD from 0.1 s, and the
// ROD switch clicked down at 1.2 s, which enters P66 at P64's pass at 2 s, and at 3.2 s and 4.2 s.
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
