// keys: V05N09E V21N09E 0E R V05N09E
// expect-dsky: VERB 05
// expect-dsky: NOUN 09
// expect-dsky: R1 _00000
// expect-dsky: R2 _00000
// expect-dsky: R3 _00000
// expect-lamps: none
// expect-lights: none
//
// The DSKY: the crew's keys reach the runtime's pinball, Luminary's, which works the display.
// Here the program raises an alarm, and the crew reads it, clears it and checks:
//
// - `V05N09E` shows noun 09, the alarm codes (`FAILREG`), in octal: R1 the first, R2 the
//   second and R3 the latest, of more than two; here R1 holds 04105. The alarm lit the PROG lamp.
// - `V21N09E` asks for R1 of noun 09, flashing VERB and NOUN; `0E` loads it, so the first code is
//   gone, and the flashing stops.
// - `R` (RSET) turns the PROG lamp off, and `V05N09E` shows all three codes clear.
//
// Pinball's verbs are display (V01-V06), monitor (V11-V16: the display again each second), load
// (V21-V25), V32-V34 (recycle, proceed, terminate) and V35, the lights test. The nouns are the
// runtime's: 09, the alarms, and 36, the clock (`V16N36E` shows it running). Any other verb or
// noun lights OPR ERR, until a program can declare its own. The test header's `keys:` presses the
// keys, one every 0.1 s, and `expect-dsky:`, `expect-lamps:` and `expect-lights:` check what the
// DSKY shows at the end (docs/testing.md).

state main () {
    alarm(0o4105);
    goto wait(for: 4s) then goto finish;
}

state finish () {
    goto $tests::pass;
}
