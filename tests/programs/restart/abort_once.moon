// `goto abort` stages its alarm and restarts the computer, and the restart path finishes the abort,
// so the alarm is recorded once wherever a restart comes: one while the state stages the alarm
// (ABTSTAGE) runs the state again, which stages it again from the same FAILREG; one after ABTGO
// has set ABTALL finishes the abort, as do ones in ABTCOMIT, which copies the same staged words,
// in the safe state (PROGSAFE), and while V37KLEAN ends everything.
// PROGLITE is the word of the caution and status lights: PROG lit is OCT 40400, -16127 signed.
// expect: TESTW0 = 3
// expect: PROGLITE = -16127
// expect-alarm: 04001
// restart-at: ABTSTAGE, hit 1, after 4 cycles
// restart-at: ABTGO, hit 1, after 2 cycles
// restart-at: ABTCOMIT, hit 1, after 3 cycles
// restart-at: PROGSAFE, hit 1
// restart-at: V37KLEAN, hit 1, after 2 cycles
state main () {
    goto count(n: 0);
}

state count (n: int) {
    $tests::set_raw(slot: 0, value: n);
    if n < 3 {
        goto count(n: n + 1);
    }
    goto abort(alarm: 0o4001);
}
