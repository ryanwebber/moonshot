// `goto abort` is a save into the runtime's abort state, so the alarm is recorded once wherever a
// restart comes: one while the state stages the alarm (ABTSTAGE) runs the state again, which
// stages it again from the same FAILREG; one in the save's routine (ABTCOMIT) runs the routine
// again, which copies the same staged words; one in the abort state (PROGSAFE) runs only that.
// PROGLITE is the word of the caution and status lights: PROG lit is OCT 40400, -16127 signed.
// expect: TESTW0 = 3
// expect: PROGLITE = -16127
// expect-alarm: 04001
// restart-at: ABTSTAGE, hit 1, after 4 cycles
// restart-at: abort.save, hit 1, after 6 cycles
// restart-at: ABTCOMIT, hit 1, after 3 cycles
// restart-at: abort.entry, hit 1
// restart-at: PROGSAFE, hit 1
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
