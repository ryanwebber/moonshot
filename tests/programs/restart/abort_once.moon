// `goto abort` in WORK, which P1 lists, ends WORK and selects P1's abort program, SAFE, whose job
// SAFING then selects P00. The abort records its alarm once and selects SAFE once wherever a
// restart comes: one while the state stages the alarm (ABTSTAGE) runs the state again, which
// stages the same words from the same FAILREG and selection; one after ABTGO has set the abort's
// save-pending word finishes the abort, as do ones in ABTCOMIT, which copies the same staged
// words, in SELECTP, which selects the same program again, and after it (ABTFDONE). So WORK never
// counts past 3, SAFING runs, and P00 is selected at the end.
// PROGLITE is the word of the caution and status lights: PROG lit is OCT 40400, -16127 signed.
// expect: TESTW0 = 3
// expect: TESTW1 = 70
// expect: PROGLITE = -16127
// expect: SELPROG = 0
// expect: MODREG = 0
// expect-alarm: 04001
// restart-at: ABTSTAGE, hit 1, after 4 cycles
// restart-at: ABTGO, hit 1, after 2 cycles
// restart-at: ABTCOMIT, hit 1, after 3 cycles
// restart-at: SELTWORD, hit 2, after 2 cycles
// restart-at: ABTFDONE, hit 1, after 2 cycles
job WORK(priority: 10) {
    state start () {
        goto count(n: 0);
    }

    state count (n: int) {
        $tests::set_raw(slot: 0, value: n);
        if n < 3 {
            goto count(n: n + 1);
        }
        goto abort(alarm: 0o4001);
    }
}

job SAFING(priority: 30) {
    state start () {
        $tests::set_raw(slot: 1, value: 70);
        goto $program::select(next: P00);
    }
}

program P1(number: 1, abort: SAFE) { WORK }

program SAFE(number: 70) { SAFING }

state main () {
    goto $program::select(next: P1);
}
