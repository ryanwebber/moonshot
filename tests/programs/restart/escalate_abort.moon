// Escalation past RSTLIMIT is an abort like any other: it selects the failing root's program's
// abort program. R, which P1 lists, fails its check every time under `OnError::Restart`, so past
// RSTLIMIT (3) restarts with no save between, the next ends R with alarm 1110 and selects SAFE,
// whose SAFING runs and selects P00. A GOJAM while R fails counts with the failures, and one in
// the abort path finishes it once.
// restart-at: R.start.entry, hit 2    # between the first failure and the second
// restart-at: ABTCOMIT, hit 1, after 3 cycles
// restart-at: SELTWORD, hit 2, after 2 cycles    # in the abort's SELECTP, mid SELTODO
// expect-alarm: 05001 05001 41110
// expect: TESTW0 = 70
// expect: SELPROG = 0
// expect: MODREG = 0
job R (priority: 10, on_error: OnError::Restart) {
    state start () {
        let a: int = 3;
        check(a > 4, alarm: 0o5001);
        done;
    }
}

job SAFING(priority: 30) {
    state start () {
        $tests::set_raw(slot: 0, value: 70);
        goto $program::select(next: P00);
    }
}

program P1(number: 1, abort: SAFE) { R }

program SAFE(number: 70) { SAFING }

state main () {
    goto $program::select(next: P1);
}
