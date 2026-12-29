// An abort while an abort program is selected records its alarm and keeps the selection. WORK,
// which P1 lists, aborts with 01401, selecting SAFE; SAFING makes the outputs safe and ends,
// leaving SAFE selected. Then LATER, in no program, aborts with 01402: the abort ends LATER and
// records the alarm, and selects nothing, so SAFING doesn't run again (it would fail if it
// did) and SAFE stays selected. A restart in the second abort's path finishes it the same way.
// expect: TESTW0 = 1
// expect: TESTW1 = 1
// expect: TESTW2 = 1
// expect: SELPROG = 2
// expect: MODREG = 70
// expect-alarm: 01401 01402
// restart-at: ABTGO, hit 2, after 2 cycles
// restart-at: ABTCOMIT, hit 2, after 3 cycles
// restart-at: ABTFDONE, hit 2, after 2 cycles

var safe: int = 0;     // SAFING's
var later: int = 0;    // LATER's: 1 once it's about to abort

job WORK(priority: 25) {
    state start () {
        $tests::set_raw(slot: 0, value: 1);
        goto abort(alarm: 0o1401);
    }
}

job SAFING(priority: 30) {
    state start () {
        if later == 1 {
            goto $tests::fail(code: 1);    // the second abort selected SAFE again
        }
        $tests::set_raw(slot: 1, value: 1);
        safe = 1;
        done;
    }
}

job LATER(priority: 5) {
    state start () {
        if safe == 0 {
            goto $tests::fail(code: 2);    // the first abort didn't run SAFING first
        }
        later = 1;
        goto aborting;
    }

    state aborting () {
        $tests::set_raw(slot: 2, value: 1);
        goto abort(alarm: 0o1402);
    }
}

program P1(number: 1, abort: SAFE) { WORK }

program SAFE(number: 70) { SAFING }

state main () {
    $core::start(LATER);
    goto $program::select(next: P1);
}
