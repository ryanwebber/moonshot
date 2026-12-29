// Under `on_error: OnError::Restart`, a failed check records its alarm and restarts the computer,
// and the restart counts against the job as a GOJAM in it would. R's check fails every time, so
// past RSTLIMIT (3) restarts with no save between, the next ends R with alarm 1110: FAILREG keeps
// the first two 05001s and, with bit 15 for the more than three, the 1110. Only R ends: MAIN,
// waiting meanwhile, runs again from its wait each time and goes on.
// A GOJAM while R fails counts with the failures: the job still ends after RSTLIMIT restarts.
// restart-at: R.start.entry, hit 2    # between the first failure and the second
// restart-at: R.start.entry, hit 3    # the last restart before the escalation
// restart-at: wait.entry, hit 2    # MAIN, while R fails
// restart-at: after.entry, hit 1    # R ended
// expect-alarm: 05001 05001 41110
// expect: TESTW0 = 1
job R (priority: 10, on_error: OnError::Restart) {
    state start () {
        let a: int = 3;
        check(a > 4, alarm: 0o5001);
        done;
    }
}

state main () {
    $core::start(R);
    goto wait(for: 8cs) then goto after;
}

state after () {
    $tests::set_raw(slot: 0, value: 1);
    done;
}
