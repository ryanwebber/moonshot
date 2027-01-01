// A task's abort stops the job it interrupted (load.md 5.1, B1). P1 lists SPIN, which counts
// without sleeping, and the one-shot task FAIL, whose check fails while SPIN runs. The abort ends
// FAIL and selects P1's abort program, P00, which lists nothing: the select steps the row of the
// job FAIL interrupted, SPIN, at once, so the interrupt's return finds SPIN stopped and doesn't go
// back into its code. WATCH, in no program, goes on, and sees SPIN's count stand still after the
// abort. A restart in the abort's select (SELECTP), in its step of SPIN (SELDJOFF) or in CHANJOB's
// steps redoes or goes on with it.
// SPIN is the lowest job, so its loop without a sleep starves nothing the load check counts. FAIL
// waits 6 cs: after a restart WATCH runs before SPIN, and SPIN must still get a count in first.
// expect-alarm: 05001
// expect: SELPROG = 0
// restart-at: SELECTP, hit 2
// restart-at: SELDJOFF, hit 1, after 2 cycles
// restart-at: CHJSTEP, hit 2

type Count = int in 0 .. 400;

var spins: Count = 0;    // SPIN's

job SPIN(priority: 12) {
    state start () {
        $task::schedule_at(which: FAIL, time: $clock::now() + 6cs);    // past a restart
        goto spin(n: 1);
    }

    state spin (n: Count) {
        spins = n;
        if n < 400 {
            goto spin(n: saturate((n + 1) as Count));
        }
        goto $tests::fail(code: 1);    // FAIL never stopped it
    }
}

task FAIL {
    sub run () {
        let a: int = 3;
        check(a > 4, alarm: 0o5001);
    }
}

job WATCH(priority: 14) {
    state start () {
        goto wait(for: 12cs) then goto look;
    }

    state look () {
        let seen: Count = spins;
        if seen == 0 {
            goto $tests::fail(code: 2);    // SPIN never ran
        }
        goto wait(for: 3cs) then goto again(seen: seen);
    }

    state again (seen: Count) {
        if spins != seen {
            goto $tests::fail(code: 3);    // SPIN ran after the abort
        }
        goto $tests::pass;
    }
}

program P1(number: 1) { SPIN, FAIL }

state main () {
    $core::start(WATCH);
    goto $program::select(next: P1);
}
