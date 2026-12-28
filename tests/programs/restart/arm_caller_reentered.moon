// The target can go back into the caller with a plain `goto` while the caller's arm is pending:
// that drops the return, so the arm that would have read `x` in place never runs. `c` runs
// afresh, writes a new `x` and saves a new return, and its arm reads that. A GOJAM in the plain
// `goto`, in `c`'s second run, in the exit's save or in the arm finds the same.
// expect: TESTW0 = 6
// expect: TESTW1 = 11
// restart-at: t.body, hit 1
// restart-at: c.save, hit 2, after 2 cycles
// restart-at: c.body, hit 2
// restart-at: t.entry, hit 2
// restart-at: c.then.fin.save, hit 1, after 3 cycles
// restart-at: c.then.fin.entry, hit 1
state main () {
    goto c(round: 0);
}

state c (round: int) {
    let x: int = round + 5;
    goto t(n: round) then {
        fin(v) => {
            $tests::set_raw(slot: 0, value: x);
            $tests::set_raw(slot: 1, value: v);
            done;
        },
    }
}

state t (n: int) exits { fin(v: int), } {
    if n == 0 {
        goto c(round: 1);
    }
    exit fin(v: n + 10);
}
