// The timing fields a header takes, which the load check (semantics 12.2) reads: a job's
// `period` and `deadline`, a program's `load_limit` and `background`. STEER goes round sleeping
// until a time the compiler can't bound, so it declares its period. They don't change what runs:
// P66 selects, and STEER runs to its end.
// expect: TESTW0 = 3

type Steps = int in 0 .. 3;

job STEER(priority: 20, period: 30cs, deadline: 36cs, on_error: OnError::Abort) {
    state start () {
        goto step(n: 0);
    }

    state step (n: Steps) {
        if n == 3 {
            $tests::set_raw(slot: 0, value: n);
            goto $tests::pass;
        }
        goto wait_until(time: $clock::now() + 30cs) then goto step(n: (n + 1) as Steps);
    }
}

program P66(number: 66, load_limit: 85, background: 15) { STEER }

state main () {
    goto $program::select(next: P66);
}
