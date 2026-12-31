// The timing fields a header takes, which the load check (semantics 12.2) reads: a job's
// `period` and `deadline`, a program's `load_limit` and `background`. They don't change what
// runs: P66 selects, and STEER runs to its end.
// expect: TESTW0 = 1

job STEER(priority: 20, period: 20cs, deadline: 15cs, on_error: OnError::Abort) {
    state start () {
        $tests::set_raw(slot: 0, value: 1);
        goto $tests::pass;
    }
}

program P66(number: 66, load_limit: 85, background: 15) { STEER }

state main () {
    goto $program::select(next: P66);
}
