// An abort may follow a `commit`: a restart before the abort's save runs the state again, and
// one after it runs only what the abort does, which never repeats the action.
// expect: TESTW0 = 1
// expect: PROGLITE = -16127
// expect-alarm: 04002
state main () {
    var n: int = 0;
    commit pulse(n: n);
    goto abort(alarm: 0o4002);
}

sub pulse(n: int) once {
    $tests::set_raw(slot: 0, value: n + 1);
    commit {
        @asm CA (n);
    }
}
