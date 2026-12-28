// A `goto restart` after a `commit` runs the state again from its entry, which would repeat the
// action: abort instead.
// expect-error: 6:5 error[E0412]: `pulse` could fire twice
state main () {
    var n: int = 0;
    commit pulse(n: n);
    goto restart(alarm: 0o4001);
}

sub pulse(n: int) once {
    commit {
        @asm CA (n);
    }
}
