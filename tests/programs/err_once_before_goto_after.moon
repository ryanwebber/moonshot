// A `goto`'s wake time is worked out in the old state, like its arguments: after a `once` call it
// may only be arithmetic that can't fail. `after d` can't (it wraps as the mission clock does),
// but a time computed with `at` is checked, and can.
// expect-error: error[E0402]: a `once` call must be followed at once by a checkpoint
state main () {
    let start: time = $clock::now();
    pulse();
    goto next() at start + 1s;
}

state next () {
    pulse();
    goto last() after 2cs;                  // fine: `after` can't fail
}

state last () {
    done;
}

sub pulse() {
    var x: int = 1;
    @asm CA (x);
}
