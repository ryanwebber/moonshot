// A `goto` is a checkpoint, but its arguments are worked out before it, in the old state: after a
// `once` call they may only be moves and arithmetic that can't fail.
// expect-error: error[E0402]: a `once` call must be followed at once by a checkpoint
state main () [] {
    var n: int = 1;
    pulse();
    goto next(n: n + 1);                // the sum is checked, and can fail after the call
}

state next (n: int) [n] {
    $tests::set_raw(slot: 0, value: n);
    done;
}

sub pulse() {
    var x: int = 0;
    @asm CA (x);
    @asm TS (x);
}
