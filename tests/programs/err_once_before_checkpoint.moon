// An `@asm` without `effect: repeatable` is `once`, and so is a sub that runs one. In a state,
// a `once` call must be followed at once by a checkpoint.
// expect-error: error[E0402]: a `once` call must be followed at once by a checkpoint
// expect-error: error[E0402]: a `once` call must be followed at once by a checkpoint
// expect-error: error[E0402]: a `once` call must be followed at once by a checkpoint
// expect-error: error[E0402]: a `once` call must be followed at once by a checkpoint
state main () [] {
    var n: int = 1;
    pulse();                            // a call runs after it
    $tests::set_raw(slot: 0, value: n);
    torque(n: n);
    n = n + 1;                          // a check that can fail runs after it
    for i in 1..3 {
        pulse();                        // the loop makes it again
    }
    if n > 2 {
        @asm CA (n);                    // fine on this path...
        done;
    }
    @asm CA (n);                        // ...but this one goes on to the alarm
    alarm(42);
    done;
}

sub pulse() {
    var x: int = 0;
    @asm CA (x);
    @asm TS (x);
}

sub torque(n: int) {
    pulse();
}
