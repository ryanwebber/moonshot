// A `once` call in a sub must be the last thing it does, so the rule at the sub's call site
// covers it.
// expect-error: error[E0403]: a `once` call must be the last thing a sub does
// expect-error: error[E0403]: a `once` call must be the last thing a sub does
state main () [] {
    let a = pulse(n: 1);
    done;
}

sub pulse(n: int) -> int {
    var x: int = n;
    @asm CA (x);
    @asm AD (x);
    @asm TS (x);
    return x + 1;                       // can fail after the @asm
}

sub twice(n: int) {
    var x: int = n;
    @asm CA (x);
    x = 2;                              // fine: a move...
    $tests::exit_with(value: x);        // ...but not a call
}
