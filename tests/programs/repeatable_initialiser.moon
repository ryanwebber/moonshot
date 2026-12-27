// Initialisers may call `repeatable` functions, however deep, and the state's body makes the
// `once` call just before its checkpoint.
// expect: TESTW0 = 5
// expect: TESTW1 = 12
state main () [
    a: int = absolute(n: 5),
    b: int = through(n: 7),
] {
    $tests::set_raw(slot: 0, value: a);
    $tests::set_raw(slot: 1, value: a + b);
    torque(n: b);
    done;
}

sub absolute(n: int) -> int {
    var x: int = n;
    @asm(effect: repeatable) CA (x);
    @asm(effect: repeatable) TS (x);
    return x;
}

sub through(n: int) -> int {
    return absolute(n: n);
}

sub torque(n: int) {
    var x: int = n;
    @asm CA (x);
}
