// `-` and `abs` of a ranged int give a plain `int`: the operand widens to it.
// expect: TESTW0 = 3
// expect: TESTW1 = 7
// expect: TESTW2 = -40

type Count = int in -40 .. 40;

sub negate(n: Count) -> int {
    return -n;
}

sub size(n: Count) -> int {
    return abs(n);
}

state main () {
    $tests::set_raw(slot: 0, value: negate(n: -3));
    $tests::set_raw(slot: 1, value: size(n: -7));
    $tests::set_raw(slot: 2, value: negate(n: 40));
    goto $tests::pass;
}
