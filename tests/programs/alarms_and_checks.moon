// `alarm(code)` records its code and goes on, whatever the error policy. A `check` that holds
// does nothing; one that fails is a failed check like the compiler's, and under the abort
// policy it ends the program.
// expect-alarm: 04001 04002 04003
// expect: TESTW0 = 1
// expect: TESTW1 = 0
state main () [] {
    let a: int = 3;
    let b: int = 5;
    alarm(0o4001);
    check(a < b, alarm: 0o4777);
    check(a < b and b < 10, alarm: 0o4776);
    alarm(0o4002);
    $tests::set_raw(slot: 0, value: 1);
    check(a > b, alarm: 0o4003);
    $tests::set_raw(slot: 1, value: 2);
    done;
}
