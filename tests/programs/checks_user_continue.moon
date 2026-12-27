// Under the continue policy, a `check` that fails records its code and the program goes on
// after it.
// on-error: continue
// expect-alarm: 05001 05002
// expect: TESTW0 = 1
// expect: TESTW1 = 2
state main () [] {
    let a: int = 3;
    check(a > 4, alarm: 0o5001);
    $tests::set_raw(slot: 0, value: 1);
    check(not (a == 3), alarm: 0o5002);
    $tests::set_raw(slot: 1, value: 2);
    done;
}
