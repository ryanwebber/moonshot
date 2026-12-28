// A test can end in `goto $tests::pass` and still check values with `expect:` lines, and a
// `$tests::fail` that doesn't fire leaves the run as it was.
// expect: TESTW0 = 5
const LIMIT: int = 5;

state main () {
    $tests::set_raw(slot: 0, value: LIMIT);
    if LIMIT > 9 {
        goto $tests::fail(code: 16383);
    }
    goto $tests::pass;
}
