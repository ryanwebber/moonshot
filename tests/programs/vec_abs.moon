// `abs(v)` of a `vec` is its length, a `dp` at its scale in its unit, from `ABVAL` on the
// interpreter; a `vec<sp>` is widened to a `vec<dp>` first. `ABVAL` is the square root of the
// sum of the squares, each truncated: the length can be a little off (`agc::interp::ABS_ERROR`).
// A component whose words disagree in sign is made to agree first (`VAGREE`), as `ABVAL` needs.
// It overflows when the sum of the squares does, a length of 1 or more at the scale: the check
// fails 03001 and gives the largest `dp`.
// expect-alarm: 03001
// expect: TESTW0 = 208
// expect: TESTW1 = 0
// expect: TESTW2 = 3328
// expect: TESTW3 = 0
// expect: TESTW4 = 16383
// expect: TESTW5 = 16383
type Pos = vec<dp<B10, m>>;

job TEST (priority: 10, on_error: OnError::Continue) {
    state start () {
        let r: Pos = [3.0m, -4.0m, 12.0m];
        // 13 m, at B10.
        $tests::set_raw(slot: 0, value: abs(r));
        let s: vec<sp<B5, m/cs>> = [1.5m/cs, 2.0m/cs, -6.0m/cs];
        // 6.5 m/cs, at B5.
        $tests::set_raw(slot: 2, value: abs(s));
        let big: vec<dp<B0>> = [0.75, 0.75, 0.0];
        $tests::set_raw(slot: 4, value: abs(big));
        done;
    }
}

state main () {
    $core::start(TEST);
    done;
}
