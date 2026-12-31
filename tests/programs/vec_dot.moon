// `dot(a, b)` of two `vec`s is a `dp` at the sum of their scales, its unit theirs multiplied, from
// `DOT` on the interpreter; a `vec<sp>` is widened to a `vec<dp>` first. It overflows when the sum
// of the first two components' products does, or the whole sum: the check fails 03001 and gives
// the largest `dp` of the overflow's sign, even when the third product brings the sum back.
// expect-alarm: 03001 03001
// expect: TESTW0 = 2
// expect: TESTW1 = 10496
// expect: TESTW2 = -5
// expect: TESTW3 = -8192
// expect: TESTW4 = 16383
// expect: TESTW5 = 16383
// expect: TESTW6 = 16383
// expect: TESTW7 = 16383
type Pos = vec<dp<B10, m>>;

job TEST (priority: 10, on_error: OnError::Continue) {
    state start () {
        let r: Pos = [3.0m, -4.0m, 12.0m];
        // 169 m², at B20.
        $tests::set_raw(slot: 0, value: dot(r, r));
        let s: vec<sp<B5, m/cs>> = [1.0m/cs, 2.0m/cs, -0.5m/cs];
        // -11 m²/cs, at B15.
        $tests::set_raw(slot: 2, value: dot(r, s));
        let big: vec<dp<B0>> = [0.75, 0.75, 0.0];
        $tests::set_raw(slot: 4, value: dot(big, big));
        let back: vec<dp<B0>> = [0.75, 0.75, -0.75];
        $tests::set_raw(slot: 6, value: dot(big, back));
        done;
    }
}

state main () {
    $core::start(TEST);
    done;
}
