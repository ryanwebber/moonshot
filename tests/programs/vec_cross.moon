// `cross(a, b)` of two `vec`s is a `vec<dp>` at the sum of their scales, its unit theirs
// multiplied, from `VXV` on the interpreter; a `vec<sp>` is widened to a `vec<dp>` first. It
// overflows when a component's difference of products does: the check fails 03001, and under
// continue the result is what `VXV` left, that component's exact difference less one.
// expect-alarm: 03001
// expect: TESTW0 = 2048
// expect: TESTW1 = 0
type Pos = vec<dp<B10, m>>;

job TEST (priority: 10, on_error: OnError::Continue) {
    state start () {
        let r: Pos = [1.0m, 2.0m, 3.0m];
        let s: vec<sp<B5, m/cs>> = [4.0m/cs, 5.0m/cs, 6.0m/cs];
        // At B15.
        let h = cross(r, s);
        if h[0] != -3.0m2/cs or h[1] != 6.0m2/cs or h[2] != -3.0m2/cs { alarm(0o1); }
        let back = cross(s, r);
        if back[0] != 3.0m2/cs or back[1] != -6.0m2/cs or back[2] != 3.0m2/cs { alarm(0o2); }
        let a: vec<dp<B0>> = [0.75, -0.75, 0.0];
        let b: vec<dp<B0>> = [0.75, 0.75, 0.0];
        // z is 1.125, past B0: VXV leaves 0.125.
        let big = cross(a, b);
        if big[0] != 0.0 or big[1] != 0.0 { alarm(0o3); }
        $tests::set_raw(slot: 0, value: big[2]);
        done;
    }
}

state main () {
    $core::start(TEST);
    done;
}
