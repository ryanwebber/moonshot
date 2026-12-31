// `unit(v)` of a `vec` is its direction, a dimensionless `vec<dp<B1>>`, from `UNIT` on the
// interpreter; a `vec<sp>` is widened to a `vec<dp>` first. Each component is within a few
// units of the exact one (`agc::interp::UNIT_ERROR`), less accurate for a very short vector.
// It fails 03001 when the sum of the squares overflows, a length of 1 or more at the scale, or
// when the vector is zero or within a few units of it; under continue the result is a zero
// vector.
// expect-alarm: 03001 03001
// expect: TESTW0 = 0
// expect: TESTW1 = 0
type Pos = vec<dp<B10, m>>;

job TEST (priority: 10, on_error: OnError::Continue) {
    state start () {
        let r: Pos = [3.0m, -4.0m, 12.0m];
        let u = unit(r);
        // 3/13, -4/13 and 12/13.
        if u[0] < ~0.2307 or u[0] > ~0.2308 { alarm(0o1); }
        if u[1] < -~0.3077 or u[1] > -~0.3076 { alarm(0o2); }
        if u[2] < ~0.9230 or u[2] > ~0.9231 { alarm(0o3); }
        let s: vec<sp<B5, m/cs>> = [0.0m/cs, 0.0m/cs, -2.0m/cs];
        let d = unit(s);
        if d[0] != 0.0 or d[1] != 0.0 or d[2] != -1.0 { alarm(0o4); }
        let zero: Pos = [0.0m, 0.0m, 0.0m];
        let z = unit(zero);
        if z[0] != 0.0 or z[1] != 0.0 or z[2] != 0.0 { alarm(0o5); }
        let big: vec<dp<B0>> = [0.75, 0.75, 0.0];
        let b = unit(big);
        $tests::set_raw(slot: 0, value: b[0]);
        if b[1] != 0.0 or b[2] != 0.0 { alarm(0o6); }
        done;
    }
}

state main () {
    $core::start(TEST);
    done;
}
