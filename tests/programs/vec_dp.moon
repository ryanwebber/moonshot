// expect: TESTW0 = -16
// expect: TESTW1 = 0
// A `vec<dp>` is three `dp`s, six words. `+`, `-`, unary `-`, `*` and `/` by a number and `as`
// work on each component: a sum of `vec<dp>`s on the interpreter (`VAD`, `VSU`), a product by a
// `dp` too (`VXSC`), and a quotient by a `dp` a `DDV` a component, as for the scalars.
type Pos = vec<dp<B24, m>>;
type Vel = vec<dp<B7, m/cs>>;

job TEST (priority: 10) {
    state start () {
        var r: Pos = [1_738_090.0m, 0.0m, 15_000.0m];
        let v: Vel = [0.0m/cs, -16.0m/cs, -0.25m/cs];
        let dt: dp<B17, cs> = 200cs;
        // B7 times B17 is B24, a Pos with no shift.
        r = r + v * dt;
        if r[0] != 1_738_090.0m or r[1] != -3_200.0m or r[2] != 14_950.0m { alarm(0o1); }
        let site: Pos = [1_738_090.0m, 0.0m, 0.0m];
        let back = -(r - site);
        if back[0] != 0.0m or back[1] != 3_200.0m or back[2] != -14_950.0m { alarm(0o2); }
        let n: dp<B9, cs> = 400cs;
        let rate: vec<dp<B13, m/cs>> = r / n;
        // A wider sum, and a `vec<sp>` widened to a `vec<dp>`.
        let s: vec<sp<B5, m/cs>> = [1.0m/cs, 2.0m/cs, -4.0m/cs];
        let w = v + s;
        if w[0] != 1.0m/cs or w[1] != -14.0m/cs or w[2] != -4.25m/cs { alarm(0o3); }
        $tests::set_raw(slot: 0, value: rate[1]);
        done;
    }
}

state main () {
    $core::start(TEST);
    done;
}
