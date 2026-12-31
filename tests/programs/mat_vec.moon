// `m * v` of a `mat` and a `vec` is a `vec<dp>` at the sum of their scales, its unit theirs
// multiplied, from `MXV` on the interpreter: each component a row's dot product with `v`.
// `transpose(m) * v` is `VXM` on `m`, each a column's, with no elements moved. A `vec<sp>` is
// widened to a `vec<dp>` first. A component that overflows, or whose first two products' sum
// does, fails the check 03001, and under continue the result is what `MXV` left: that
// component's first two products' sum wraps, and the third is added to what's left.
// expect-alarm: 03001
// expect: TESTW0 = 11264
// expect: TESTW1 = 0
// expect: TESTW2 = 0
type Frame = mat<dp<B1>>;
type Pos = vec<dp<B10, m>>;
type Craft = { attitude: Frame, k: sp<B1> };

// A quarter turn about z, at half size.
var g: Frame = [[0.0, 0.5, 0.0], [-0.5, 0.0, 0.0], [0.0, 0.0, 0.5]];

sub turn(m: Frame, v: Pos) -> vec<dp<B11, m>> { return m * v; }

job TEST (priority: 10, on_error: OnError::Continue) {
    state start () {
        let r: Pos = [1.0m, 2.0m, 3.0m];
        let m: Frame = [[0.5, 0.0, 0.0], [0.0, 0.25, 0.0], [0.0, 0.5, 0.5]];
        // At B11.
        let a = m * r;
        if a[0] != 0.5m or a[1] != 0.5m or a[2] != 2.5m { alarm(0o1); }
        let b = transpose(m) * r;
        if b[0] != 0.5m or b[1] != 2.0m or b[2] != 1.5m { alarm(0o2); }
        // A module-level `var`, a record's field and a parameter.
        let c = g * r;
        if c[0] != 1.0m or c[1] != -0.5m or c[2] != 1.5m { alarm(0o3); }
        let craft = Craft { attitude: g, k: 0.5 };
        let d = turn(m: craft.attitude, v: r);
        if d[0] != 1.0m or d[1] != -0.5m or d[2] != 1.5m { alarm(0o4); }
        let e = transpose(craft.attitude) * r;
        if e[0] != -1.0m or e[1] != 0.5m or e[2] != 1.5m { alarm(0o5); }
        // At B6.
        let s: vec<sp<B5, m/cs>> = [4.0m/cs, 5.0m/cs, 6.0m/cs];
        let w = m * s;
        if w[0] != 2.0m/cs or w[1] != 1.25m/cs or w[2] != 5.5m/cs { alarm(0o6); }
        // x is 3.375, past B1: its first two products' sum, 2.25, wraps to 0.25, and with the
        // third, 1.125, it's 1.375.
        let big: Frame = [[1.5, 1.5, 1.5], [0.0, 0.0, 0.0], [0.0, 0.0, 0.0]];
        let x: vec<dp<B0>> = [0.75, 0.75, 0.75];
        let over = big * x;
        $tests::set_raw(slot: 0, value: over[0]);
        $tests::set_raw(slot: 2, value: over[1]);
        done;
    }
}

state main () {
    $core::start(TEST);
    done;
}
