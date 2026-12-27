// expect: ASSRTVAL = 4321
// A `vec<sp>` is three numbers, one after another. `+`, `-`, unary `-`, `*` and `/` by a number,
// `as` and widening work on each component, in basic code. A `vec` is built from a literal,
// indexed by a constant, assigned a component at a time, kept in a record and passed to and
// returned from a sub.
type Position = vec<sp<B9, m>>;
type Body = { at: Position, id: int };

state main () [] {
    var p: Position = [100.0m, -20.0m, 3.0m];
    let d: vec<sp<B5, m>> = [1.0m, 2.0m, 4.0m];
    // A sum widens `d` to B9, and reads `p` while it's written.
    p = p + d;
    if p[0] != 101.0m or p[1] != -18.0m or p[2] != 7.0m {
        alarm(0o1);
    }
    p[1] = 2.0m;
    p = -(p - d);
    if p[0] != -100.0m or p[1] != 0.0m or p[2] != -3.0m {
        alarm(0o2);
    }
    // A `vec` times a number is a `vec<dp>`, at the sum of the scales.
    let k: sp<B2> = 2.0;
    let twice: vec<dp<B11, m>> = p * k;
    let back = twice as vec<sp<B10, m>>;
    if back[0] != -200.0m or back[2] != -6.0m {
        alarm(0o3);
    }
    let half: vec<sp<B9, m>> = d / 2;
    if half[1] != 1.0m {
        alarm(0o4);
    }
    // In a record, through a sub, and saturating each component.
    var b = Body { at: [1.0m, 2.0m, 3.0m], id: 7 };
    b.at = moved(at: b.at, by: d);
    b.at[2] = saturate(b.at[2] + 510.0m);
    if b.at[0] != 2.0m or b.at[1] != 4.0m or b.at[2] != 511.96875m {
        alarm(0o5);
    }
    // A ranged number is a component of its type without its range, so 9 isn't out of range.
    let small: int in 0..5 = 4;
    let counts: vec<int> = [small, 3, 2];
    let wide = [small, 9, 0];
    if wide[1] != 9 {
        alarm(0o6);
    }
    let sum = counts[0] * 1000 + counts[1] * 100 + counts[2] * 10 + 1;
    $tests::exit_with(value: sum as int);
    done;
}

/// `at` moved by `by`.
sub moved(at: Position, by: vec<sp<B5, m>>) -> Position {
    return at + by;
}
