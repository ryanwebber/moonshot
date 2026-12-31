// expect: ASSRTVAL = 1250
//
// Vectors: `vec<T>`, three numbers of one type.
//
// A `vec<sp<Bk>>` is three words, a `vec<dp<Bk>>` six: the layout Luminary's interpreter uses
// for positions and velocities. `+`, `-` and unary `-` work component by component, and so do
// `*` and `/` by a number, `as`, `saturate` and `wrap`. `v[i]` is a component, and the index
// must be 0, 1 or 2. A vector literal
// puts the unit on each component.
//
// Most operations are the scalar one three times: basic instructions for anything with an `sp`
// in it, and the interpreter for a `vec<dp>` divided by a `dp` (`DDV`). A sum of `vec<dp>`s is
// the interpreter's `VAD` or `VSU` on the whole vector, and a `vec<dp>` times a `dp` its `VXSC`,
// which rounds each component. `dot(a, b)` is the dot product, a `dp` at the sum of their scales, from the
// interpreter's `DOT`, and `cross(a, b)` the cross product, a `vec<dp>` at the same scale, from
// its `VXV`. `abs(v)` of a vector is its length, a `dp` at the vector's scale, from the
// interpreter's `ABVAL`, the square root of the sum of the squares, and `unit(v)` its direction,
// a dimensionless `vec<dp<B1>>`, from its `UNIT`. All four are checked: an overflow fails, and so
// does `unit` of a zero vector (`saturate` doesn't apply to them).

type Position = vec<sp<B14, m>>;        // each component SCALED AT B14: +-16 km in whole metres
type Velocity = vec<sp<B9, m/s>>;       // each SCALED AT B9
type Fine     = vec<dp<B14, m>>;        // two words each: to 1/16384 m
type FineRate = vec<dp<B9, m/s>>;

// Where the LM will be after `dt` at a steady velocity. Velocity * Step is a vec<dp<B11, m>>;
// `as` brings each component back to one word at B14, and adding shifts them to match.
sub coast(r: Position, v: Velocity, dt: sp<B2, s>) -> Position {
    return r + (v * dt) as Position;
}

// The sum of the components' sizes. An index is a constant today; one that varies, such as
// a `for` counter over 0..2, is a later phase's.
sub manhattan(r: Position) -> int {
    return (abs(r[0]) + abs(r[1]) + abs(r[2])) as int;
}

state main () {
    // Down-range, cross-range and up, relative to the landing site.
    var r: Position = [1_000.0m, -50.0m, 300.0m];
    let v: Velocity = [-30.0m/s, 2.5m/s, -10.0m/s];

    r = coast(r: r, v: v, dt: 2.0s);        // [940, -45, 280]
    if r[0] != 940.0m or r[1] != -45.0m or r[2] != 280.0m {
        alarm(0o1);
    }

    // A component written alone, and a whole vector negated.
    r[1] = 0.0m;
    let mirrored = -r;
    if mirrored[2] != -280.0m {
        alarm(0o2);
    }

    // The velocity along a direction: B9 times B1 is B10, in m/s. Each product truncates.
    let diagonal: vec<sp<B1>> = [0.5, 0.0, 0.5];
    if dot(v, diagonal) != -20.0m/s {
        alarm(0o4);
    }

    // Perpendicular to both: each component is two products differenced, at B10 in m/s.
    let across = cross(diagonal, v);        // [-1.25, -10, 1.25] m/s
    if across[0] != -1.25m/s or across[1] != -10.0m/s or across[2] != 1.25m/s {
        alarm(0o5);
    }

    // How fast, whatever the direction: 13 m/s, a `dp` at B9.
    let climb: Velocity = [-12.0m/s, 4.0m/s, -3.0m/s];
    if abs(climb) != 13.0m/s {
        alarm(0o6);
    }
    // Which way: -12/13, 4/13 and -3/13, dimensionless, each within a few units of its last bit.
    let heading = unit(climb);
    if heading[0] < -~0.9231 or heading[0] > -~0.9230 or heading[2] > -~0.2307 {
        alarm(0o7);
    }

    // A vector divided by a number, component by component.
    // 940 + 0 + 280 from the position, and 15 m/s twice from the halved velocity.
    let half: Velocity = v / 2;             // [-15, 1.25, -5] m/s

    // In two words, a quarter-second step keeps its fractions: B9 times B5 is B14. The product
    // is one `VXSC`, and the sum one `VAD`.
    var fine: Fine = r;
    let w: FineRate = v;
    let step: dp<B5, s> = 0.25s;
    fine = fine + w * step;                 // [932.5, 0.625, 277.5]
    if fine[0] != 932.5m or fine[1] != 0.625m or fine[2] != 277.5m {
        alarm(0o3);
    }
    $tests::exit_with(value: manhattan(r: r) + (abs(half[0]) * 2) as int);
    done;
}
