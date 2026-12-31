// expect: ASSRTVAL = 1
//
// Matrices: `mat<dp<Bk>>`, a 3×3 matrix of `dp`.
//
// A `mat` is its three rows, each a `vec<dp<Bk>>`, one after another: 18 words, as Luminary
// lays out REFSMMAT. `m[i]` is a row and `m[i][j]` an element, and both can be assigned, which
// is how Luminary's CGCALC builds a matrix a row at a time. A literal is three rows of one type.
// A rotation matrix is dimensionless at B1, half scale, so each element, in [-1, 1], fits.
// `transpose(m)` turns a rotation round the other way: its columns become its rows.
//
// `m * v` turns a vector: each component is a row's `dot` with it, so the result's scale is the
// sum of the two and checked as `dot` is. `transpose(m) * v` turns it back without building the
// transpose: the interpreter's `MXV` and `VXM`.

type Rotation = mat<dp<B1>>;

// A quarter turn about z, built a row at a time.
sub quarter_turn() -> Rotation {
    var m: Rotation = [[0.0, 0.0, 0.0], [0.0, 0.0, 0.0], [0.0, 0.0, 1.0]];
    m[0] = [0.0, -1.0, 0.0];
    m[1][0] = 1.0;
    return m;
}

state main () {
    let turn = quarter_turn();
    // The quarter turn back the other way.
    let back = transpose(turn);
    if back[0][1] != 1.0 or back[1][0] != -1.0 or back[2][2] != 1.0 or back[0][0] != 0.0 {
        alarm(0o1);
    }
    // Each row of a rotation is a unit vector, and two different rows are perpendicular.
    if dot(back[0], back[0]) != 1.0 or dot(back[0], back[1]) != 0.0 {
        alarm(0o2);
    }
    // A quarter turn takes x to y, and the turn back takes y to x.
    let x: vec<dp<B1>> = [1.0, 0.0, 0.0];
    let y = turn * x;
    if y[0] != 0.0 or y[1] != 1.0 or y[2] != 0.0 {
        alarm(0o3);
    }
    let x_again = transpose(turn) * y;
    if x_again[0] != 1.0 or x_again[1] != 0.0 {
        alarm(0o4);
    }
    $tests::exit_with(value: 1);
    done;
}
