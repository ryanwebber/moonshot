// A `mat<dp>` is three `vec<dp>` rows, 18 words, row by row. `m[i]` is a row and `m[i][j]` an
// element, and both can be read and assigned. A literal is three rows of one type, and
// `transpose(m)` moves the elements, `[i][j]` from `[j][i]`. A `mat` is held where a `vec` is:
// a `var`, a module-level `var`, a record's field, a parameter and a state's parameter.
// expect: TESTW0 = 6144
// expect: TESTW2 = 1024
type Body = { frame: mat<dp<B2>>, k: sp<B1> };

var g: mat<dp<B1>> = [[0.5, 0.0, 0.0], [0.0, 0.5, 0.0], [0.0, 0.0, 0.5]];

sub element(m: mat<dp<B1>>) -> dp<B1> { return m[1][2]; }

sub row(m: mat<dp<B1>>) -> vec<dp<B1>> { return m[1]; }

state check (m: mat<dp<B1>>, b: Body) {
    let x = element(m: m);
    let v = row(m: m);
    if x != 0.25 or v[2] != 0.25 or b.frame[2][2] != 1.5 or b.k != 0.5 { alarm(0o1); }
    g = [g[0], [0.0, 0.5, 0.25], g[2]];
    if element(m: g) != 0.25 or g[0][0] != 0.5 { alarm(0o2); }
    $tests::set_raw(slot: 0, value: b.frame[2][2]);
    done;
}

state main () {
    let r: vec<dp<B1>> = [0.5, 0.25, 0.125];
    var m: mat<dp<B1>> = [r, [0.0, 0.5, -0.25], [0.0625, 0.0, 0.5]];
    let t = transpose(m);
    if t[0][1] != 0.0 or t[1][0] != 0.25 or t[2][1] != -0.25 or t[0][2] != 0.0625 { alarm(0o3); }
    // Into its own operand's place.
    m = transpose(m);
    if m[1][0] != 0.25 or m[1][2] != 0.0 or m[2][1] != -0.25 or m[2][0] != 0.125 { alarm(0o4); }
    $tests::set_raw(slot: 2, value: m[2][0]);
    m[2][0] = -0.5;
    m[1] = [0.0, 0.0, 0.25];
    if m[2][0] != -0.5 or m[1][2] != 0.25 or m[1][0] != 0.0 or m[0][0] != 0.5 { alarm(0o5); }
    let b = Body { frame: [[0.0, 0.0, 0.0], [0.0, 0.0, 0.0], [0.0, 0.0, 1.5]], k: 0.5 };
    goto check(m: m, b: b);
}
