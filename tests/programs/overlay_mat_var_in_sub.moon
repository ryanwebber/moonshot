// A sub that multiplies a module-level `mat` var by a `vec`: the var is copied into the sub's
// workspace for `MXV`, and the product shares words with that copy once `MXV` has read it.
// The overlay verifier counts each interpretive op's words at its address (a `dp`'s two, a
// vector's six, a `mat`'s eighteen), so it sees the whole copy read and the whole product
// stored.
// A quarter turn about z, at half size.
var R: mat<dp<B1>> = [[0.0, 0.5, 0.0], [-0.5, 0.0, 0.0], [0.0, 0.0, 0.5]];

sub f(v: vec<dp<B24, m>>) -> vec<dp<B24, m>> {
    return saturate(R * v);
}

state main () {
    let s = f(v: [1.0m, 2.0m, 3.0m]);
    if s[0] != 1.0m { goto $tests::fail(code: 1); }
    if s[1] != -0.5m { goto $tests::fail(code: 2); }
    if s[2] != 1.5m { goto $tests::fail(code: 3); }
    goto $tests::pass;
}
