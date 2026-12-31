// expect-error: error[E0115]: a `mat` holds `dp`s, not `sp<B1>`
// expect-error: error[E0110]: a `mat`'s rows are of one type, not `vec<dp<B1>>` and `vec<dp<B2>>`
// expect-error: error[E0110]: a `mat`'s rows are `vec<dp>`s, not `sp<B1>`
// expect-error: error[E0110]: expected a number, found `mat<dp<B1>>`
// expect-error: error[E0110]: expected a number, found `mat<dp<B1>>`
// expect-error: error[E0110]: expected a number, found `mat<dp<B1>>`
// expect-error: error[E0110]: `==` can't compare `mat`s
// expect-error: error[E0110]: `transpose` takes a `mat`
// expect-error: error[E0133]: a `vec`'s index is a constant 0, 1 or 2
// expect-error: error[E0110]: `*` multiplies a `mat` by a `vec`
// expect-error: error[E0110]: `*` multiplies a `mat` by a `vec`
// expect-error: error[E0131]: a module-level `var` is assigned whole: `g` has no parts to assign
// expect-error: error[E0131]: a module-level `var` is assigned whole: `w` has no parts to assign
var g: mat<dp<B1>> = [[0.5, 0.0, 0.0], [0.0, 0.5, 0.0], [0.0, 0.0, 0.5]];
var w: vec<dp<B1>> = [0.5, 0.0, 0.0];
state main () {
    let a: mat<sp<B1>> = g;
    let e: mat<dp<B1>> = [[0.5, 0.0, 0.0], [0.0, 0.5, 0.0], [0.0, 0.0, 0.5 as dp<B2>]];
    let s: sp<B1> = 0.5;
    let f = [g[0], s, g[2]];
    let b = g + g;
    let c = -g;
    let h = g == g;
    let d = transpose(g[0]);
    let k = g[3];
    let m = g * s;
    let n = g * g;
    g[1][2] = 0.25;
    w[1] = 0.25;
    done;
}
