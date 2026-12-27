// expect-error: error[E0133]: a `vec`'s index is a constant 0, 1 or 2
// expect-error: error[E0133]: a `vec`'s index is a constant 0, 1 or 2
// expect-error: error[E0134]: `int` has no components to index
state main () [] {
    let v: vec<sp<B3>> = [1.0, 2.0, 3.0];
    let a = v[3];
    var i: int = 1;
    let b = v[i];
    let n: int = 4;
    let c = n[0];
    done;
}
