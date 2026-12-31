// expect-error: error[E0110]: `+` can't combine a `vec` and a number
// expect-error: error[E0110]: `*` can't multiply two `vec`s
// expect-error: error[E0110]: `/` divides by a number, not a `vec`
// expect-error: error[E0110]: `==` can't compare `vec`s
// expect-error: error[E0004]: `abs` of a `vec` is its length, which isn't supported yet
// expect-error: error[E0114]: `as` can't convert `vec<sp<B3>>` to `int`
// expect-error: error[E0110]: expected `vec<sp<B5>>`, found `sp<B3>`
// expect-error: error[E0110]: `dot` takes two `vec`s
// expect-error: error[E0203]: `dot` takes two arguments, but this gives it 1
// expect-error: error[E0201]: `dot` has no parameter `b`
state main () {
    let v: vec<sp<B3>> = [1.0, 2.0, 3.0];
    let s: sp<B3> = 1.0;
    let a = v + s;
    let b = v * v;
    let c = s / v;
    let d = v == v;
    let e = abs(v);
    let h = v as int;
    let i: vec<sp<B5>> = s;
    let f = dot(v, s);
    let g = dot(v);
    let j = dot(v, b: v);
    done;
}
