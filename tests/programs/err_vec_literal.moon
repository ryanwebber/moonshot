// expect-error: error[E0115]: a `vec` holds numbers, not `bool`
// expect-error: error[E0135]: a vector literal has three components, not 2
// expect-error: error[E0118]: a `vec`'s components are in one unit, not `m` and `s`
// expect-error: error[E0110]: expected a number, found `bool`
// expect-error: error[E0113]: `0.5` needs a type
type Flags = vec<bool>;

state main () [] {
    let a: vec<sp<B3>> = [1.0, 2.0];
    let m: sp<B3, m> = 1.0m;
    let b = [m, 2.0m, 3.0s];
    let c: vec<sp<B3>> = [1.0, 2.0, true];
    let d = [1, 2, 0.5];
    done;
}
