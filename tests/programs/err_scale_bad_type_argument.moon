// `sp` and `dp` take one scale, written `Bk`; `int` and `bool` take none.
// expect-error: 7:15 error[E0115]: `sp` takes a scale, such as `sp<B3>`
// expect-error: 8:12 error[E0115]: `dp` takes a scale, such as `dp<B3>`
// expect-error: 9:19 error[E0115]: `dp` takes one scale, and then a unit if it has one, as in `dp<B9, m/s>`
// expect-error: 10:16 error[E0115]: `int` takes no scale
state main () [] {
    let a: sp<b3> = 1;
    let b: dp = 1;
    let c: dp<B2, B3> = 1;
    let d: int<B3> = 1;
    done;
}
