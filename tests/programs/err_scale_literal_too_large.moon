// An sp<B3> holds values strictly between -8 and 8. A literal that rounds to a value off by more
// than 0.1% is a warning, not an error.
// expect-error: 6:21 error[E0208]: `9.0` doesn't fit in `sp<B3>`
// expect-error: 7:21 error[E0208]: `-8.0` doesn't fit in `sp<B3>`
state main () [] {
    let a: sp<B3> = 9.0;
    let b: sp<B3> = -8.0;
    let c: sp<B9> = 0.3;
    done;
}
