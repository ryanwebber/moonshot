// An sp<B3> holds values strictly between -8 and 8. A literal outside that is an error, with or
// without a `~`.
// expect-error: 7:21 error[E0208]: `9.0` doesn't fit in `sp<B3>`
// expect-error: 8:21 error[E0208]: `-8.0` doesn't fit in `sp<B3>`
// expect-error: 9:21 error[E0208]: `~8.0` doesn't fit in `sp<B3>`
state main () [] {
    let a: sp<B3> = 9.0;
    let b: sp<B3> = -8.0;
    let c: sp<B3> = ~8.0;
    done;
}
