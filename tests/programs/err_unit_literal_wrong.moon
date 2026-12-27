// A literal's unit must be the one its place has, or one of the same dimension.
// expect-error: 4:26 error[E0118]: `5.0m` is in `m`, but `r` is declared in `m/s`
state main () [] {
    let r: sp<B9, m/s> = 5.0m;
    done;
}
