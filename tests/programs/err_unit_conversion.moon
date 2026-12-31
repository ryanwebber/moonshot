// `as` converts between units of one dimension by a factor an `sp` holds, rounded. One too large
// to work out, as from `mct8` to `s8` (256000^8 / 3^8), is an error; a range or slot is a plain
// number.
// expect-error: 9:12 error[E0140]: can't convert `mct8` to `s8`: the factor is too large or too small
// expect-error: 7:17 error[E0118]: a `for` range must be a plain number, but `3s` is in `s`
sub up(t: sp<B14, mct8>) -> sp<B14, s8> {
    for i in 0..3s {
    }
    return t as sp<B14, s8>;
}
state main () {
    done;
}
