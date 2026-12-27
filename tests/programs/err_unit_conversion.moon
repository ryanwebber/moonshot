// `as` changes a unit only where no code is needed: attaching one, dropping one, or between
// units one apart by a factor of 1 (`m*rad` and `m`). Other conversions in one dimension are
// deferred (ir.md), and a range or slot is a plain number.
// expect-error: 9:12 error[E0120]: converting `m` to `ft` isn't supported yet
// expect-error: 7:17 error[E0118]: a `for` range must be a plain number, but `3s` is in `s`
sub up(h: sp<B14, m>) -> sp<B14, ft> {
    for i in 0..3s {
    }
    return h as sp<B14, ft>;
}
state main () [] {
    done;
}
