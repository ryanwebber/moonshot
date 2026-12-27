// `as` converts between units of one dimension, never between dimensions (semantics 2.4).
// expect-error: 4:26 error[E0119]: can't convert `m` to `m/s`: they measure different things
sub demo(a: dp<B24, m>) -> sp<B9, m/s> {
    let y: sp<B9, m/s> = a as sp<B9, m/s>;
    return y;
}

state main () [] {
    done;
}
