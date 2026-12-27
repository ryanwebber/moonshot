// `+` needs the same unit on both sides (semantics 2.2): a length and a speed don't add.
// expect-error: 4:12 error[E0118]: can't add `m` and `m/s`
sub next(h: dp<B24, m>, v: sp<B9, m/s>) -> dp<B24, m> {
    return h + v;
}

state main () [] {
    done;
}
