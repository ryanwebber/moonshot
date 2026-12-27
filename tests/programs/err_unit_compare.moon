// Comparisons need the same unit on both sides, as `+` and `-` do.
// expect-error: 4:8 error[E0118]: can't compare `m/s` with `m`
sub slow(v: sp<B9, m/s>, h: dp<B24, m>) -> bool {
    if v < h {
        return true;
    }
    return false;
}

state main () [] {
    done;
}
