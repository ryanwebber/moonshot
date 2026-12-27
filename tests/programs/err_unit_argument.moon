// An argument's unit must be its parameter's.
// expect-error: 8:26 error[E0118]: `h` is in `m`, but parameter `rate` of `descend` is in `m/s`
sub descend(rate: sp<B9, m/s>) -> sp<B9, m/s> {
    return rate;
}

sub mistake(h: sp<B9, m>) -> sp<B9, m/s> {
    return descend(rate: h);
}

state main () [] {
    done;
}
