// Two lengths in different units don't add without a conversion: `ft` isn't `m`.
// expect-error: 4:12 error[E0118]: can't subtract `ft` from `m`
sub margin(h: sp<B14, m>, floor: sp<B14, ft>) -> sp<B14, m> {
    return h - floor;
}

state main () [] {
    done;
}
