// The unit of a quotient is the units divided: m / (m/s) is s, which isn't an acceleration.
// expect-error: 4:27 error[E0118]: `h / v` is in `s`, but `a` is declared in `m/s2`
sub decel(h: dp<B24, m>, v: sp<B9, m/s>) -> sp<B4, m/s2> {
    let a: sp<B4, m/s2> = h / v;
    return a;
}

state main () [] {
    done;
}
