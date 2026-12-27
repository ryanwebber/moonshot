// A number type takes its scale first and its unit second: `sp<B9, m/s>`.
// expect-error: 4:13 error[E0115]: `sp` takes a scale, then a unit, as in `sp<B9, m/s>`
// expect-error: 5:13 error[E0115]: `sp` takes a scale, then a unit, as in `sp<B9, m/s>`
sub f(a: sp<m/s>) {}
sub g(b: sp<m, B9>) {}

state main () [] {
    done;
}
