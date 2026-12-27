// A sub returns its declared type; a product is a dp.
// expect-error: 8:12 error[E0112]: `dp<B4>` doesn't implicitly convert to `sp<B4>`
state main () [] {
    done;
}

sub area(a: sp<B2>, b: sp<B2>) -> sp<B4> {
    return a * b;
}
