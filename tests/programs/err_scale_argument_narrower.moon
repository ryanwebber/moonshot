// An argument converts to its parameter's type only if the parameter holds its range.
// expect-error: 5:10 error[E0112]: `sp<B6>` doesn't implicitly convert to `sp<B3>`
state main () [] {
    let y: sp<B6> = 20.0;
    f(x: y);
    done;
}

sub f(x: sp<B3>) {}
