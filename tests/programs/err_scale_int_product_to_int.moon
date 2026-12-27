// `int` is `sp<B14>`, so the product of two is a `dp<B28>`, which an `int` parameter doesn't take
// without an `as`.
// expect-error: 7:30 error[E0112]: `dp<B28>` doesn't implicitly convert to `int`
state main () [] {
    let a: int = 12;
    let b: int = 30;
    $tests::exit_with(value: a * b);
    done;
}
