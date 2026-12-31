// `saturate` applies to `+`, `-`, `*`, `/` and `as`, and `wrap` to `+` and `-`: around anything
// else, or an operation that already saturates or wraps, they're an error. A product saturates
// into its place's type, so it needs one.
// expect-error: 11:46 error[E0601]: `saturate` has nothing to saturate
// expect-error: 12:42 error[E0601]: `wrap` has nothing to wrap
// expect-error: 13:46 error[E0601]: `saturate` has nothing to saturate
// expect-error: 14:46 error[E0601]: `saturate` has nothing to saturate
// expect-error: 15:37 error[E0601]: `saturate` has no type to saturate this product into
state main () {
    let a: int = 1;
    $tests::set_raw(slot: 0, value: saturate(a));
    $tests::set_raw(slot: 1, value: wrap(a / a));
    $tests::set_raw(slot: 2, value: saturate(-a));
    $tests::set_raw(slot: 3, value: saturate(wrap(a + a)));
    $tests::set_raw(slot: 4, value: saturate(a * a));
    done;
}
