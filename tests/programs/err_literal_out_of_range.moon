// An `int` holds -16383 to 16383.
// expect-error: error[E0208]: `16384` doesn't fit in `int`
state main () [] {
    $tests::exit_with(value: 16384);
}
