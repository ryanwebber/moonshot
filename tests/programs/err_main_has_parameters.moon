// expect-error: error[E0109]: `main` has parameters, but nothing gives them values
state main (x: int) [x] {
    $tests::exit_with(value: x);
}
