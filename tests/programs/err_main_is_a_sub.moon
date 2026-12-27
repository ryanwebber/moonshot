// expect-error: error[E0109]: `main` is a sub, but the program starts in a state
sub main () {
    $tests::exit_with(value: 1);
}
