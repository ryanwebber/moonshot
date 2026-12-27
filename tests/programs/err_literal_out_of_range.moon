// expect-error: error[E0208]: integer literal 16384 doesn't fit in a word
state main () [] {
    $tests::exit_with(value: 16384);
}
