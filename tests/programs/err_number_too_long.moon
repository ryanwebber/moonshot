// expect-error: error[E0005]: `1234567890123456789012345678901234567890` has too many digits
state main () [] {
    $tests::exit_with(value: 1234567890123456789012345678901234567890);
}
