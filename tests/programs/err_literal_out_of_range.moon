// expect-error: Integer literal 16384 doesn't fit in a 15-bit word
state main () [] {
    $tests::exit_with(value: 16384);
}
