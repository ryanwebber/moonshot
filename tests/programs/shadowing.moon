// A `let` can shadow an earlier one, and its initialiser reads the earlier one.
// expect: ASSRTVAL = 3
state main () [] {
    let a: WORD = 1;
    let a: WORD = a + 2;
    $tests::exit_with(value: a);
}
