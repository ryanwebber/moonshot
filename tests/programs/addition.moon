// expect: ASSRTVAL = 1235
state main () [] {
    let a: WORD = 1234;
    $tests::exit_with(value: a + 1);
}
