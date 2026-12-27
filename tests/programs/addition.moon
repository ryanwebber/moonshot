// expect: ASSRTVAL = 1235
state main () [] {
    let a: int = 1234;
    $tests::exit_with(value: a + 1);
    done;
}
