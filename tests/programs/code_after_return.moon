// Statements after a `return` are checked and compiled, but never run.
// expect: ASSRTVAL = 7
state main () [] {
    $tests::exit_with(value: f());
    done;
}

sub f() -> int {
    return 7;
    return 8;
}
