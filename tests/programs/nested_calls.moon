// An argument that calls the same function mustn't clobber parameters already passed.
// expect: ASSRTVAL = 31
state main () [] {
    $tests::exit_with(value: sum(a: 1, b: sum(a: 10, b: 20)));
    done;
}

sub sum(a: int, b: int) -> int {
    return a + b;
}
