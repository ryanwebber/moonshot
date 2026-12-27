// Each call's result must survive the next call to the same function.
// expect: ASSRTVAL = 3
state main () [] {
    $tests::exit_with(value: id(x: 1) + id(x: 2));
}

sub id(x: WORD) -> WORD {
    return x;
}
