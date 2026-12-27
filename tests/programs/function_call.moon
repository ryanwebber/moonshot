// expect: ASSRTVAL = 5678
state main () [] {
    $tests::exit_with(value: test());
}

sub test() -> WORD {
    return 5678;
}
