// expect: ASSRTVAL = 5678
state main () [] {
    $tests::exit_with(value: test());
    done;
}

sub test() -> int {
    return 5678;
}
