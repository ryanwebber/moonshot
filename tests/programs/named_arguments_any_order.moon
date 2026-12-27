// expect: ASSRTVAL = 21
state main () [] {
    $tests::exit_with(value: pick(b: 20, a: 1));
    done;
}

sub pick(a: int, b: int) -> int {
    return a + b;
}
