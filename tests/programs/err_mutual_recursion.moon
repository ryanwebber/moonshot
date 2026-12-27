// expect-error: error[E0401]: recursion isn't supported: even -> odd -> even
state main () [] {
    $tests::exit_with(value: even(n: 1)); done;
}

sub even(n: int) -> int {
    return odd(n: n);
}

sub odd(n: int) -> int {
    return even(n: n);
}
