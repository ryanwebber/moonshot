// expect-error: error[E0401]: recursion isn't supported: even -> odd -> even
state main () [] {
    $tests::exit_with(value: even(n: 1));
}

sub even(n: WORD) -> WORD {
    return odd(n: n);
}

sub odd(n: WORD) -> WORD {
    return even(n: n);
}
