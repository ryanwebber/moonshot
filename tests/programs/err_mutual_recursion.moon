// expect-error: Recursion isn't supported (each function has one static workspace): even -> odd -> even
state main () [] {
    $tests::exit_with(value: even(n: 1));
}

sub even(n: WORD) -> WORD {
    return odd(n: n);
}

sub odd(n: WORD) -> WORD {
    return even(n: n);
}
