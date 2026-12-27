// expect-error: Recursion isn't supported (each function has one static workspace): f -> f
state main () [] {
    $tests::exit_with(value: f(n: 1));
}

sub f(n: WORD) -> WORD {
    return f(n: n);
}
