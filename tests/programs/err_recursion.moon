// expect-error: error[E0401]: recursion isn't supported: f -> f
state main () [] {
    $tests::exit_with(value: f(n: 1));
}

sub f(n: WORD) -> WORD {
    return f(n: n);
}
