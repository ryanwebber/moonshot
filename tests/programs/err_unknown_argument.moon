// expect-error: error[E0201]: `sum` has no parameter `c`
state main () [] {
    $tests::exit_with(value: sum(a: 1, b: 2, c: 3));
}

sub sum(a: WORD, b: WORD) -> WORD {
    return a + b;
}
