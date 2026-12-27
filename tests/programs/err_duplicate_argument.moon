// expect-error: error[E0202]: parameter `a` of `sum` is given more than once
state main () [] {
    $tests::exit_with(value: sum(a: 1, a: 2, b: 3));
}

sub sum(a: WORD, b: WORD) -> WORD {
    return a + b;
}
