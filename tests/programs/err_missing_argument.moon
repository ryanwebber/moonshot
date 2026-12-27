// expect-error: error[E0203]: call to `sum` is missing parameter `b`
state main () [] {
    $tests::exit_with(value: sum(a: 1));
}

sub sum(a: WORD, b: WORD) -> WORD {
    return a + b;
}
