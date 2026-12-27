// expect: ASSRTVAL = 21
state main () [] {
    $tests::exit_with(value: pick(b: 20, a: 1));
}

sub pick(a: WORD, b: WORD) -> WORD {
    return a + b;
}
