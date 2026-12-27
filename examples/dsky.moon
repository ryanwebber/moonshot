prog {
    .verb = 00;
    .noun = 00;
    .entry = main;
}

state main () [] {
    let c: WORD = 2;
    let q: WORD = add(a: 1, b: c);
    $tests::exit_with(value: q);
}

sub add(a: WORD, b: WORD) -> WORD {
    return a + b;
}
