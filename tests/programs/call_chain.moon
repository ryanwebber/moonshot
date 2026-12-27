// expect: ASSRTVAL = 6
state main () [] {
    let x: WORD = first(n: 1);
    $tests::exit_with(value: x);
}

sub first(n: WORD) -> WORD {
    let m: WORD = second(n: n + 1);
    return m + 1;
}

sub second(n: WORD) -> WORD {
    return third(n: n) + n;
}

sub third(n: WORD) -> WORD {
    return n + 1;
}
