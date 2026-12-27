// Errors in different functions are all reported in one run.
// expect-error: 7:30 error[E0104]: unknown name `missing`
// expect-error: 11:12 error[E0105]: unknown sub `g`
// expect-error: 14:16 error[E0107]: parameter `a` is declared twice
// expect-error: could not compile: 3 errors
state main () [] {
    $tests::exit_with(value: missing);
}

sub f() -> WORD {
    return g();
}

sub h(a: WORD, a: WORD) {}
