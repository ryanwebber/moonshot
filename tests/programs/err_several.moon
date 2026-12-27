// Errors in different functions are all reported in one run.
// expect-error: could not compile: 3 errors
state main () [] {
    $tests::exit_with(value: missing);
}

sub f() -> WORD {
    return g();
}

sub h(a: WORD, a: WORD) {}
