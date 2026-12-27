// expect-error: error[E0207]: `f` never returns a value
state main () [] {}

sub f() -> WORD {
    let a: WORD = 1;
}
