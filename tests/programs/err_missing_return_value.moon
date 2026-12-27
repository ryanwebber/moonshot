// expect-error: error[E0206]: `f` must return a value
state main () [] {}

sub f() -> WORD {
    return;
}
