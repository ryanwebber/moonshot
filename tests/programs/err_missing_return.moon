// expect-error: error[E0207]: `f` never returns a value
state main () [] {}

sub f() -> int {
    let a: int = 1;
}
