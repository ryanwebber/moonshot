// expect-error: error[E0207]: `f` can reach its end without returning a value
state main () [] { done; }

sub f() -> int {
    let a: int = 1;
}
