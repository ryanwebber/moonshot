// expect-error: error[E0206]: `f` must return a value
state main () [] { done; }

sub f() -> int {
    return;
}
