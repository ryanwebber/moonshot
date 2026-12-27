// expect-error: error[E0205]: `f` doesn't return a value
state main () [] {}

sub f() {
    return 1;
}
