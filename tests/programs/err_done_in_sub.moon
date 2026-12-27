// expect-error: 8:5 error[E0502]: `f` is a sub, and only a state can be `done`
state main () [] {
    f();
    done;
}

sub f() {
    done;
}
