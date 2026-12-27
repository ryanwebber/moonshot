// expect-error: error[E0806]: `helper` is a sub, and only a state can `yield`
state main () [] {
    helper();
    done;
}

sub helper() {
    yield;
}
