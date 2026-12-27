// expect-error: error[E0805]: `helper` is a sub, not a state
state main () [] {
    goto helper();
}

sub helper() {
}
