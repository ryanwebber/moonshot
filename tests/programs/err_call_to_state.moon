// expect-error: error[E0108]: `main` is a state, not a sub
state main () [] {
    helper();
}

sub helper() {
    main();
}
