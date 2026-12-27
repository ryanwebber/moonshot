// expect-error: 3:5 error[E0501]: `main` is a state, and a state can't `return`
state main () [] {
    return;
}
