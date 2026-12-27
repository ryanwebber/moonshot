// expect-error: 5:5 error[E0002]: unexpected `goto`
state main () [] {
    let a: int = 1;

    goto other();
}
