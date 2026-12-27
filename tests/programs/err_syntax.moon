// expect-error: error[E0002]: unexpected `goto`
state main () [] {
    let a: WORD = 1;

    goto other();
}
