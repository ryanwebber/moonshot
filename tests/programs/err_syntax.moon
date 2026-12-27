// expect-error: 5:5 error[E0002]: unexpected `goto`
state main () [] {
    let a: WORD = 1;

    goto other();
}
