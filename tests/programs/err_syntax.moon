// expect-error: err_syntax.moon:5:5: unexpected `goto`
state main () [] {
    let a: WORD = 1;

    goto other();
}
