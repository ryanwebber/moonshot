// expect-error: 5:5 error[E0002]: unexpected `else`
state main () [] {
    let a: int = 1;

    else;
}
