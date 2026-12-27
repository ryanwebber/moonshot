// expect-error: 3:18 error[E0110]: expected `int`, found `bool`
state main () [] {
    let a: int = true;
    done;
}
