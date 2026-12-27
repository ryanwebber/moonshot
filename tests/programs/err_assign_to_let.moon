// expect-error: 4:5 error[E0111]: `a` can't be assigned: it's a `let`
state main () [] {
    let a: int = 1;
    a = 2;
    done;
}
