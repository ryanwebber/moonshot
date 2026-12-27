// expect-error: 7:1 error[E0503]: state `main` can reach its end without being `done`
state main () [] {
    var a: int = 1;
    if a == 1 {
        done;
    }
}
