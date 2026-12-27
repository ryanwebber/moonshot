// Types are checked even where a name failed to resolve, so one run reports both.
// expect-error: error[E0104]: unknown name `missing`
// expect-error: error[E0110]: expected `bool`, found `int`
state main () [] {
    let a: int = missing + 1;
    if 3 {
        done;
    }
    done;
}
