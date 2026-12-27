// expect-error: 4:17 error[E0504]: a `for` range must be a constant
state main () [] {
    let n: int = 3;
    for i in 0..n {
    }
    done;
}
