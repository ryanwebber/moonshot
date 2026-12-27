// `as` converts between numbers. A bool isn't one.
// expect-error: 5:18 error[E0114]: `as` can't convert `bool` to `int`
state main () [] {
    let flag: bool = true;
    let n: int = flag as int;
    done;
}
