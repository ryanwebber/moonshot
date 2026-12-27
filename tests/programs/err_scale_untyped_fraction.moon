// A `let` with no type takes `int` from a whole literal, but a fraction could be any scale.
// expect-error: 5:13 error[E0113]: `0.5` needs a type
state main () [] {
    let n = 3;
    let a = 0.5;
    done;
}
