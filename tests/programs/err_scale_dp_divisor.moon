// The divisor of a basic division is single precision. Dividing by a dp is the interpreter's.
// expect-error: 6:21 error[E0004]: dividing by a `dp` isn't supported yet
state main () [] {
    let a: sp<B4> = 3.0;
    let d: dp<B4> = 2.0;
    let q: sp<B2> = a / d;
    done;
}
