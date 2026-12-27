// dp times dp is the interpreter's DMP.
// expect-error: 5:21 error[E0004]: `dp` times `dp` isn't supported yet
state main () [] {
    let d: dp<B4> = 2.0;
    let p: dp<B8> = d * d;
    done;
}
