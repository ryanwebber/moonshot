// The product of two sps is a dp, at the sum of their scales (semantics 3.1).
// expect-error: 6:21 error[E0112]: `dp<B7>` doesn't implicitly convert to `sp<B7>`
state main () [] {
    let a: sp<B3> = 1.5;
    let b: sp<B4> = 3.0;
    let p: sp<B7> = a * b;
    done;
}
