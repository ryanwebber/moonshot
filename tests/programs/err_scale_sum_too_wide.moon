// The sum of an sp<B2> and an sp<B5> is an sp<B5> (semantics 3.1). Putting it back in an sp<B2>
// could lose range, so it needs an `as`.
// expect-error: 7:21 error[E0112]: `sp<B5>` doesn't implicitly convert to `sp<B2>`
state main () [] {
    let a: sp<B2> = 1.5;
    let b: sp<B5> = 3.0;
    let c: sp<B2> = a + b;
    done;
}
