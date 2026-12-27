// Units are the named ones (semantics 2.2): programs can't define new ones.
// expect-error: 6:19 error[E0117]: unknown unit `mph`
// expect-error: 7:31 error[E0117]: unknown unit `t`
// expect-error: 8:32 error[E0117]: unknown unit `s^2`
state main () [] {
    let v: sp<B9, mph> = 3.0;
    let w: sp<B9, m/s> = 2.0m/t;
    let a: sp<B4, m/s2> = 1.0m/s^2;
    done;
}
