// A scale is within ±1000: far more than any value needs, and few enough that every computed one
// is too.
// expect-error: 5:15 error[E0116]: scale 1001 is out of range
state main () [] {
    let a: sp<B1001> = 1;
    done;
}
