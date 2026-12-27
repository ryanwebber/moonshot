// expect-error: error[E0124]: `A` is defined in terms of itself
// expect-error: error[E0124]: `C` is defined in terms of itself
// A `const` can't be defined in terms of itself, directly or through another. Its uses report
// nothing more.
const A: int = B;
const B: int = -A;
const C: int = C;
state main () [] {
    let a = A + 1;
    alarm(C);
    done;
}
