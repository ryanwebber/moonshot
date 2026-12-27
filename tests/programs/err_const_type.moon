// expect-error: error[E0110]: expected `bool`, found `int`
// expect-error: error[E0208]: `4.0` doesn't fit in `sp<B1>`
// expect-error: error[E0112]: `sp<B3>` doesn't implicitly convert to `sp<B1>`
// expect-error: error[E0118]: `1.5s` is in `s`, but `STEP` is declared in `m`
// expect-error: error[E0110]: expected `int`, found `bool`
// A `const`'s value is checked against its type as a `let`'s is: scales, units and conversions.
const FLAG: bool = 3;
const BIG: sp<B1> = 4.0;
const WIDE: sp<B3> = 0.5;
const NARROW: sp<B1> = WIDE;
const STEP: sp<B3, m> = 1.5s;
const COUNT: int = true;
state main () [] {
    done;
}
