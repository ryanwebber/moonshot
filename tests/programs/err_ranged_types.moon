// Ranged types (semantics 2.5): what a range is written with, and what converts to one.
// expect-error: 10:18 error[E0505]: the range 5..1 is empty
// expect-error: 11:18 error[E0115]: `bool` has no range
// expect-error: 12:37 error[E0118]: `100` has no unit, but `sp<B9, m/s>` is in `m/s`
// expect-error: 13:32 error[E0118]: `100s` is in `s`, but `sp<B9, m>` is in `m`
// expect-error: 19:23 error[E0504]: a type's range must be a constant
// expect-error: 23:19 error[E0112]: `int` doesn't implicitly convert to `int in 0..7`
// expect-error: 24:19 error[E0208]: `8` is outside `int in 0..7`
type Slot = int in 0..7;
type Empty = int in 5..1;
type Flag = bool in 0..1;
type Speed = sp<B9, m/s> in 0.0m/s..100;
type Length = sp<B9, m> in 0m..100s;

sub limit() -> int {
    return 3;
}

type Wide = int in 0..limit();

state main () [] {
    var n: int = 9;
    let s: Slot = n;
    let t: Slot = 8;
    let u: Slot = s;
    $tests::exit_with(value: u);
    done;
}
