// expect-error: error[E0110]: expected `Option<int>`, found `int`
// expect-error: error[E0118]: this value is in `m`, but parameter `at` of `push` is in `m/s`
// expect-error: error[E0110]: expected `int`, found `Vec2`
// expect-error: error[E0110]: expected `Option<Vec2>`, found `Option<int>`
// expect-error: error[E0110]: expected `vec<sp<B9, m/s>>`, found `sp<B9, m/s>`
// Subs are typed: an argument converts to its parameter's type, and a `return` to the return
// type, only as a `let` would. Records, `Option`s and `vec`s are no different.
type Vec2 = { x: int, y: int };
type Speed = sp<B9, m/s>;

state main () [] {
    let v = Vec2 { x: 1, y: 2 };
    let n = length(of: v);
    let o = maybe(v: 3);
    let w = push(at: [1.0m, 2.0m, 3.0m]);
    done;
}

sub length(of: Vec2) -> int {
    return of;
}

sub maybe(v: Option<int>) -> Option<Vec2> {
    return v;
}

sub push(at: vec<Speed>) -> vec<Speed> {
    return at[0];
}
