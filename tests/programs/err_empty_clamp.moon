// `clamp`'s constant ends must be in order.
// expect-error: 5:18 error[E0603]: `clamp`'s `lo` is above its `hi`
state main () [] {
    let x: int = 5;
    let y: int = clamp(x, lo: 10, hi: -10);
    $tests::set_raw(slot: 0, value: y);
    done;
}
