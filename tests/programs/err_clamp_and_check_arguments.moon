// `clamp` and `check` take their first argument unnamed and the rest by name.
// expect-error: 14:24 error[E0203]: `clamp` takes its first argument without a name
// expect-error: 15:18 error[E0203]: call to `clamp` is missing parameter `hi`
// expect-error: 16:42 error[E0201]: `clamp` has no parameter `mid`
// expect-error: 17:24 error[E0110]: expected a number, found `bool`
// expect-error: 18:31 error[E0110]: expected `int`, found `bool`
// expect-error: 19:11 error[E0110]: expected `bool`, found `int`
// expect-error: 20:5 error[E0203]: call to `check` is missing parameter `alarm`
// expect-error: 21:11 error[E0201]: `alarm` has no parameter `code`
// expect-error: 22:5 error[E0203]: `alarm` takes one argument, but this gives it 0
state main () [] {
    let x: int = 5;
    let flag: bool = true;
    let a: int = clamp(lo: 0, hi: 10);
    let b: int = clamp(x, lo: 0);
    let c: int = clamp(x, lo: 0, hi: 10, mid: 3);
    let d: int = clamp(flag, lo: 0, hi: 1);
    let e: int = clamp(x, lo: flag, hi: 1);
    check(x, alarm: 0o4001);
    check(x > 1);
    alarm(code: 0o4001);
    alarm();
    done;
}
