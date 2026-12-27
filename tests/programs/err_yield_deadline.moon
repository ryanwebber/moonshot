// A deadline is a `time`, and the time `yield after` waits is one too: a number with no unit or
// the wrong one isn't, and `time` is one type, with no scale or unit to give.
// expect-error: 8:14 error[E0118]: `n` has no unit, but `yield` waits until a time in `cs`
// expect-error: 9:17 error[E0115]: `time` takes no scale or unit
// expect-error: 10:11 error[E0118]: can't add `cs` and `m`
state main () [] {
    let n: int = 5;
    yield at n;
    let t: time<cs> = $clock::now();
    yield after 3m;
    done;
}
