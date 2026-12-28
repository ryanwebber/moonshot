// A wake time is a `time`, and the time `goto … after` waits is a duration: a number with no unit
// or the wrong one isn't, and `time` is one type, with no scale or unit to give.
// expect-error: 9:24 error[E0118]: `n` has no unit, but `goto` waits until a time in `cs`
// expect-error: 12:21 error[E0115]: `time` takes no scale or unit
// expect-error: 16:21 error[E0118]: can't add `cs` and `m`
state main () {
    let n: int = 5;
    if n > 4 {
        goto main() at n;
    }
    if n > 3 {
        let t: time<cs> = $clock::now();
        goto main() at t;
    }
    if n > 2 {
        goto main() after 3m;
    }
    done;
}
