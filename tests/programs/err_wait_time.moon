// A wait's time is a `time`, and how long `wait` waits is a duration: a number with no unit or
// the wrong one isn't, and `time` is one type, with no scale or unit to give.
// expect-error: 9:31 error[E0118]: `n` has no unit, but parameter `time` of `wait_until` is in `cs`
// expect-error: 12:21 error[E0115]: `time` takes no scale or unit
// expect-error: 16:19 error[E0118]: can't add `cs` and `m`
state main () {
    let n: int = 5;
    if n > 4 {
        goto wait_until(time: n) then goto main();
    }
    if n > 3 {
        let t: time<cs> = $clock::now();
        goto wait_until(time: t) then goto main();
    }
    if n > 2 {
        goto wait(for: 3m) then goto main();
    }
    done;
}
