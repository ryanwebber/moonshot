// expect-error: error[E0110]: `==` can't compare `Option`s
// expect-error: error[E0110]: `!=` can't compare `Option`s
// expect-error: error[E0701]: this `match` isn't exhaustive: `None` isn't covered
// expect-error: error[E0111]: `n` can't be assigned: it's bound by a pattern
// expect-error: error[E0703]: this pattern can't match a `Phase`
// expect-error: error[E0702]: this arm can't be reached
// expect-error: error[E0110]: expected `bool`, found `int`
enum Phase { Braking, Approach }

state main () [] {
    let a: Option<int> = Some(1);
    if a == None or a != a {
        alarm(0o1);
    }
    match a {
        Some(n) => { n = 2; }
    }
    let p = Phase::Braking;
    match p {
        Some(_) => alarm(0o2),
        _ => alarm(0o3),
    }
    match a {
        Some(_) => alarm(0o4),
        Some(n) => alarm(0o5),
        None => alarm(0o6),
    }
    let b: Option<bool> = Some(3);
    done;
}
