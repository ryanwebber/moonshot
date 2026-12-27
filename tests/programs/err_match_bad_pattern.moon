// expect-error: error[E0703]: this pattern can't match a `Phase`
// expect-error: error[E0703]: this pattern can't match a `Phase`
// expect-error: error[E0703]: this pattern can't match a `int`
// expect-error: error[E0004]: a block can't give a value yet
enum Phase { Braking, Approach }
enum Mode { Auto, Manual }

state main () [] {
    let p = Phase::Approach;
    match p {
        true => alarm(0o1),
        Mode::Auto => alarm(0o2),
        _ => alarm(0o3),
    }
    match 3 {
        Phase::Braking => alarm(0o4),
        _ => alarm(0o5),
    }
    let n = match p {
        Phase::Braking => { let one = 1; }
        _ => 2,
    };
    done;
}
