// expect-error: error[E0702]: this arm can't be reached
// expect-error: error[E0702]: this arm can't be reached
// expect-error: error[E0702]: this arm can't be reached
enum Phase { Braking, Approach }

state main () [] {
    let p = Phase::Approach;
    // The same variant twice.
    match p {
        Phase::Braking => alarm(0o1),
        Phase::Braking => alarm(0o2),
        Phase::Approach => alarm(0o3),
    }
    // An arm after `_`.
    match p {
        _ => alarm(0o4),
        Phase::Approach => alarm(0o5),
    }
    // `_` when every variant is covered.
    let n = match p {
        Phase::Braking => 1,
        Phase::Approach => 2,
        _ => 3,
    };
    done;
}
