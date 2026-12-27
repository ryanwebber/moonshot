// expect-error: error[E0004]: a pattern inside `Some` can only be a name or `_` for now
// expect-error: error[E0703]: only `Some` takes a pattern in parentheses
// expect-error: error[E0115]: `Option` takes one type, as in `Option<Rate>` or `Option<sp<B9, m/s>>`
enum Phase { Braking, Approach }

state main () [] {
    let a: Option<Phase> = Some(Phase::Approach);
    match a {
        Some(Phase::Approach) => alarm(0o1),
        Phase(x) => alarm(0o2),
        _ => alarm(0o3),
    }
    let b: Option<14> = None;
    done;
}
