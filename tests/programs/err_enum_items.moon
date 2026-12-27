// expect-error: error[E0123]: `Phase` has two variants named `Braking`
// expect-error: error[E0122]: `Phase` has no variant `Landing`
// expect-error: error[E0122]: `Rate` isn't an enum, so it has no variants
// expect-error: error[E0004]: a pattern can't bind a name yet
enum Phase { Braking, Approach, Braking }
type Rate = sp<B3>;

state main () [] {
    let p = Phase::Landing;
    let r = Rate::Fast;
    match Phase::Approach {
        Braking => alarm(0o1),
        _ => alarm(0o2),
    }
    done;
}
