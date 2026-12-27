// expect-error: error[E0112]: `sp<B3>` doesn't implicitly convert to `sp<B1>`
// expect-error: error[E0110]: expected `bool`, found `int`
// Every arm converts implicitly to the first arm's type (semantics 2.5).
enum Phase { Braking, Approach }

sub gain(p: Phase, small: sp<B1>, large: sp<B3>) -> sp<B3> {
    return match p {
        Phase::Braking => small,
        Phase::Approach => large,
    };
}

state main () [] {
    let n = match Phase::Approach {
        Phase::Braking => 1,
        Phase::Approach => true,
    };
    done;
}
