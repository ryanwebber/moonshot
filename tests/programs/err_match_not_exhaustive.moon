// expect-error: error[E0701]: this `match` isn't exhaustive: `Phase::Approach` and `Phase::Terminal` aren't covered
// expect-error: error[E0701]: this `match` isn't exhaustive: `false` isn't covered
enum Phase { Braking, Approach, Terminal }

sub gain(p: Phase) -> int {
    return match p {
        Phase::Braking => 1,
    };
}

state main () [] {
    let on = gain(p: Phase::Braking) == 1;
    match on {
        true => alarm(0o1),
    }
    done;
}
