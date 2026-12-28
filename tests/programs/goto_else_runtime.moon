// A `goto … else` block may end in either runtime state: here the `requires` fails, and the
// `else` aborts.
// expect: PROGLITE = -16127
// expect-alarm: 04004
sub climbing(rate: int) -> bool {
    return rate > 0;
}

state main () {
    goto climb(rate: -3) else {
        goto abort(alarm: 0o4004);
    }
}

state climb (rate: int) requires { climbing(rate: rate) } {
    goto climb(rate: rate - 1) else {
        goto restart(alarm: 0o4005);
    }
}
