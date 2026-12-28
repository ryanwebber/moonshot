// expect-error: error[E0812]: this `else` can reach its end without leaving the state
// An `else` runs instead of the `goto`, so every path through it must leave the state.
// `alarm` records an alarm and goes on, so it isn't enough.
state main () {
    goto descent(rate: 3) else {
        alarm(1405);
    }
}

state descent (rate: int) requires { rate < 0 } {
    done;
}
