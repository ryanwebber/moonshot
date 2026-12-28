// `abort`, `restart`, `wait` and `wait_until` are the runtime's states, and every program can
// `goto` them, so a program can't define a state or a sub by any of those names.
// expect-error: 10:7 error[E0101]: `abort` is defined more than once
// expect-error: 14:5 error[E0101]: `restart` is defined more than once
// expect-error: 16:7 error[E0101]: `wait` is defined more than once
// expect-error: 20:5 error[E0101]: `wait_until` is defined more than once
state main () {
    goto abort(alarm: 0o4001);
}
state abort () {
    done;
}

sub restart() {}

state wait (n: time) {
    done;
}

sub wait_until() {}
