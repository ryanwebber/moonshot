// `abort` and `restart` are the runtime's states, and every program can `goto` them, so a program
// can't define a state or a sub by either name.
// expect-error: 8:7 error[E0101]: `abort` is defined more than once
// expect-error: 12:5 error[E0101]: `restart` is defined more than once
state main () {
    goto abort(alarm: 0o4001);
}
state abort () {
    done;
}

sub restart() {}
