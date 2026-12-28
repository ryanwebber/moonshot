// A `goto` to a state with exits says what happens on each, in `then`; a `then` on a `goto` to a
// state with no exits would never run.
// expect-error: error[E0420]: `hold` has exits, so this `goto` must say what happens on each
// expect-error: error[E0420]: `idle` has no exits, so this `then` never runs
state main () {
    goto hold(n: 1);
}

state hold (n: int) exits { elapsed, } {
    exit elapsed;
}

state other () {
    goto idle() then goto main();
}

state idle () {
    done;
}
