// A job's priority is an `int in 1..31`, higher first (jobs proposal, section 2): 0 and a
// negative priority are compile errors, as the scheduler never picks either.
// expect-error: error[E0208]: `0` is outside `int in 1..31`
// expect-error: error[E0208]: `-1` is outside `int in 1..31`
// expect-error: error[E0208]: `32` is outside `int in 1..31`
job IDLE(priority: 0) {
    state start () { done; }
}

job BELOW(priority: -1) {
    state start () { done; }
}

job ABOVE(priority: 32) {
    state start () { done; }
}

state main () {
    done;
}
