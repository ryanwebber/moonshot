// A job's header names its fields, each once: `priority`, which it must have, and `on_error`, a
// constant `OnError`.
// expect-error: error[E0201]: a job has no field `colour`
// expect-error: error[E0202]: `priority` is given twice
// expect-error: error[E0203]: `NOPRI` has no `priority`
// expect-error: error[E0125]: a job's `on_error` must be a variant of `OnError`
job COLOUR(priority: 3, colour: 2) {
    state start () { done; }
}

job TWICE(priority: 3, priority: 4) {
    state start () { done; }
}

job NOPRI(on_error: OnError::Abort) {
    state start () { done; }
}

job ERR(priority: 2, on_error: 1) {
    state start () { done; }
}

state main () {
    done;
}
