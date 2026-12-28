// A state's parameters are its memory between restarts, and change only by `goto`: its body can
// read them, but not assign them.
// expect-error: error[E0111]: `limit` can't be assigned: it's a parameter
state main () {
    goto count(limit: 3);
}

state count (limit: int) {
    if limit > 2 {
        limit = 2;
    }
    done;
}
