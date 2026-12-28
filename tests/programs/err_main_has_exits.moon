// The program starts in `main` with nothing to come back to, so `main` declares no exits.
// expect-error: error[E0109]: `main` has exits, but nothing goes to it to say what happens on them
state main () exits { over, } {
    exit over;
}
