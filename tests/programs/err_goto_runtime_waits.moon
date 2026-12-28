// `abort` and `restart` happen at once: a `goto` to either can't wait.
// expect-error: 5:31 error[E0815]: `goto abort` doesn't wait
// expect-error: 8:33 error[E0815]: `goto restart` doesn't wait
state main () {
    goto abort(alarm: 0o4001) after 1s;
}
state other () {
    goto restart(alarm: 0o4001) at $clock::now() + 1s;
}
