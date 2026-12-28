// `goto S(…) after d` and `goto S(…) at t` were how a `goto` waited. A wait is a state now, and
// the `goto` goes on from it: `goto wait(for: d) then goto S(…);`.
// expect-error: 8:21 error[E0816]: `goto … after` is gone: a wait is a state now
// expect-error: 9:21 error[E0816]: `goto … at` is gone: a wait is a state now
// expect-error: 13:31 error[E0816]: `goto … after` is gone: a wait is a state now
state main () {
    let start: time = $clock::now();
    goto next(n: 1) after 2s;
    goto next(n: 2) at start + 5s;
}

state next (n: int) {
    goto abort(alarm: 0o4001) after 1s;
}
