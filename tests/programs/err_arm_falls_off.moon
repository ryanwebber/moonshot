// An arm is a state of its own, so every path through it leaves: a `goto`, `done`, or `goto
// abort(…)` or `goto restart(…)`. There's nothing after it to fall into.
// expect-error: error[E0423]: arm `main.then.elapsed` can reach its end without leaving
state main () {
    goto hold(n: 1) then {
        elapsed(k) => {
            if k > 0 {
                done;
            }
        }
    }
}

state hold (n: int) exits { elapsed(k: int), } {
    exit elapsed(k: n);
}
