// A `requires` is checked at every `goto` into its state, before anything is saved, and a
// module-level `var` can change under its writer before the state runs: a `requires` reads only
// its state's parameters.
// expect-error: error[E0810]: the `requires` of `direct` reads `limit`, a module-level `var`
// expect-error: error[E0810]: the `requires` of `through` calls `check`, which reads `limit`, a module-level `var`, through `over`
var limit: int = 10;

sub over (n: int) -> bool {
    return n > limit;
}

sub check (n: int) -> bool {
    return over(n: n);
}

state direct (n: int) requires { n < limit } {
    goto through(n: n);
}

state through (n: int) requires { check(n: n) } {
    done;
}

state main () {
    goto direct(n: 1);
}
