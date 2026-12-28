// expect-error: error[E0814]: a `requires` takes its conditions in braces
// expect-error: error[E0814]: `twice` has a second `requires`
// A state's `requires` is one braced list, `requires { a, b }`: a bare condition, or a second
// `requires`, is an error.
state main () {
    goto bare(n: 1);
}

state bare (n: int) requires n > 0 {
    goto twice(n: n);
}

state twice (n: int) requires { n > 0 } requires { n < 10 } {
    done;
}
