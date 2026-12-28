// expect-error: error[E0109]: `main` has a `requires`, but the program starts in it with no `goto`
state main () requires { true } {
    done;
}
