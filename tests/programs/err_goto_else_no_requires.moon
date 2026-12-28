// expect-error: error[E0813]: `hold` has no `requires`, so this `else` never runs
state main () {
    goto hold(alt: 5) else {
        done;
    }
}

state hold (alt: int) {
    done;
}
