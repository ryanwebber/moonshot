// A task's block holds its subs and nothing else: its `run` and what `run` calls. A state there
// would be a `goto` target in interrupt code, which can't save.
// expect-error: error[E0901]: `settle` is a state in the block of `TICK`
task TICK(every: 2cs) {
    sub run() {}

    state settle () {
        done;
    }
}

state main () {
    done;
}
