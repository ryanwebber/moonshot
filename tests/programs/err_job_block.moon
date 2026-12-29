// A job's block holds its own states and subs and nothing else, and they don't take a name the
// module already has: a name in a state of the job means the job's item first, so a clash would
// hide the module's.
// expect-error: error[E0901]: `K` is a `const` in the block of `ROD`
// expect-error: error[E0901]: `main` in the block of `ROD` takes a name its module has already
job ROD(priority: 12) {
    const K: int = 1;

    state start () {
        goto main;
    }

    state main () {
        done;
    }
}

state main () {
    done;
}
