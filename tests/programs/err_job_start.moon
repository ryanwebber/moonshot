// A job starts in its state `start`, with no parameters: the start is point 1 of its resume
// table, where a restart before its first save resumes it, with nothing to resume it with.
// expect-error: error[E0902]: `ROD` has no `start`
// expect-error: error[E0902]: `start` is a sub, but a job starts in a state
// expect-error: error[E0902]: `start` has parameters, but nothing gives them values
job ROD(priority: 12) {
    state go () {
        done;
    }
}

job SUB(priority: 12) {
    sub start () {}
}

job PARAMS(priority: 12) {
    state start (n: int) {
        done;
    }
}

state main () {
    done;
}
