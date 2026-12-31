// Each task is a writer of its own, as each job is: a `var` a task stores to is that task's, and
// a job or another task only reads it.
// expect-error: error[E0905]: `count` is stored to by both `MAIN` and `TICK`, a job and a task
var count: int = 0;

task TICK(every: 10cs) {
    sub run() {
        count = 1;
    }
}

state main () {
    count = 2;
    $core::arm(TICK, at: $clock::now());
    done;
}
