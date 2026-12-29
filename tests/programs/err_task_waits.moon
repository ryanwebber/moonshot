// A task has no states, so it can't wait, `goto` or be `done`: its `run` and what it calls are
// subs, which finish where they're called, and a task's end is its save. Waiting is a state's:
// `wait` and `wait_until` are states that a `goto` enters. (Nor does a task yield: the compiler
// puts yields only in jobs, and tasks can't pre-empt each other.)
// expect-error: error[E0804]: `run` is a sub, and only a state can `goto`
// expect-error: error[E0502]: `run` is a sub, and only a state can be `done`
// expect-error: error[E0804]: `settle` is a sub, and only a state can `goto`
task SLEEPY (every: 2cs) {
    sub run() {
        goto wait(for: 1cs) then goto main;
    }
}

task FINISHER (every: 2cs) {
    sub run() {
        done;
    }
}

task SETTLER (every: 2cs) {
    sub run() {
        settle();
    }

    sub settle() {
        goto wait_until(time: $clock::now() + 1cs) then goto main;
    }
}

state main () {
    done;
}
