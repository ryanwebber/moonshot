// An abort program's jobs outrank every job in no abort program, so making the outputs safe runs
// before anything that could use them.
// expect-error: error[E0915]: `SAFING`, in the abort program `SAFE`, doesn't outrank `WORK`
job WORK(priority: 25) {
    state start () {
        done;
    }
}

job SAFING(priority: 22) {
    state start () {
        done;
    }
}

program P1(number: 1, abort: SAFE) { WORK }

program SAFE(number: 70) { SAFING }

state main () {
    goto $program::select(next: P1);
}
