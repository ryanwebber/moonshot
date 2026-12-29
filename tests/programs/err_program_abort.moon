// A program's `abort` names another program of its module.
// expect-error: error[E0913]: `P1` aborts into itself
// expect-error: error[E0913]: a program's `abort` must name a program of its module
job A(priority: 10) {
    state start () {
        done;
    }
}

job SAFING(priority: 30) {
    state start () {
        done;
    }
}

const B: int = 1;

program P1(number: 1, abort: P1) {}

program P2(number: 2, abort: B) {}

program P3(number: 3) { A }

program SAFE(number: 70) { SAFING }

state main () {
    goto $program::select(next: P3);
}
