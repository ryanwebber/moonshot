// An abort program lists none of the roots of the programs that abort into it: an abort ends the
// root that failed, and selecting the abort program would start it again.
// expect-error: error[E0913]: `P3` aborts into `SAFE`, which lists `A` as `P3` does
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

program P3(number: 3, abort: SAFE) { A }

program SAFE(number: 70) { A, SAFING }

state main () {
    goto $program::select(next: P3);
}
