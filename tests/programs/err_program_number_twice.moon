// Each program's number is its own: PROG shows the selected one's, and SELPROG keeps its row.
// expect-error: error[E0911]: `P3` and `P2` have the same number, 2
job A(priority: 10) {
    state start () {
        done;
    }
}

program P2(number: 2) { A }

program P3(number: 2) {}

state main () {
    goto $program::select(next: P2);
}
