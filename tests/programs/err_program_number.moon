// A program declares its number: PROG shows the selected one's.
// expect-error: error[E0911]: `P1` has no `number`
job A(priority: 10) {
    state start () {
        done;
    }
}

program P1() { A }

program P2(number: 2) { A }

program P3(number: 3) {}

state main () {
    goto $program::select(next: P2);
}
