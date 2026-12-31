// A root in no program runs in every one: MAIN and P1's A can't both store to `count`.
// expect-error: error[E0905]: `count` is stored to by both `MAIN` and `A`, and `MAIN` is in no program, so runs in every one

var count: int = 0;

job A (priority: 5) {
    state start () {
        count = 1;
        done;
    }
}

program P1 (number: 1) { A }

state main () {
    count = 2;
    goto $program::select(next: P1);
}
