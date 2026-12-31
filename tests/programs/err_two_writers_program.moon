// A module-level `var` has one writer in each program: A and B, both in P1, store to it, though
// C, in P2 only, may too.
// expect-error: error[E0905]: `count` is stored to by both `A` and `B`, which `P1` lists

var count: int = 0;

job A (priority: 5) {
    state start () {
        count = 1;
        done;
    }
}

job B (priority: 6) {
    state start () {
        count = 2;
        done;
    }
}

job C (priority: 7) {
    state start () {
        count = 3;
        done;
    }
}

program P1 (number: 1) { A, B }

program P2 (number: 2) { C }

state main () {
    goto $program::select(next: P1);
}
