// What an arm reads in place keeps its words while the wait and everything it reaches run: `main`'s
// `mark` and `poll`'s pending return stay live across `poll`, which calls `spread` for its
// temporaries, and `spread`'s take neither.
// expect: TESTW0 = 2
// expect: TESTW1 = 7
// restart-at: wait.entry, hit 2
// restart-at: poll.entry, hit 3, after 10 cycles    # in `spread`
// restart-at: poll.save, hit 2, after 3 cycles
// restart-at: main.then.ready.save, hit 1, after 2 cycles
// expect-timing: E1006
state main () {
    let mark: int = 7;
    goto poll(n: 0) then {
        ready(count) => {
            $tests::set_raw(slot: 0, value: count);
            $tests::set_raw(slot: 1, value: mark);
            done;
        },
    }
}

state poll (n: int) exits { ready(count: int), } {
    let next: int = spread(n: n);
    if next > 2 {
        exit ready(count: n);
    }
    goto wait(for: 1cs) then goto poll(n: n + 1, ..);
}

// `n + 1`, by way of two temporaries.
sub spread(n: int) -> int {
    let a: int = n + n + n;
    let b: int = a - n - n;
    return b + 1;
}
