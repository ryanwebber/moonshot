// A state with exits hands its pending return on across waits: `poll` goes to `wait`, whose one
// arm comes back with `..` and no `then`, so `poll`'s return stays in `poll`, where the arm reads it.
// A restart while `wait` sleeps, in the arm's goto back to `poll`, or in `poll`'s exit, keeps it.
// expect: TESTW0 = 2
// expect: TESTW1 = 7
// restart-at: wait.entry, hit 2
// restart-at: poll.then.elapsed.entry, hit 1
// restart-at: poll.save, hit 2, after 3 cycles
// restart-at: poll.save, hit 3, after 7 cycles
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
    if n >= 2 {
        exit ready(count: n);
    }
    goto wait(for: 1cs) then goto poll(n: n + 1, ..);
}
