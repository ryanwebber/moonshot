// An arm's `exit` takes its home's pending return: `poll`'s arm of `wait` exits `ready` itself,
// reading the return where `poll` keeps it, and the exit goes to `main`'s arm. A restart in the
// arm before the exit, as it exits, or as `main`'s arm is entered keeps it.
// expect: TESTW0 = 2
// expect: TESTW1 = 7
// restart-at: wait.entry, hit 2
// restart-at: poll.then.elapsed.body, hit 3
// restart-at: main.then.ready.save, hit 1, after 2 cycles
// restart-at: main.then.ready.entry, hit 1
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
    goto wait(for: 1cs) then {
        elapsed => {
            if n >= 2 {
                exit ready(count: n);
            }
            goto poll(n: n + 1, ..);
        },
    }
}
