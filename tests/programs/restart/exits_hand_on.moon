// A state with exits hands its pending return on across waits: `poll` goes to `pause`, whose one
// arm comes back with `..` and no `then`, so `poll`'s return rides in `pause`'s area and back.
// A restart while `pause` waits, in the arm's goto back to `poll`, or in `poll`'s exit, keeps it.
// expect: TESTW0 = 3
// expect: TESTW1 = 7
// restart-at: pause.entry, hit 2
// restart-at: poll.then.done_waiting.entry, hit 1
// restart-at: poll.save, hit 2, after 3 cycles
// restart-at: poll.save, hit 3, after 7 cycles
// restart-at: main.then.ready.save, hit 1, after 2 cycles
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
    if n >= 3 {
        exit ready(count: n);
    }
    goto pause() after 2cs then goto poll(n: n + 1, ..);
}

state pause () exits { done_waiting, } {
    exit done_waiting;
}
