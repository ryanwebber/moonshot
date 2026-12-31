// An `exit` in an arm is an exit of its home, the state it's written in: `await_lock`'s arms
// exit `locked` and `timed_out` themselves, from inside the wait, nested arms too. The arm keeps
// `await_lock`'s pending return, as a `goto await_lock(…)` back from it does.
// expect: TESTW0 = 42
// expect: TESTW1 = 3
// expect: TESTW2 = 5
state main () {
    goto await_lock(tries: 0, limit: 9) then {
        locked(alt) => {
            $tests::set_raw(slot: 0, value: alt);
            goto await_lock(tries: 5, limit: 4) then {
                locked(alt) => { done; },
                timed_out(tries) => {
                    $tests::set_raw(slot: 2, value: tries);
                    done;
                },
            }
        },
        timed_out(tries) => { done; },
    }
}

state await_lock (tries: int, limit: int)
  exits {
    locked(alt: int),
    timed_out(tries: int),
  } {
    goto wait(for: 3cs) then {
        elapsed => {
            if tries >= limit {
                exit timed_out(tries: tries);
            }
            if tries < 3 {
                goto await_lock(tries: tries + 1, ..);
            }
            goto probe() then {
                seen => {
                    $tests::set_raw(slot: 1, value: tries);
                    exit locked(alt: 42);
                },
            }
        },
    }
}

state probe () exits { seen, } {
    exit seen;
}
