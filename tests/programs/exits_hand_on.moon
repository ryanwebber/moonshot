// A state with exits hands its own return on: `await_lock` waits in `wait` and comes back with
// `..` (its own values, taken at the goto) and no `then`, so the same return goes round. The
// short form `then goto report(x: x)` is the one arm of `tick`'s one exit.
// expect: TESTW0 = 42
// expect: TESTW1 = 3
// expect: TESTW2 = 9
state main() {
    goto await_lock(tries: 0, limit: 4) then {
        locked(alt) => {
            $tests::set_raw(slot: 0, value: alt);
            goto after_lock(x: 9);
        },
        timed_out => { done; },
    }
}

state after_lock(x: int) {
    goto tick(n: 0) then goto report(x: x);
}

state report(x: int) {
    $tests::set_raw(slot: 2, value: x);
    done;
}

state tick(n: int) exits { over, } {
    if n >= 2 {
        exit over;
    }
    goto tick(n: n + 1);
}

// Hands its own return on through `wait`.
state await_lock(tries: int, limit: int)
exits { locked(alt: int,), timed_out, } {
    if tries == 3 {
        $tests::set_raw(slot: 1, value: tries);
        exit locked(alt: 42);
    }
    if tries >= limit {
        exit timed_out;
    }
    goto wait(n: 1) then goto await_lock(tries: tries + 1, ..);
}

state wait(n: int) exits { elapsed, } {
    exit elapsed;
}
