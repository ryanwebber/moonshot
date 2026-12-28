// `goto … then` across restarts. A restart in the target runs it again with the same pending
// return; one in the exit's save redoes the save of the exit values into the arm, from the target's
// parameters, untouched; one in an arm runs the arm again with the same values, and the caller's,
// which it reads in place. The nested `then`'s arm reads the outer arm's `let` in place too.
// expect: TESTW0 = 12
// expect: TESTW1 = 5
// expect: TESTW2 = 3
// restart-at: await_lock.entry, hit 1
// restart-at: await_lock.body, hit 2
// restart-at: main.then.locked.save, hit 1
// restart-at: main.then.locked.save, hit 1, after 3 cycles
// restart-at: main.then.locked.save, hit 1, after 6 cycles
// restart-at: main.then.locked.entry, hit 1
// restart-at: main.then.locked.body, hit 1
// restart-at: main.then.locked.then.settled.save, hit 1, after 4 cycles
// restart-at: main.then.locked.then.settled.body, hit 1
state main () {
    let base: int = 2;
    goto await_lock(tries: 0) then {
        locked(alt, tries) => {
            let total = alt + base;
            goto settle(n: 1) then {
                settled => {
                    $tests::set_raw(slot: 0, value: total);
                    $tests::set_raw(slot: 1, value: base + tries);
                    goto finish(k: tries);
                },
            }
        },
        timed_out => {
            goto abort(alarm: 0o4001);
        },
    }
}

state await_lock (tries: int) exits { locked(alt: int, tries: int), timed_out, } {
    if tries >= 3 {
        exit locked(alt: 10, tries: tries);
    }
    if tries > 5 {
        exit timed_out;
    }
    goto await_lock(tries: tries + 1);
}

state settle (n: int) exits { settled, } {
    exit settled;
}

state finish (k: int) {
    $tests::set_raw(slot: 2, value: k);
    done;
}
