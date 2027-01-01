// A state with a `requires`, entered by `goto … else`. The check runs on the arguments before
// the save, so a restart anywhere ends the same: one before the save runs the old state (here
// the arm after the wait) again, which checks again; one after it enters the new state with the
// saved arguments, which aren't checked again. Here the rate eases by 4 each step until it isn't
// a descent any more, and the `else` goes to `hold` instead.
// expect: TESTW0 = 32
// expect: TESTW1 = 2
// restart-at: descent.then.elapsed.body, hit 2    # the check has failed, `hold`'s save not started
// restart-at: descent.save, hit 2, after 6 cycles
// restart-at: hold.save, hit 1, after 6 cycles
// expect-timing: E1006
sub descending(rate: int) -> bool {
    return rate < 0;
}

state main () {
    goto descent(alt: 40, rate: -6, steps: 0) else {
        done;
    }
}

state descent (alt: int, rate: int, steps: int) requires { descending(rate: rate) } {
    goto wait(for: 1cs) then {
        elapsed => {
            goto descent(alt: alt + rate, rate: rate + 4, steps: steps + 1) else {
                goto hold(alt: alt + rate, steps: steps + 1);
            }
        },
    }
}

state hold (alt: int, steps: int) {
    $tests::set_raw(slot: 0, value: alt);
    $tests::set_raw(slot: 1, value: steps);
    done;
}
