// A state whose own code neither reads nor stores a module-level `var` doesn't load its writer's
// working copy at its entry or commit it at its saves: the copy holds what the last save
// committed. BUMP stores to `count` and its save commits it; PASS doesn't touch it, and waits;
// CHECK reads what BUMP committed. A restart in PASS or in its wait must find the copy as BUMP
// left it, and one in BUMP before its save drops the store.
// restart-at: COUNTER.bump.body, hit 2    # stored, not yet saved
// restart-at: COUNTER.pass.entry, hit 2, after 2 cycles    # in the state that skips the copy
// restart-at: COUNTER.pass.save, hit 2, after 4 cycles    # its save, which commits nothing
// restart-at: COUNTER.check.entry, hit 2, after 6 cycles    # the copy loaded
// expect: TESTW0 = 6

type Step = int in 1 .. 3;

var count: int = 0;

job COUNTER (priority: 10) {
    state start () {
        goto bump(n: 1);
    }

    state bump (n: Step) {
        count = count + n as int;
        goto pass(n: n);
    }

    state pass (n: Step) {
        goto wait(for: 1cs) then goto check(n: n);
    }

    state check (n: Step) {
        if n < 3 {
            goto bump(n: (n + 1) as Step);
        }
        $tests::set_raw(slot: 0, value: count);
        done;
    }
}

state main () {
    $core::start(COUNTER);
    done;
}
