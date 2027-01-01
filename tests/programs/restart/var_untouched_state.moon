// A store to a module-level `var` that nothing reads before the save waits for it: `count` has
// no working copy, and BUMP's save commits `count + n` from where the body left it. PASS doesn't
// touch `count`, and waits; CHECK reads what BUMP committed. A restart in BUMP before its save
// drops the store (without the wait, the StoreInPlace mutation test shows, it counts twice), and
// one in PASS or in its wait finds `count` as BUMP's save left it.
// restart-at: COUNTER.bump.body, hit 2    # stored, not yet saved
// restart-at: COUNTER.pass.entry, hit 2, after 2 cycles    # in the state that doesn't touch it
// restart-at: COUNTER.pass.save, hit 2, after 4 cycles    # its save, which commits no `var`
// restart-at: COUNTER.check.entry, hit 2, after 6 cycles    # reads what BUMP committed
// expect: TESTW0 = 6
// expect-timing: E1006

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
