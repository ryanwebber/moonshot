// A GOJAM between a committed action and its save, while another job is ready (proposal
// jobs-and-scheduler, 3.4): the restart runs HIGH's state again from its entry, repeating the
// action as semantics 6.4 accepts, and LOW, which hadn't run yet, still starts and counts from
// its own saves.
// restart-at: HIGH.start.body, hit 1    # after the action, LOW ready
// restart-at: HIGH.after.save, hit 1, after 4 cycles    # mid-save
// restart-at: LOW::tally.body, hit 2    # LOW counting, HIGH done
// expect: TESTW0 = 3
// expect: TESTW1 = 7

job LOW (priority: 5) {
    state start () {
        goto tally(n: 1);
    }
}

job HIGH (priority: 15) {
    state start () {
        commit pulse();
        goto after(k: 7);
    }

    state after (k: int) {
        $tests::set_raw(slot: 1, value: k);
        done;
    }
}

state tally (n: int) {
    if n < 3 {
        goto tally(n: n + 1);
    }
    $tests::set_raw(slot: 0, value: n);
    done;
}

state main () {
    $core::start(LOW);
    $core::start(HIGH);
    done;
}

sub pulse () once {
    var x: int = 0;
    commit {
        @asm CA (x);
        @asm TS (x);
    }
}
