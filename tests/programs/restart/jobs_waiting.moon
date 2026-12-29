// Two jobs waiting at once, each on its own pending arm (proposal jobs-and-scheduler, 3.4): a
// restart while both sleep, while one wakes, or in either arm, arms each wait again from the
// deadline its goto saved, and each arm runs once. MAIN waits the longer and checks both.
// restart-at: wait.entry, hit 1, after 500 cycles    # both asleep
// restart-at: NAP::wait.entry, hit 1, after 200 cycles    # NAP's wait, MAIN's still to start
// restart-at: NAP.start.then.elapsed.entry, hit 1    # NAP's arm, MAIN asleep
// restart-at: main.then.elapsed.entry, hit 1    # MAIN's arm, NAP done
// expect: TESTW0 = 1
// expect: TESTW1 = 2

job NAP (priority: 10) {
    state start () {
        goto wait(for: 1cs) then goto rested;
    }

    state rested () {
        $tests::set_raw(slot: 0, value: 1);
        done;
    }
}

state main () {
    $core::start(NAP);
    goto wait(for: 2cs) then goto woke;
}

state woke () {
    $tests::set_raw(slot: 1, value: 2);
    done;
}
