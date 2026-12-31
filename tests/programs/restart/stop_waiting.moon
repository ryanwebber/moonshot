// A stop of a job that's asleep (proposal jobs-and-scheduler, 3.4): the save that makes the stop
// disarms the job's wake, so its arm never runs, and a restart anywhere around that save keeps it
// so. MAIN waits past NAP's due time before it ends, so a wake that survived would show.
// restart-at: NAP::wait.entry, hit 1, after 300 cycles    # NAP asleep, before the stop
// restart-at: halt.body, hit 1    # the stop made, not yet saved
// restart-at: wait.save, hit 2    # the save that carries the stop
// restart-at: wait.save, hit 2, after 6 cycles
// restart-at: wait.entry, hit 2, after 300 cycles    # NAP stopped, MAIN asleep
// expect: TESTW0 = 0
// expect: TESTW1 = 2

job NAP (priority: 10) {
    state start () {
        goto wait(for: 4cs) then goto rested;
    }

    state rested () {
        $tests::set_raw(slot: 0, value: 1);
        done;
    }
}

state main () {
    $core::start(NAP);
    goto wait(for: 3cs) then goto halt;
}

state halt () {
    $core::stop(NAP);
    $tests::set_raw(slot: 1, value: 2);
    goto wait(for: 4cs) then goto finish;
}

state finish () {
    done;
}
