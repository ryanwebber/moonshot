// A job gives way to a ready job of higher priority at the head of each loop and at each state's
// entry. LOW counts for longer than HIGH waits, so HIGH wakes mid-loop, LOW yields at the loop's
// head, and HIGH stops it there: LOW never gets past the loop. jobs_wait_their_turn.moon is the
// same program with HIGH below LOW.
// expect: TESTW0 = 0
// expect: TESTW1 = 1
job LOW (priority: 5) {
    state start () {
        var i: int = 0;
        while i < 3000 bound 3000 {
            i = i + 1;
        }
        $tests::set_raw(slot: 0, value: 1);
        done;
    }
}

job HIGH (priority: 15) {
    state start () {
        goto wait(for: 0.02s) then goto stop_low;
    }

    state stop_low () {
        $core::stop(LOW);
        $tests::set_raw(slot: 1, value: 1);
        done;
    }
}

state main () {
    $core::start(LOW);
    $core::start(HIGH);
    done;
}
