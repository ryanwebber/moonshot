// jobs_preempt.moon with HIGH below LOW: HIGH wakes while LOW counts, but LOW outranks it, so
// LOW finishes first, and HIGH's stop then finds it already done.
// expect: TESTW0 = 1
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

job HIGH (priority: 3) {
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
