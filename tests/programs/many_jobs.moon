// Fourteen jobs besides MAIN and DSKY: their tables take 120 words of fixed-fixed bank 03, and
// the report gives what's left. Each of J1 to J13 writes its slot; main stops J14, which sleeps
// in a loop, through JOBSTOP's stub.
// expect: TESTW0 = 14
// expect: TESTW1 = 1
// expect: TESTW2 = 2
// expect: TESTW3 = 3
// expect: TESTW4 = 4
// expect: TESTW5 = 5
// expect: TESTW6 = 6
// expect: TESTW7 = 7
// expect: TESTW8 = 8
// expect: TESTW9 = 9
// expect: TESTW10 = 10
// expect: TESTW11 = 11
// expect: TESTW12 = 12
// expect: TESTW13 = 13
job J1 (priority: 10) {
    state start () {
        $tests::set_raw(slot: 1, value: 1);
        done;
    }
}

job J2 (priority: 10) {
    state start () {
        $tests::set_raw(slot: 2, value: 2);
        done;
    }
}

job J3 (priority: 10) {
    state start () {
        $tests::set_raw(slot: 3, value: 3);
        done;
    }
}

job J4 (priority: 10) {
    state start () {
        $tests::set_raw(slot: 4, value: 4);
        done;
    }
}

job J5 (priority: 10) {
    state start () {
        $tests::set_raw(slot: 5, value: 5);
        done;
    }
}

job J6 (priority: 10) {
    state start () {
        $tests::set_raw(slot: 6, value: 6);
        done;
    }
}

job J7 (priority: 10) {
    state start () {
        $tests::set_raw(slot: 7, value: 7);
        done;
    }
}

job J8 (priority: 10) {
    state start () {
        $tests::set_raw(slot: 8, value: 8);
        done;
    }
}

job J9 (priority: 10) {
    state start () {
        $tests::set_raw(slot: 9, value: 9);
        done;
    }
}

job J10 (priority: 10) {
    state start () {
        $tests::set_raw(slot: 10, value: 10);
        done;
    }
}

job J11 (priority: 10) {
    state start () {
        $tests::set_raw(slot: 11, value: 11);
        done;
    }
}

job J12 (priority: 10) {
    state start () {
        $tests::set_raw(slot: 12, value: 12);
        done;
    }
}

job J13 (priority: 10) {
    state start () {
        $tests::set_raw(slot: 13, value: 13);
        done;
    }
}

job J14 (priority: 10) {
    state start () {
        goto wait(for: 10cs) then goto start;
    }
}

state main () {
    $core::start(J1);
    $core::start(J2);
    $core::start(J3);
    $core::start(J4);
    $core::start(J5);
    $core::start(J6);
    $core::start(J7);
    $core::start(J8);
    $core::start(J9);
    $core::start(J10);
    $core::start(J11);
    $core::start(J12);
    $core::start(J13);
    $core::start(J14);
    goto wait(for: 5cs) then goto finish;
}

state finish () {
    $core::stop(J14);
    $tests::set_raw(slot: 0, value: 14);
    done;
}
