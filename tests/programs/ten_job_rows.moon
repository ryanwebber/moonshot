// Ten job rows, MAIN and DSKY among them: every row runs. yaYUL reads a bare number in EQUALS
// as octal, so NJOBS must be written 10D, or rows 9 and 10 (J7 and J8) never run.
// expect: TESTW1 = 1
// expect: TESTW2 = 2
// expect: TESTW3 = 3
// expect: TESTW4 = 4
// expect: TESTW5 = 5
// expect: TESTW6 = 6
// expect: TESTW7 = 7
// expect: TESTW8 = 8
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

state main () {
    $core::start(J1);
    $core::start(J2);
    $core::start(J3);
    $core::start(J4);
    $core::start(J5);
    $core::start(J6);
    $core::start(J7);
    $core::start(J8);
    done;
}
