// Two roots, each through states of its own and a copy of a shared one. A restart mid-way
// through either resumes each job at its own last save: MAIN and COUNT each pass a count along
// their states' parameters, and each ends with its own total.
// restart-at: main_two.entry, hit 1
// restart-at: COUNT.two.entry, hit 1
// restart-at: COUNT::finish.entry, hit 1
// restart-at: finish.body, hit 1
// expect: TESTW0 = 3
// expect: TESTW1 = 12

job COUNT (priority: 10) {
    state start () {
        goto two(n: 10);
    }

    state two (n: int) {
        goto finish(n: n + 1, slot_one: true);
    }
}

state main () {
    $core::start(COUNT);
    goto main_two(n: 1);
}

state main_two (n: int) {
    goto finish(n: n + 1, slot_one: false);
}

state finish (n: int, slot_one: bool) {
    if slot_one {
        $tests::set_raw(slot: 1, value: n + 1);
    } else {
        $tests::set_raw(slot: 0, value: n + 1);
    }
    done;
}
