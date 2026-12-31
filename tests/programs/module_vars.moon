// A module-level `var` has one writer, and the other jobs see only what its saves commit. WRITER
// stores to `count` on each turn of its loop, reading it back, so it works on a copy of its own,
// and yields at the loop's head to READER, which wakes mid-loop and finds `count` as WRITER's last
// save left it. WRITER's next state starts from what its save committed. `counted` and `total`,
// a two-word `var` committed whole, have no copy: their stores wait for the save.
// expect: TESTW0 = 0
// expect: TESTW1 = 3000
// expect: TESTW2 = 1
// expect: TESTW3 = 3
// expect: TESTW4 = 8192

var count: int = 0;
var counted: bool = false;
var total: dp<B14> = 1.5;

job WRITER (priority: 5) {
    state start () {
        var i: int = 0;
        while i < 3000 bound 3000 {
            i = i + 1;
            count = i;
        }
        counted = true;
        total = total + 2.0;
        goto finish;
    }

    state finish () {
        $tests::set_raw(slot: 1, value: count);
        if counted {
            $tests::set_raw(slot: 2, value: 1);
        }
        $tests::set_raw(slot: 3, value: total);
        done;
    }
}

job READER (priority: 15) {
    state start () {
        goto wait(for: 0.02s) then goto look;
    }

    state look () {
        $tests::set_raw(slot: 0, value: count);
        if counted {
            $tests::set_raw(slot: 0, value: -1);
        }
        done;
    }
}

state main () {
    $core::start(WRITER);
    $core::start(READER);
    done;
}
