// A flash while another is up raises 01502 and aborts the program: ASKER's flash is up when
// main asks for its own. The answer a flash waits on is the crew's, so two can't share the DSKY.
// ASKER is in no program, so the abort leaves it asleep on its flash, which V33 then answers.
// keys: V33E
// expect: TESTW0 = 1
// expect: TESTW1 = 0
// expect: TESTW2 = 1
// expect-lamps: PROG
// expect-alarm: 01502

job ASKER (priority: 10) {
    state start () {
        $tests::set_raw(slot: 0, value: 1);
        goto $dsky::flash(verb: 6, noun: 36) then {
            proceeded => { $tests::set_raw(slot: 2, value: 1); done; },
            terminated => { done; },
            entered(r1, r2, r3) => { done; },
        }
    }
}

state main () {
    $core::start(ASKER);
    goto wait(for: 0.1s) then goto second;
}

state second () {
    goto $dsky::flash(verb: 6, noun: 36) then {
        proceeded => { $tests::set_raw(slot: 1, value: 1); done; },
        terminated => { $tests::set_raw(slot: 1, value: 1); done; },
        entered(r1, r2, r3) => { $tests::set_raw(slot: 1, value: 1); done; },
    }
}
