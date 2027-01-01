// A flash answered with PRO (channel 32 bit 14, which T4RUPT reads every 120 ms) exits
// proceeded, as V33 does.
// keys: P
// expect: TESTW0 = 1
// expect-lights: none

state main () {
    goto $dsky::flash(verb: 6, noun: 36) then {
        proceeded => { $tests::set_raw(slot: 0, value: 1); goto $tests::pass; },
        terminated => { $tests::set_raw(slot: 0, value: 2); goto $tests::pass; },
        entered(r1, r2, r3) => { $tests::set_raw(slot: 0, value: 3); goto $tests::pass; },
    }
}
