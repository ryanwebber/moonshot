// A flash answered with V33 (proceed) exits proceeded.
// keys: V33E
// expect: TESTW0 = 1
// expect-lights: none

state main () {
    goto $dsky::flash(verb: 6, noun: 36) then {
        proceeded => { $tests::set_raw(slot: 0, value: 1); goto $tests::pass; },
        terminated => { $tests::set_raw(slot: 0, value: 2); goto $tests::pass; },
        entered(r1, r2, r3) => { $tests::set_raw(slot: 0, value: 3); goto $tests::pass; },
    }
}
