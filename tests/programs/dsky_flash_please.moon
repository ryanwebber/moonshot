// A flash of a please verb (V99, "please enable engine ignition") answered with ENTER exits
// entered, with no register keyed.
// keys: E
// expect: TESTW0 = 3
// expect: TESTW1 = 1
// expect-lights: none

state main () {
    goto $dsky::flash(verb: 99, noun: 40) then {
        proceeded => { $tests::set_raw(slot: 0, value: 1); goto $tests::pass; },
        terminated => { $tests::set_raw(slot: 0, value: 2); goto $tests::pass; },
        entered(r1, r2, r3) => {
            $tests::set_raw(slot: 0, value: 3);
            match r1 {
                Some(v) => {}
                None => { $tests::set_raw(slot: 1, value: 1); }
            }
            goto $tests::pass;
        },
    }
}
