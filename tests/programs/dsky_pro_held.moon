// PRO held counts once, when it goes down: the first flash proceeds on it, and the second,
// which comes while PRO is still held, waits for the next press.
// keys: PP
// key-gap: 50cs
// expect: TESTW0 = 1
// expect: TESTW1 = 1
// expect-lights: none

state main () {
    goto $dsky::flash(verb: 6, noun: 36) then {
        proceeded => { goto second(); },
        terminated => { goto $tests::fail(code: 2); },
        entered(r1, r2, r3) => { goto $tests::fail(code: 3); },
    }
}

// The second press is at 0.6 s; the first is at 0.1 s, held to 0.25 s.
state second () {
    goto $dsky::flash(verb: 6, noun: 36) then {
        proceeded => {
            $tests::set_raw(slot: 0, value: 1);
            if $clock::now() > 50cs {
                $tests::set_raw(slot: 1, value: 1);
            }
            goto $tests::pass;
        },
        terminated => { goto $tests::fail(code: 4); },
        entered(r1, r2, r3) => { goto $tests::fail(code: 5); },
    }
}
