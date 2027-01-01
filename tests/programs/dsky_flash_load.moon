// A flash of a load verb (V24 N40) answered with two registers exits entered, with what the
// crew keyed in R1 and R2 and None for R3, which V24 doesn't ask for. The load hook isn't called:
// the answer is the flash's.
// keys: +12345E -00042E
// expect: TESTW0 = 3
// expect: TESTW1 = 1
// expect: TESTW2 = 1
// expect: TESTW3 = 1
// expect: TESTW4 = 0
// expect-lights: none

var loads: int = 0;

sub noun(number: $dsky::NounNumber) -> bool {
    if number == 40 {
        $dsky::set(register: 1, value: None);
        $dsky::set(register: 2, value: None);
        $dsky::set(register: 3, value: None);
        return true;
    }
    return $dsky::standard(number: number);
}

sub load(number: $dsky::NounNumber) -> bool {
    loads = loads + 1;
    return true;
}

sub verb(number: $dsky::VerbNumber) -> bool {
    return false;
}

state change_program (number: $dsky::ProgramNumber) {
    $dsky::oper_err();
    done;
}

state main () {
    goto $dsky::flash(verb: 24, noun: 40) then {
        proceeded => { $tests::set_raw(slot: 0, value: 1); goto $tests::pass; },
        terminated => { $tests::set_raw(slot: 0, value: 2); goto $tests::pass; },
        entered(r1, r2, r3) => {
            $tests::set_raw(slot: 0, value: 3);
            match r1 {
                Some(v) => { if v == 12345 { $tests::set_raw(slot: 1, value: 1); } }
                None => {}
            }
            match r2 {
                Some(v) => { if v == -42 { $tests::set_raw(slot: 2, value: 1); } }
                None => {}
            }
            match r3 {
                Some(v) => {}
                None => { $tests::set_raw(slot: 3, value: 1); }
            }
            $tests::set_raw(slot: 4, value: loads);
            goto $tests::pass;
        },
    }
}
