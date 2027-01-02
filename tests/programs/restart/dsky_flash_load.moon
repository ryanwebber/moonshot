// A restart during a flashed load (V21 N40) reruns the flash, which asks for R1 again; a restart
// in the middle of the crew's keys leaves digits with no sign, which R1 refuses (OPR ERR), so only
// a whole +00005 answers it. The keys answer twice, for a restart that loses the first.
// keys: +00005E +00005E
// key-gap: 6cs
// sweep-allowance: 6.5x # a GOJAM before the first ENTR needs the second 7 keys, past the key
// bucket's burst of 8, so each waits 1.08 s on the bucket (a restart keeps its debt): half the runs
// go to cycle 560k, the undisturbed run to 42k. The full sweep spends 1.2e10 cycles, 6x the budget.
// expect: TESTW0 = 3
// expect: TESTW1 = 1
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
    return false;
}

sub verb(number: $dsky::VerbNumber) -> bool {
    return false;
}

state change_program (number: $dsky::ProgramNumber) {
    $dsky::oper_err();
    done;
}

state main () {
    goto $dsky::flash(verb: 21, noun: 40) then {
        proceeded => { $tests::set_raw(slot: 0, value: 1); done; },
        terminated => { $tests::set_raw(slot: 0, value: 2); done; },
        entered(r1, r2, r3) => {
            $tests::set_raw(slot: 0, value: 3);
            match r1 {
                Some(v) => { if v == 5 { $tests::set_raw(slot: 1, value: 1); } }
                None => {}
            }
            done;
        },
    }
}
