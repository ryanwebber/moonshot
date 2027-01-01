// V37 63 E: the program's `change_program` selects P63, whose job runs; PROG shows 63.
// keys: V37E63E
// max-time: 38s
// expect-dsky: PROG 63
// expect-lights: none
// expect: TESTW0 = 63

sub noun(number: $dsky::NounNumber) -> bool {
    return $dsky::standard(number: number);
}

sub load(number: $dsky::NounNumber) -> bool {
    return false;
}

sub verb(number: $dsky::VerbNumber) -> bool {
    return false;
}

state change_program (number: $dsky::ProgramNumber) {
    if number == 63 {
        goto $program::select(next: P63);
    }
    $dsky::oper_err();
    done;
}

job BRAKING (priority: 25) {
    state start () {
        $tests::set_raw(slot: 0, value: 63);
        done;
    }
}

program P63 (number: 63) { BRAKING }

state main () {
    goto wait(for: 33s) then goto finish;
}

state finish () {
    goto $tests::pass;
}
