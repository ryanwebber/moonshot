// V37 12 E: a number `change_program` has no program for lights OPR ERR, and P00 stays, its PROG blank as after the start.
// keys: V37E12E
// max-time: 38s
// expect-dsky: PROG __
// expect-lights: OPRERR
// expect: TESTW0 = 0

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
