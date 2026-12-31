// V16 N40 E monitors a program's noun: each second `noun` runs again, and shows what `main` set
// after the monitor began.
// keys: V16N40E
// expect-dsky: VERB 16
// expect-dsky: NOUN 40
// expect-dsky: R1 +00500
// expect-dsky: R2 +00000
// expect-lights: none

var altitude: int = 0;

sub noun(number: $dsky::NounNumber) -> bool {
    if number == 40 {
        $dsky::set(register: 1, value: Some(altitude));
        $dsky::set(register: 2, value: Some(0));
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
    goto wait(for: 1s) then goto climb;
}

state climb () {
    altitude = 500;
    goto wait(for: 2s) then goto finish;
}

state finish () {
    goto $tests::pass;
}
