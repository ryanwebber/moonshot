// A program's noun: V06 N40 E shows the registers its `noun` sets: R1 in decimal, R2 in octal, R3
// blank.
// keys: V06N40E
// expect-dsky: VERB 06
// expect-dsky: NOUN 40
// expect-dsky: R1 -01234
// expect-dsky: R2 _00017
// expect-dsky: R3 blank
// expect-lights: none

sub noun(number: $dsky::NounNumber) -> bool {
    if number == 40 {
        $dsky::set(register: 1, value: Some(-1234));
        $dsky::set_octal(register: 2, value: 0o17);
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
    goto wait(for: 1s) then goto finish;
}

state finish () {
    goto $tests::pass;
}
