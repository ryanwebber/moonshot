// A load `load` refuses lights OPR ERR, after the words are in: the flash is off.
// keys: V21N41E +00001E
// expect-dsky: VERB 21
// expect-dsky: NOUN 41
// expect-lights: OPRERR

sub noun(number: $dsky::NounNumber) -> bool {
    if number == 41 {
        $dsky::set(register: 1, value: Some(0));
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
    goto wait(for: 2s) then goto finish;
}

state finish () {
    goto $tests::pass;
}
