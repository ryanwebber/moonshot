// A program's noun takes decimal words: one keyed in octal recycles the load with OPR ERR, and
// `load` never sees it.
// keys: V21N40E 1234E
// expect-dsky: VERB 21
// expect-dsky: NOUN 40
// expect-lights: FLASH OPRERR
// expect: TESTW0 = 0

sub noun(number: $dsky::NounNumber) -> bool {
    if number == 40 {
        $dsky::set(register: 1, value: Some(0));
        return true;
    }
    return $dsky::standard(number: number);
}

sub load(number: $dsky::NounNumber) -> bool {
    $tests::set_raw(slot: 0, value: 1);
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
    goto wait(for: 2s) then goto finish;
}

state finish () {
    goto $tests::pass;
}
