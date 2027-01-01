// Extended verbs are the program's `verb`: V59 is refused, OPR ERR; V58 sets `rod_step`, which
// V06 N40 E then shows.
// keys: V59E V58E V06N40E
// max-time: 30s
// expect-dsky: VERB 06
// expect-dsky: NOUN 40
// expect-dsky: R1 +00058
// expect-lights: OPRERR

var rod_step: int in 0 .. 99 = 0;

sub noun(number: $dsky::NounNumber) -> bool {
    if number == 40 {
        $dsky::set(register: 1, value: Some(rod_step));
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
    if number == 58 {
        rod_step = 58;
        return true;
    }
    return false;
}

state change_program (number: $dsky::ProgramNumber) {
    $dsky::oper_err();
    done;
}

state main () {
    goto wait(for: 25s) then goto finish;
}

state finish () {
    goto $tests::pass;
}
