// The DSKY of a program that defines none of `noun`, `load`, `verb` and `change_program`: the
// runtime's nouns, and OPR ERR for a load, an extended verb or V37.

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
    $dsky::oper_err();
    done;
}
