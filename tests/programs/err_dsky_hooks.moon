// A program that defines any of the DSKY job's hooks defines all four, each as the job calls it:
// this one leaves out `change_program`, gives `load` an `int`, and makes `verb` a state.
// expect-error: error[E0137]: the program defines some of the DSKY job's hooks, but not `change_program`
// expect-error: error[E0137]: `load` isn't as the DSKY job calls it
// expect-error: error[E0137]: `verb` isn't as the DSKY job calls it
sub noun(number: $dsky::NounNumber) -> bool {
    return $dsky::standard(number: number);
}

sub load(number: int) -> bool {
    return false;
}

state verb (number: $dsky::VerbNumber) {
    done;
}

state main () {
    goto $tests::pass;
}
