// A literal without a unit is a plain number, and a plain number isn't a length.
// expect-error: 4:8 error[E0118]: can't compare `m` with a plain number
sub high(h: dp<B24, m>) -> bool {
    if h > 100.0 {
        return true;
    }
    return false;
}

state main () [] {
    done;
}
