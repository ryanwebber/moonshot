// expect-error: error[E0204]: `nothing` doesn't return a value, but its result is used
state main () [] {
    $tests::exit_with(value: nothing());
}

sub nothing() {}
