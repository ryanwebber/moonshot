// expect-error: error[E0101]: `f` is defined more than once
state main () [] {
    $tests::exit_with(value: 1);
}

sub f() {}
sub f() {}
