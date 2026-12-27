// expect-error: Argument 'value' does not produce a value: nothing()
state main () [] {
    $tests::exit_with(value: nothing());
}

sub nothing() {}
