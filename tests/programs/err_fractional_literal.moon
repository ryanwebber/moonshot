// expect-error: error[E0003]: `1.5`: only whole numbers are supported so far
state main () [] {
    $tests::exit_with(value: 1.5);
}
