// The harness itself: a program that only reports a value.
// expect: ASSRTVAL = 1234
state main () [] {
    $tests::exit_with(value: 1234);
    done;
}
