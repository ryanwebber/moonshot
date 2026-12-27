// The largest single-precision value, 2^14 - 1.
// expect: ASSRTVAL = 16383
state main () [] {
    $tests::exit_with(value: 16383);
    done;
}
