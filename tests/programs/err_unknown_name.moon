// expect-error: error[E0104]: unknown name `b`
state main () [] {
    let a: WORD = 1;
    $tests::exit_with(value: b);
}
