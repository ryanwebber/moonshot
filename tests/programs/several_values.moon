// The harness can read any erasable symbol, not just ASSRTVAL.
// expect: ASSRTVAL = 42
// expect: KEY = 63
state main () [] {
    let p: WORD = 63;
    @asm CAE (p);
    @asm XCH KEY;
    $tests::exit_with(value: 42);
}
