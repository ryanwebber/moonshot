// The harness can read any erasable symbol, not just ASSRTVAL.
// expect: ASSRTVAL = 42
// expect: FAILREG = 63
state main () [] {
    let p: int = 63;
    @asm(effect: repeatable) CAE (p);
    @asm(effect: repeatable) XCH FAILREG;
    $tests::exit_with(value: 42);
    done;
}
