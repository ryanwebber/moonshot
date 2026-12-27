// A program that never reaches EXIT must fail the run, not hang the test suite.
// expect-timeout: 0.2
state main () [] {
    @asm TC SYSMAIN;
    done;
}
