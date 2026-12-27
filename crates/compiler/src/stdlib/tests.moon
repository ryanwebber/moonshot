sub exit_with (value: int) {
    @asm CAE (value);
    @asm XCH ASSRTVAL;
    @asm TC EXIT;
}
