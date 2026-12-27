sub exit_with (value: int) {
    // Repeatable: it stores an absolute value, and EXIT ends the run.
    @asm(effect: repeatable) CAE (value);
    @asm(effect: repeatable) XCH ASSRTVAL;
    @asm(effect: repeatable) TC EXIT;
}
