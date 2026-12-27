// expect-error: error[E0301]: unknown instruction `MP`
state main () [] {
    @asm MP ASSRTVAL;
}
