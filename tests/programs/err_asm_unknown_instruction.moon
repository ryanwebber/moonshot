// expect-error: error[E0301]: unknown instruction `WAND`
state main () [] {
    @asm WAND ASSRTVAL;
}
