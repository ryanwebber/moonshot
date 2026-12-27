// ASSRTVAL is an erasable word, so TC can't jump to it.
// expect-error: error[E0302]: `TC` jumps to code, but `ASSRTVAL` is an erasable word
state main () [] {
    @asm TC ASSRTVAL;
}
