// A variable is in erasable memory, so CAF (fixed memory) cannot read it.
// expect-error: error[E0302]: `CAF` reads fixed memory, but `a` is a variable in erasable memory
state main () [] {
    let a: WORD = 1;
    @asm CAF (a);
}
