// expect-error: error[E0304]: @asm declares nothing called `writes`
// expect-error: error[E0304]: `pure` isn't an effect
// expect-error: error[E0304]: the effect is declared twice
state main () [] {
    var x: int = 1;
    @asm(writes: x) CA (x);
    @asm(effect: pure) CA (x);
    @asm(effect: once, effect: repeatable) CA (x);
    done;
}
