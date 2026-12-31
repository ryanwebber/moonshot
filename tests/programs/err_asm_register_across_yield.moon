// expect-error: error[E0307]: the overlay can't be checked through the code this `@asm` is in
// A holds `x` across `CHANG1`, which gives the registers to the other jobs: a basic-code job's
// slot keeps none of them, so the `TS` stores whatever the last job left in A.
state main () {
    var x: int = 3;
    var y: int = 0;
    @asm(effect: repeatable) CA (x);
    @asm(effect: repeatable) TC CHANG1;
    @asm(effect: repeatable) TS (y);
    $tests::exit_with(value: y);
    done;
}
