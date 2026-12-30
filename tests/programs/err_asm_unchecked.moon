// expect-error: error[E0307]: the overlay can't be checked through the code this `@asm` is in
// `SAVE` takes the routine to save in A, from a `CAF` of its CADR: with none before it, the
// overlay verifier can't tell what the save runs.
state main () {
    @asm(effect: repeatable) TC SAVE;
    $tests::exit_with(value: 1);
    done;
}
