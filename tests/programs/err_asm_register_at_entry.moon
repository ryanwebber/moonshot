// expect-error: error[E0307]: the overlay can't be checked through the code this `@asm` is in
// `SLEEPJOB` takes its due time in A and L, but nothing loads them: a state's entry comes from a
// dispatch or a restart, which leaves the registers holding whatever ran before.
state main () {
    @asm(effect: repeatable) TC SLEEPJOB;
    $tests::exit_with(value: 1);
    done;
}
