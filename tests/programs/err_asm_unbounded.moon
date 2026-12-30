// expect-error: error[E0306]: WCET can't bound the code this `@asm` is in
// `SWRETURN` is where `SAVE` comes back to, never a call of its own: after it, the interface
// declares no way on, so the state's code has no end that WCET can find.
state main () {
    var t: int = 0;
    for i in 0..3 {
        @asm(effect: repeatable) TC SWRETURN;
        t = t + 1;
    }
    $tests::exit_with(value: t);
    done;
}
