// A task runs in T3RUPT, and interrupts don't nest: an `@asm` in code a task reaches doesn't
// release them, even in a sub a job calls too.
// expect-error: error[E0909]: `RELINT` in code a task reaches
sub quiet() {
    @asm(effect: repeatable) INHINT;
    @asm(effect: repeatable) RELINT;
}

task TICK(every: 10cs) {
    sub run() {
        quiet();
    }
}

state main () {
    quiet();
    $core::arm(TICK, at: $clock::now());
    done;
}
