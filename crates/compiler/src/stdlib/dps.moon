// The descent engine, an output (semantics 13): `ENGINEON` and `ENGINOFF` set its discretes and
// their latch, `ENGONFLG`, together, and every restart re-issues the latch (docs/runtime.md 4). Each
// writes an absolute value, so a call is repeatable: an abort program may make the engine safe
// with `engine_off`. A program commands it from one root in each program (E0905), and only from a
// root some program lists (E0917). Both need `INHINT`, which a task's code can't give back, so a
// task can't command the engine yet.

sub engine_on() {
    @asm(effect: repeatable) INHINT;
    @asm(effect: repeatable) TC ENGINEON;
    @asm(effect: repeatable) RELINT;
}

sub engine_off() {
    @asm(effect: repeatable) INHINT;
    @asm(effect: repeatable) TC ENGINOFF;
    @asm(effect: repeatable) RELINT;
}
