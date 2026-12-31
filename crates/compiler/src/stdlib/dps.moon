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

// The throttle (docs/proposals/hardware.md 2), up to FMAXPOS. It turns the newtons into pulses at
// Luminary's BITPERF, 0.0797959872 a newton, and the runtime sends the difference from the last
// command, staged so that a restart can't send it twice: a repeatable absolute command, like
// `engine_on`. Its own output, so one writer a program (E0905).
type Thrust = sp<B16, N> in 0.0N .. 43_400.0N;
const BITPERF: sp<B-3> = ~0.0797959872;

sub set_thrust(value: Thrust) {
    var pulses: int = saturate(((value * BITPERF) as sp<B12, N>) as int);
    @asm(effect: repeatable) CA (pulses);
    @asm(effect: repeatable) INHINT;
    @asm(effect: repeatable) TC SETTHRST;
    @asm(effect: repeatable) RELINT;
}
