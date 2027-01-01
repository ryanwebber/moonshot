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

// The trim gimbal (GTS), which tilts the engine to put its thrust through the centre of gravity as
// it moves. Channel 12 bits 9 and 10 drive it + and − in pitch, 11 and 12 in roll, at 0.2 deg/s
// each while set, to its 6 deg stops (docs/nassp.md 2): Luminary's WRCHN12 writes them, masked by
// BGIM, 07400 (TRIM_GIMBAL_CONTROL_SYSTEM.agc). A + pitch drive turns the LM + about body Y (Q),
// a + roll one + about Z (R). `trim` sets both axes' drive and keeps channel 12's other bits. An
// output with one writer a program (E0905), repeatable, and, like the jets, no INHINT, so a task
// may drive it. A restart stops the drive (GOJAM clears channel 12) until the next call.

enum Drive { Minus, Hold, Plus }

sub trim(pitch: Drive, roll: Drive) {
    var bits: int = 0;
    match pitch {
        Drive::Plus => { bits = 0o400; }
        Drive::Minus => { bits = 0o1000; }
        Drive::Hold => {}
    }
    match roll {
        Drive::Plus => { bits = bits + 0o2000; }
        Drive::Minus => { bits = bits + 0o4000; }
        Drive::Hold => {}
    }
    // What SETTRIM keeps of channel 12: every bit but BGIM's and the new ones, ~(07400 & ~bits),
    // which in ones' complement is -(07400 - bits).
    let keep: int = bits - 0o7400;
    @asm(effect: repeatable) CA (keep);
    @asm(effect: repeatable) LXCH (bits);
    @asm(effect: repeatable) TC SETTRIM;
}
