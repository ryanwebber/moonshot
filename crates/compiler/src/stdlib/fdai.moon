// The FDAI error needles (docs/nassp.md 2), driven as Luminary's NEEDLER drives them
// (DAPIDLER_PROGRAM.agc), through the CDU error counters. Channel 12 bit 6 enables the counters;
// CDUXCMD, CDUYCMD and CDUZCMD (050-052) hold counts that go out to them as 0174, 0175 and 0176
// while channel 14 bits 15, 14 and 13 are set, and each pulse moves its needle a step of
// 5 x 2^-14 rev, about 0.11 deg: NEEDLER's AK x 0.1, AK at 180 deg. Full deflection is about 5
// deg, 46 steps; a count is limited to 384 steps either way, as NEEDLER limits it. X shows the P
// error, Y the Q error and Z the R error (NASSP draws them as yaw, pitch and roll, the roll
// negated).
//
// The counters take the change from the last count, which the module keeps in its vars: so one
// job or task calls `show`, an output (semantics 13) with one writer a program (E0905). Call it
// every 100 ms or so, calls at least 50 ms apart as NEEDLER's: enabling the counters takes two
// calls, the first disabling them and zeroing the commands and the second enabling them, at least
// 60 ms later; the ones after drive them. A restart zeroes the needles (GOJAM clears channel 12),
// and the next call, finding bit 6 clear, starts again: so a `run` that a restart reruns shows
// nothing twice. No INHINT: each write is one instruction, so a job or a task may call it.

// What the needles show now, in steps, and where the sequence is: 0 to disable the counters, 1 to
// enable them, 2 to drive them. Each a word, as a task may keep them (E0919).
var step: int in 0 .. 2 = 0;
var shown_x: int = 0;
var shown_y: int = 0;
var shown_z: int = 0;

// Steps a revolution, 1 / (5 x 2^-14): a multiply, as NEEDLER's by 0.1, not a divide.
const PER_REV: sp<B12> = ~3276.8;

// `e` in steps, limited to 384 either way: at most 1638 before, half a revolution.
sub steps(e: $imu::Angle) -> int {
    let n: int = (e * PER_REV) as int;
    if n > 384 {
        return 384;
    }
    if n < -384 {
        return -384;
    }
    return n;
}

// Shows the errors `e`, P, Q and R, on the needles.
sub show(e: $att::Body) {
    if step == 1 {
        // SETTRIM's mask: every bit but bit 6, ~0o40, which in ones' complement is -0o40.
        let keep: int = -0o40;
        var bits: int = 0o40;
        @asm(effect: repeatable) CA (keep);
        @asm(effect: repeatable) LXCH (bits);
        @asm(effect: repeatable) TC NEEDSET;
        step = 2;
        return;
    }
    var on: int = 0;
    if step == 2 {
        @asm(effect: repeatable) TC NEEDBIT;
        @asm(effect: repeatable) TS (on);
    }
    if on == 0 {
        @asm(effect: repeatable) CA (on);
        @asm(effect: repeatable) TS CDUXCMD;
        @asm(effect: repeatable) TS CDUYCMD;
        @asm(effect: repeatable) TS CDUZCMD;
        // Bit 6 cleared: SETTRIM keeps the rest, and sets none (L, from `on`, +0).
        let keep: int = -0o40;
        @asm(effect: repeatable) CA (keep);
        @asm(effect: repeatable) LXCH (on);
        @asm(effect: repeatable) TC NEEDSET;
        step = 1;
        shown_x = 0;
        shown_y = 0;
        shown_z = 0;
        return;
    }
    let x = steps(e: e.p);
    let y = steps(e: e.q);
    let z = steps(e: e.r);
    let dx = wrap(x - shown_x);
    let dy = wrap(y - shown_y);
    let dz = wrap(z - shown_z);
    @asm(effect: repeatable) CA (dx);
    @asm(effect: repeatable) ADS CDUXCMD;
    @asm(effect: repeatable) CA (dy);
    @asm(effect: repeatable) ADS CDUYCMD;
    @asm(effect: repeatable) CA (dz);
    @asm(effect: repeatable) ADS CDUZCMD;
    @asm(effect: repeatable) TC NEEDGO;
    shown_x = x;
    shown_y = y;
    shown_z = z;
}
