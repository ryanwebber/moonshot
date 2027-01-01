// The LM's switches (docs/proposals/hardware.md).

// The ROD switch: a running total, +1 for each click up and -1 for each click down, which the
// runtime's MARKRUPT counts. Only a fresh start zeroes it, and it wraps, so a program differences
// two readings: `wrap(now - then)`.
sub rod_clicks() -> int {
    var n: int = 0;
    @asm(effect: repeatable) CA RODCOUNT;
    @asm(effect: repeatable) TS (n);
    return n;
}

// The mode control switch is in ATT HOLD, not AUTO: channel 31 bit 13 is clear.
sub att_hold() -> bool {
    var bits: int = 0;
    var b13: int = 0o10000;
    @asm(effect: repeatable) TC READ31;
    @asm(effect: repeatable) MASK (b13);
    @asm(effect: repeatable) TS (bits);
    return bits == 0;
}

// Where the rotational hand controller is pushed, by axis: +1, -1, or 0 for none. Pitch turns about
// body Y (Q), yaw about X (P), roll about Z (R).
type Rhc = { pitch: int in -1 .. 1, yaw: int in -1 .. 1, roll: int in -1 .. 1 };

// The RHC is out of detent: channel 31 bit 15 is clear (docs/nassp.md 2). Luminary tests it
// before it reads the stick, and a DAP can as well, so the stick costs it only while it is moved.
sub rhc_out() -> bool {
    var bits: int = 0;
    @asm(effect: repeatable) TC READ31;
    @asm(effect: repeatable) TS (bits);
    @asm(effect: repeatable) CS (bits);    // complemented: bit 15 is the sign
    @asm(effect: repeatable) TS (bits);
    return bits < 0;
}

// The RHC's direction switches, channel 31 bits 1-6: +/- pitch, +/- yaw, +/- roll, each set while
// the stick is out of detent that way (docs/nassp.md 2), and 0 on an axis it isn't pushed along.
// The bits say only which way, not how far: Luminary's proportional rate command reads the RHC's
// counters instead (RHCP, RHCY and RHCR), which the runtime doesn't read.
sub rhc() -> Rhc {
    var bits: int = 0;
    var six: int = 0o77;
    @asm(effect: repeatable) TC READ31;
    @asm(effect: repeatable) TS (bits);
    @asm(effect: repeatable) CS (bits);    // complemented: a set bit is a switch made
    @asm(effect: repeatable) MASK (six);
    @asm(effect: repeatable) TS (bits);
    return Rhc { pitch: way(bits: bits, plus: 0o1, minus: 0o2), yaw: way(bits: bits, plus: 0o4, minus: 0o10), roll: way(bits: bits, plus: 0o20, minus: 0o40) };
}
// +1 if `plus` is set in `bits`, -1 if `minus` is, 0 for both or neither.
sub way(bits: int, plus: int, minus: int) -> int in -1 .. 1 {
    var p: int = 0;
    var m: int = 0;
    @asm(effect: repeatable) CA (bits);
    @asm(effect: repeatable) MASK (plus);
    @asm(effect: repeatable) TS (p);
    @asm(effect: repeatable) CA (bits);
    @asm(effect: repeatable) MASK (minus);
    @asm(effect: repeatable) TS (m);
    if p != 0 and m == 0 {
        return 1;
    }
    if m != 0 and p == 0 {
        return -1;
    }
    return 0;
}
