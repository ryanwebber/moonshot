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
    @asm(effect: repeatable) TC ATTHOLD;
    @asm(effect: repeatable) TS (bits);
    return bits == 0;
}
