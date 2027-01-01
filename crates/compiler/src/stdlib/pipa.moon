// The PIPAs, the accelerometers (docs/proposals/hardware.md): PIPAX, PIPAY and PIPAZ count the
// velocity's pulses, ±1 each. `read` reads the three and the mission clock together, under INHINT,
// as Luminary's RODCOMP does, and zeroes nothing, so a program differences two readings:
// `wrap(b.x - a.x)`. A counter at +16383 overflows to +0 on its next pulse (yaAGC's CounterPINC,
// as the AGC's PINC), so a difference across an overflow is 2^14 short: a program that reads
// often enough to see fewer than 8192 pulses between readings adds it back, as
// examples/servicer.moon's `counted` does.

type Reading = { x: int, y: int, z: int, at: time };

sub read() -> Reading {
    var x: int = 0;
    var y: int = 0;
    var z: int = 0;
    var at: time = 0cs;
    @asm(effect: repeatable) INHINT;
    @asm(effect: repeatable) CA PIPAX;
    @asm(effect: repeatable) TS (x);
    @asm(effect: repeatable) CA PIPAY;
    @asm(effect: repeatable) TS (y);
    @asm(effect: repeatable) CA PIPAZ;
    @asm(effect: repeatable) TS (z);
    @asm(effect: repeatable) DCA TIME2;
    @asm(effect: repeatable) DXCH (at);
    @asm(effect: repeatable) RELINT;
    return Reading { x: x, y: y, z: z, at: at };
}
