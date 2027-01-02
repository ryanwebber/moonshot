// The PIPAs, the accelerometers (docs/proposals/hardware.md): PIPAX, PIPAY and PIPAZ count the
// velocity's pulses, ±1 each. `read` reads the three and the mission clock together, under INHINT,
// as Luminary's RODCOMP does, and zeroes nothing, so a program differences two readings:
// `wrap(b.x - a.x)`. A counter at +16383 overflows to +0 on its next pulse (yaAGC's CounterPINC,
// as the AGC's PINC), so a difference across an overflow is 2^14 short: a program that reads
// often enough to see fewer than 8192 pulses between readings adds it back, as
// examples/servicer.moon's `counted` does.
//
// `past` is how far past `at`'s tick the counters were read, in 32nds of a cs, from the scaler
// (channel 4, LOSCALAR, which counts at 3200 Hz: TIME1 steps when its low five bits reach 020). A
// job's read can land most of a cs after its tick, and at descent's speeds that is metres, so a
// navigator that differences two readings' times adds their `past`s.

type Reading = { x: int, y: int, z: int, at: time, past: sp<B0, cs> };

const TICK: sp<B0, cs> = 0.03125cs;     // LOSCALAR's count, 1/3200 s

sub read() -> Reading {
    var x: int = 0;
    var y: int = 0;
    var z: int = 0;
    var at: time = 0cs;
    var again: time = 0cs;
    var scaler: int = 0;
    var low: int = 0o37;
    @asm(effect: repeatable) INHINT;
    @asm(effect: repeatable) CA PIPAX;
    @asm(effect: repeatable) TS (x);
    @asm(effect: repeatable) CA PIPAY;
    @asm(effect: repeatable) TS (y);
    @asm(effect: repeatable) CA PIPAZ;
    @asm(effect: repeatable) TS (z);
    @asm(effect: repeatable) DCA TIME2;
    @asm(effect: repeatable) DXCH (at);
    @asm(effect: repeatable) TC READSCAL;
    @asm(effect: repeatable) MASK (low);
    @asm(effect: repeatable) XCH (scaler);
    @asm(effect: repeatable) DCA TIME2;
    @asm(effect: repeatable) DXCH (again);
    @asm(effect: repeatable) RELINT;
    // The clock stepped between its two reads, so the scaler may be from either side of the step.
    // The counters came before the step, by at most this sequence (about a scaler count): the
    // last 32nd of `at`'s cs.
    if again != at {
        return Reading { x: x, y: y, z: z, at: at, past: 0.96875cs };
    }
    var ticks: int = scaler - 16;
    if ticks < 0 {
        ticks = ticks + 32;
    }
    return Reading { x: x, y: y, z: z, at: at, past: (TICK * ticks) as sp<B0, cs> };
}
