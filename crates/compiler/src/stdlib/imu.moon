// The IMU's gimbal angles (docs/proposals/hardware.md). The CDUs count two's complement, 2^15 a
// revolution; `cdus` reads the three under INHINT and turns them into ones' complement, so each is
// in -0.5 rev .. +0.5 rev. Two values read 1 LSB out: -0.5 rev reads as +0.5 rev less 1 LSB, and
// -1 LSB as 0, since the ones' complement -0 it reads as isn't less than 0.

type Angle = sp<B-1, rev>;
type Cdus = { x: Angle, y: Angle, z: Angle };

const LSB: Angle = 0.000030517578125rev;   // 2^-15 rev

sub ones(raw: Angle) -> Angle {
    if raw < 0.0rev {
        return wrap(raw - LSB);
    }
    return raw;
}

// Three CDU words as read, two's complement, as `Cdus`: for a reading the runtime kept ($lr).
sub from_counts(x: Angle, y: Angle, z: Angle) -> Cdus {
    return Cdus { x: ones(raw: x), y: ones(raw: y), z: ones(raw: z) };
}

sub cdus() -> Cdus {
    var x: Angle = 0.0rev;
    var y: Angle = 0.0rev;
    var z: Angle = 0.0rev;
    @asm(effect: repeatable) INHINT;
    @asm(effect: repeatable) CA CDUX;
    @asm(effect: repeatable) TS (x);
    @asm(effect: repeatable) CA CDUY;
    @asm(effect: repeatable) TS (y);
    @asm(effect: repeatable) CA CDUZ;
    @asm(effect: repeatable) TS (z);
    @asm(effect: repeatable) RELINT;
    return from_counts(x: x, y: y, z: z);
}

// `cdus` for a task (Luminary's DAP reads CDUX/Y/Z the same way): a task runs with interrupts
// off, so the three reads already belong together, and it can't give them back (E0909).
sub task_cdus() -> Cdus {
    var x: Angle = 0.0rev;
    var y: Angle = 0.0rev;
    var z: Angle = 0.0rev;
    @asm(effect: repeatable) CA CDUX;
    @asm(effect: repeatable) TS (x);
    @asm(effect: repeatable) CA CDUY;
    @asm(effect: repeatable) TS (y);
    @asm(effect: repeatable) CA CDUZ;
    @asm(effect: repeatable) TS (z);
    return Cdus { x: ones(raw: x), y: ones(raw: y), z: ones(raw: z) };
}
