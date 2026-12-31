# Proposal: hardware modules — PIPA, IMU CDUs, ROD switch, ATT HOLD, throttle

Status: **approved (31 Dec 2026)** by the toolchain coordinator's review (t:9f, m_a63dmeh8o3), step 9f. It adds
the stdlib API P66 needs (9a's gap 3) and settles semantics 13 and 18 for these five.

**Headline: five small stdlib calls, each a few `@asm` lines or one runtime routine.**

```moonshot
let r = $pipa::read();         // r.x, r.y, r.z: int (pulses), r.at: time — read together
let c = $imu::cdus();          // c.x, c.y, c.z: sp<B-1, rev>
let n = $lm::rod_clicks();     // int: the ROD switch's running total, +1 a click up
let hold = $lm::att_hold();    // bool: the mode control switch is in ATT HOLD
$dps::set_thrust(value: f);    // f: sp<B16, N> in 0.0N .. 43_400.0N
```

Sources: Luminary099 in Virtual AGC 0cfe36b. `LLGE` is LUNAR_LANDING_GUIDANCE_EQUATIONS.agc,
`T4` T4RUPT_PROGRAM.agc, `KEYRUPT` KEYRUPT,_UPRUPT.agc, `THROT` THROTTLE_CONTROL_ROUTINES.agc.

## 1. The calls

- **`$pipa::read() -> Reading`**, `Reading = { x: int, y: int, z: int, at: time }`. It reads
  PIPAX, PIPAY, PIPAZ and TIME2/TIME1 under INHINT, so the counts and the time belong together,
  as RODCOMP reads them (LLGE: `INHINT`, `DCA PIPAX`, `DCA PIPAZ`, `DCA TIME2`). It doesn't
  zero the counters, so it is repeatable: a program differences two readings
  (`wrap(b.x - a.x)`). Zeroing and bias are SERVICER's (READACCS), a later step.
  - The counters count pulses, ±1 each. A counter wraps from +16383 to +0 and from −16384 to
    −0, skipping one zero, so `wrap(b.x - a.x)` is one pulse out once per wrap: at 3.2 kpps
    that is once in 5 s at full thrust. Noted here, not corrected: a SERVICER pass is 2 s.
- **`$imu::cdus() -> Cdus`**, `Cdus = { x: Angle, y: Angle, z: Angle }`,
  `Angle = sp<B-1, rev>`. CDUX/Y/Z, read under INHINT. The CDUs count two's complement, 2^15 a
  revolution; the call turns them into ones' complement (a negative gains −1 LSB), so the
  angles are in −0.5 rev .. +0.5 rev and the one CDU value −0.5 rev reads as +0.5 rev − 1 LSB.
  Repeatable.
- **`$lm::rod_clicks() -> int`**: a running total, +1 for each click up (channel 16 bit 6),
  −1 for each click down (bit 7), as DESCBITS adds to RODCOUNT. The runtime's MARKRUPT handler
  counts; the total is never zeroed but by a fresh start, and wraps, so the call is repeatable
  and a program differences two readings. Luminary's RODCOMP zeroes RODCOUNT as it reads it
  (`XCH RODCOUNT`), which is `once`; a running total isn't. MARKRUPT with neither bit (a mark,
  a release) counts nothing; marks for the landing radar and the AOT are a later step.
- **`$lm::att_hold() -> bool`**: channel 31 bit 13 is clear. The bit is "not ATT HOLD" (inverted
  logic, as every channel 31 discrete), so AUTO reads `false`. Repeatable.
- **`$dps::set_thrust(value: Thrust)`**, `Thrust = sp<B16, N> in 0.0N .. 43_400.0N` (FMAXPOS,
  3,467 pulses). An output (semantics 13): one writer a program, and a `commit` isn't needed,
  because it's repeatable. It turns newtons into pulses (Luminary's 0.0797959872 a newton,
  `THROT`'s BITPERF) and sends the difference from the journal, the total it last commanded.
  The journal starts at 0 on a fresh start: the throttle where it was at power-up.

The types live in the stdlib modules. A program can't name them yet (a type name has no module:
semantics 18), so it keeps the fields it needs (`let r = $pipa::read(); r.x`). Qualified type
names (`$pipa::Reading`) are a separate, later change; nothing here needs them.

## 2. Throttle: restart-safe `set_thrust`

The hardware sends the `THRUST` counter's pulses and counts it down; a write replaces what was
unsent. So the command is `THRUST := THRUST + (new − journal)`, `journal := new`. A GOJAM between
those two writes would send the difference twice when the job reruns. The runtime's `SETTHRST`
(under INHINT) stages instead:

1. `THRW := THRUST + new − journal`, `THRJ := new`, then `THRPEND := 1`, one `TS`.
2. `THRUST := THRW`, `journal := THRJ`, `THRPEND := 0`.

Step 2 only assigns, so running it twice is running it once. RELATCH, which every restart path
ends in (and which sets THRUST DRIVE again), runs step 2 when `THRPEND` is set; a GOJAM in step
1 leaves nothing pending and the job's rerun starts over. GOJAM clears channel 14, so THRUST DRIVE
is off and nothing drains the counter until RELATCH. A rerun after step 2 sends `new − journal = 0`.
INHINT does not stop the drain (counter cycles come between instructions), so a pulse sent between step 1's read of `THRUST` and
step 2's end (`THRPEND := 0`) is sent twice, as with Luminary's `CA`/`AD`/`TS`. `SETTHRST` keeps that
stretch to 16 MCT, under one pulse period (about 26 MCT at 3.2 kpps): at most one pulse. The
words are runtime erasable, never overlaid, outside program erasable. A restart program sweeps
GOJAM over every cycle of `set_thrust` and checks the pulses sent exactly; its simulated world drains only while THRUST DRIVE is on.

## 3. Runtime, compiler and harness

- Runtime: a MARKRUPT handler (replacing the stub) that adds ±1 to `RODCOUNT`; `ATTHOLD`, which
  reads channel 31 (`@asm` has no channel ops); `SETTHRST`; their words in free runtime erasable
  (062-066). Each gets a `Symbol`, an `interface.moon` entry and a measured cost.
- Compiler: `Output::Thrust` for the one-writer rule; the PIPA, CDU, THRUST and RODCOUNT words as
  `@asm` operands (erasable symbols). No new language surface beyond the calls.
- Harness and yaAGC: `inject 16 V` raises MARKRUPT (KEYRUPT2), as the socket interface should
  and doesn't (patch 0020). A program header line `// input: 1.5s 16 00040` injects a channel at
  a time. A test's simulated world (a task, like p66's `PLANT`) writes PIPAX and the CDUs and
  drains `THRUST` with `@asm`, as the counters' hardware does.

## 4. Not in this step

PIPA zeroing and bias, gimbal-angle matrices (CDU*NBSM), the landing radar, the RCS jets, marks
other than the ROD switch, qualified type names.
