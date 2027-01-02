# Proposal: hardware modules — PIPA, IMU CDUs, ROD switch, ATT HOLD, throttle

Status: **approved (31 Dec 2026)** by the toolchain coordinator's review (t:9f, m_a63dmeh8o3), step 9f. It adds
the stdlib API P66 needs (9a's gap 3) and settles semantics 13 and 18 for these five. [pipa-past.md](pipa-past.md) (10e14) adds `Reading.past`.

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
- **`$imu::task_cdus() -> Cdus`**: the same read with no INHINT, for a task (the DAP), which runs
  with interrupts off already and can't `RELINT` (E0909). Luminary's DAP reads CDUX/Y/Z so. Repeatable.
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

PIPA zeroing and bias, marks other than the ROD switch, qualified type names. The RCS jets, the
landing radar and the gimbal-angle matrices (CDU*NBSM) are proposed in section 5.

## 5. Addendum (step 10c2): the jets, the landing radar and the attitude maths

Status: **accepted (1 Jan 2027, one review round)**, step 10c2, for gaps 1a and 3 of docs/nassp.md section 3. T5RUPT
for the DAP is not here: a task's `timer:` argument is already decided (jobs-and-scheduler 2.2, 10).

**Headline: two hardware modules and two maths subs, each naming its channel, bit and scale.**

```moonshot
$rcs::fire(yaw: $rcs::Torque::Plus, pitch: $rcs::Torque::None, roll: $rcs::Torque::Minus);
$rcs::off();

let asked = $lr::request(beam: $lr::Beam::Range);  // bool: false while a reading is in flight
goto wait(for: 12cs) then goto read();             // … and in state read:
match $lr::range() {                               // Option<$lr::Range>
    Some(r) => { … r.ft … }                        // r.ft: dp<B18, ft>, r.at: time, r.cdus, r.antenna
    None => {}                                     // not yet (request() still false), not good, or stale
}
let v = $lr::velocity();                           // Option<$lr::Velocity>: .beam, .fps: dp<B15, ft/s>

let m = $att::gimbal_to_body(cdus: c);              // $att::Gp: five sp<B0> elements, basic code
let e = $att::to_body(m: m, d: error);             // $att::Body { p, q, r: Angle }, d a CDU difference
let smnb = $att::smnb(cdus: c);                    // mat<dp<B1>>: stable member to navigation base
let v_sm = transpose(smnb) * v_nb;                  // Luminary's CDU*NBSM
```

Sources, besides docs/nassp.md section 2: Luminary099 in Virtual AGC 0cfe36b. `QR` is
Q,R-AXES_RCS_AUTOPILOT.agc, `PAX` P-AXIS_RCS_AUTOPILOT.agc, `P2x` P20-P25.agc, `T4`
T4RUPT_PROGRAM.agc, `PFS` POWERED_FLIGHT_SUBROUTINES.agc, `CC` CONTROLLED_CONSTANTS.agc, `SRV`
SERVICER.agc. NASSP's `src_lm/lm_lr.cpp`, `src_sys/apolloguidance.cpp` and its yaAGC `agc_engine.c`.

### 5.1 `$rcs`: the jets, by axis, with fixed selection

Channel 5 holds the up/down jets, which give pitch (Q, about body Y) and roll (R, about Z); channel 6
the forward/aft/left/right jets, which give yaw (P, about X). A set bit fires a jet (nassp.md 2):
ch5 bits 1-8 B4U, A4D, A3U, B3D, B2U, A2D, A1U, B1D; ch6 bits 1-8 B3A, B4F, A1F, A2A, B2L, A3R, A4R, B1L.

- **`$rcs::fire(yaw: Torque, pitch: Torque, roll: Torque)`**, `Torque = enum { Minus, None, Plus }`.
  One call writes both channels, whole words, so every jet it doesn't name is off.
  - Yaw, ch6: Plus `00125` (B3A, A1F, B2L, A4R), Minus `00252` (B4F, A2A, A3R, B1L): Luminary's
    four-jet P policies (PAX:1002-1003, JETSALL: −P, then +P).
  - Pitch and roll, ch5, through Luminary's U and V axes, in which a jet pair turns about one axis
    only: U = Q + R, V = R − Q (ROT-TOUV, QR:783-805, with its two coefficients taken as equal).
    The call fires +U if `sign(q + r) > 0`, −U if it is < 0, and the same for V with
    `sign(r − q)`. The pairs are Luminary's (QR:833-836, ALLJETS): +U `00204` (A3U, B1D),
    −U `00110` (B3D, A1U), +V `00041` (B4U, A2D), −V `00022` (A4D, B2U). So pitch alone is four jets
    (+Q: +U −V = `00226`; −Q: `00151`), roll alone four (+R: +U +V = `00245`; −R: `00132`), and
    pitch with roll two (+Q +R: +U alone).
  - The signs are Luminary's labels; which way the LM turns is checked in NASSP, not by our tests
    (their world is ours). [I until the first NASSP run]
- **`$rcs::off()`**: writes 0 to both.
- Lowering: the runtime's `SETJETS` (A = the ch5 word, L = the ch6 word) does `WRITE CHAN5` and
  `WRITE CHAN6` (`@asm` has no channel ops). The words are constants per (yaw, pitch, roll), a
  27-entry table or a few `if`s in the stdlib sub: the selection is policy, so it is stdlib, and
  `SETJETS` stays a raw two-word write. A rope test checks all 27 words against this section. No
  INHINT: nothing else writes the channels, so a task can call it too, which the DAP on T5 needs.
- **One writer** (semantics 13): `Output::Jets`, one context a program (E0905), the DAP task.
  Repeatable: the words are absolute.
- **What a restart does to jets that were on**: they go off. GOJAM clears channels 5 and 6 in both
  yaAGCs (upstream `agc_engine.c`:2210-2211, NASSP's the same), and the fresh start writes 0 to
  both (runtime/sched/restart.agc:522-524, Luminary's DOFSTART). Nothing re-fires them: there is no
  journal, because a jet left on across a restart is a torque no one is controlling. The DAP's
  next T5 cycle commands them again, so a restart costs at most one cycle (100 ms) with jets off.
  RELATCH doesn't touch ch5/6. A restart test checks both channels read 0 after a GOJAM at every
  cycle of `fire`.
- Not here: translation (ullage, the THC) and the T6 one-shot for firings shorter than a cycle
  (gap 1b); the isolation valves are section 7. NASSP samples ch5/6 once a frame (nassp.md 2), which a
  whole-cycle firing doesn't mind.

### 5.2 `$lr`: the landing radar

The radar is read by request: the program selects a beam and sets the activity bit, and about 90 ms
later RADARUPT puts the reading in RNRAD (NASSP: 9 TIME5 ticks with ch13 bit 4 set, then it clears
bit 4; nassp.md 2).

- **`$lr::request(beam: Beam) -> bool`**, `Beam = enum { VelX, VelY, VelZ, Range }`. Under INHINT
  the runtime's `LRREQ` clears ch13 bits 1-4 (`WAND`) and sets the beam's select code in bits 1-3
  and the activity bit 4 (`WOR`): VelX 4, VelY 5, VelZ 6, Range 7 (`OCT 14`-`17`, P2x:2735-2745,
  LRVELX-LRALT). It snapshots ch33 and counts the request. It returns false, and does nothing, while
  ch13 bit 4 is still set: one reading in flight. Other ch13 bits (T6 enable, the trap resets) are
  left alone. An output (`Output::Radar`, one writer a program); jobs only, since it needs INHINT,
  as `engine_on`. Repeatable.
- **RADARUPT**: the runtime's `RADAREAD` replaces the stub. It stores RNRAD, ch33, the select code
  (ch13 bits 1-3), TIME2/TIME1 and CDUX/Y/Z, and then, last, the request count it answers, so a
  GOJAM in the handler leaves the last reading complete or none. About 40 MCT; measured into the
  interface cost table with the others.
- **`$lr::range() -> Option<Range>`**, `Range = { ft: dp<B18, ft>, at: time, cdus: $imu::Cdus,
  antenna: Antenna }`, and **`$lr::velocity() -> Option<Velocity>`**, `Velocity = { beam: Beam,
  fps: dp<B15, ft/s>, at, cdus, antenna }`. Each is `Some` only when the last RADARUPT answered the
  last request, for a beam of its kind, and the reading is good:
  - **data good**: ch33 bit 5 (LR data good) for the range, bit 8 (LR velocity good) for a velocity,
    clear (inverted, nassp.md 2) both in the request's snapshot and at RADARUPT, as Luminary's
    DGCHECK checks before and after (P2x:3040-3052);
  - **range scale**: ch33 bit 9 (LR range low scale, inverted) the same at both; a change is a bad
    reading, as SCALCHNG makes it (P2x:2966);
  - **antenna**: ch33 bit 6 or bit 7 clear (position 1 or 2, inverted) at RADARUPT; neither is a
    bad reading, as LRPOSCHK's alarm 522 (P2x:2857-2866).
  - Scales: range = count × 1.079 ft at low scale (bit 9 clear), × 5.395 ft at high scale
    (HSCAL, CC:168; lm_lr.cpp:91-99). Velocity = (count − 12288) × −0.643966 ft/s for X, ×
    1.211975 for Y, × 0.866807 for Z (LVELBIAS and VXSCAL-VZSCAL, CC:150, 172-174; lm_lr.cpp:107-128),
    each along its antenna axis. The count is RNRAD's 15 bits. `dp<B18, ft>` holds 32767 × 5.395 ft;
    `dp<B15, ft/s>` holds ±12288 × 1.212 ft/s. Both are exact products of literal constants, with `~`.
  - Repeatable: it reads the words the handler wrote, and a second call gives the same answer.
- **`$lr::antenna() -> Option<Antenna>`**, `Antenna = enum { One, Two }`: ch33 bit 6 clear is One,
  bit 7 clear is Two, neither is `None` (moving). **`$lr::move_antenna(to: Antenna)`**: ch12 bit 13
  set commands position 2, clear position 1 (lm_lr.cpp:200). An output, and unlike the jets it is
  latched: GOJAM clears ch12 and STARTSB2's mask leaves bit 13 clear, which would swing the antenna
  back to position 1 at every restart. So the runtime journals it (`LRPOSJ`) and RELATCH writes it
  again, as it does the engine's discretes (runtime.md 4).
  `move_antenna` does `WOR`/`WAND` on ch12, whose other bits are the engine's, so it runs under
  INHINT and in jobs only, as `request` and `engine_on` do. It is its own output,
  `Output::LrAntenna` (one writer a program), apart from `Output::Radar`. Repeatable.
- **How a job waits for a reading**: it sleeps with the stdlib's `wait` and then reads.
  ```moonshot
  state measure () {
      if not $lr::request(beam: $lr::Beam::Range) { goto wait(for: 2cs) then goto measure(); }
      goto wait(for: 12cs) then goto read();   // RADARUPT comes 9 TIME5 ticks after the request
  }
  ```
  The wait is 12 cs, not 10: the clock counts whole cs, so a 10 cs wait can end before the 9th
  TIME5 tick (kb timing-tests-with-tasks). If `range()` is `None` and `request()` still returns
  false, the reading is not in yet: the job waits and reads again, in the same loop, with no new type.
  No new wait: a reading is a value in erasable, as a PIPA count is. Luminary's RADSTALL sleeps the
  job and RADARUPT wakes it (IMU_MODE_SWITCHING_ROUTINES.agc:809); that saves the 30 ms of slack
  but needs a wake from an interrupt, which the runtime doesn't have yet. It is a follow-up if a
  SERVICER pass needs the time. Averaging (Luminary takes 5 velocity samples, SRV:1482-1500) is the
  program's choice: it asks five times.
- **Restarts**: GOJAM clears ch13 (so the select and activity bits) and every pending interrupt,
  so a reading in flight is lost; the answer count then never matches, `range()` stays `None`, and
  the job's rerun asks again. Nothing is journalled.
- **Harness**: upstream yaAGC generates no RADARUPT (nassp.md 5, item 2). A patch ports NASSP's gate
  counter (its `agc_engine.c`, the 9-tick count and the RADARUPT request), and a header line
  `// radar: <select> <count>` (and `inject 46`) gives the test world the count the next RADARUPT
  for that select loads, so the same rope sees the same reading on yaAGC and in NASSP.
  `// radar:` is for fixed-value tests only. In a descent the count comes from 10c4's world: range
  from the altitude, velocity from the LM's state along each beam's axis. 10c7 builds the harness
  that way, with the patch as 0026.
- **Fixed in nassp.md 2** with this step: its select codes "1 LR velocity X, 3 Z, 5 Y, 7 range;
  2 RR rate, 4 RR range" were NASSP's `radarBits`, which counts ch13 bit 3 as 1 and bit 1 as 4
  (apolloguidance.cpp:820-823 and ioChannels.h's RangeUnitSelectC = 0). As ch13 bits 1-3 they are
  Luminary's: 4 X, 5 Y, 6 Z, 7 range, 1 RR range, 2 RR rate.

### 5.3 `$att`: the attitude maths

Two forms, because Luminary has two: the DAP's single-precision gimbal-to-body elements, in basic
code at interrupt level, and SERVICER's matrix, for the interpreter. Both are stdlib subs on the
CDUs (`$imu::Cdus`, `Angle = sp<B-1, rev>`), on `sin` and `cos` of an `sp` (vectors-and-maths 3.2
and 6: basic SPSIN/SPCOS, `sp<B0>`), which toolchain has not got yet: step 10c9 builds them first.

- **`$att::gimbal_to_body(cdus: Cdus) -> Gp`**, `Gp = { m11, m21, m31, m22, m32: sp<B0> }`:
  Luminary's GPMATRIX (T4:1318-1361), which T4RUPT runs 4 times a second. With x, y, z the outer,
  inner and middle gimbal angles (CDUX, CDUY, CDUZ):
  m11 = sin z, m21 = cos z cos x, m31 = −cos z sin x, m22 = sin x, m32 = cos x.
  Four SPSIN/SPCOS and two MPs, about 130 MCT, fine in a task.
- **`$att::to_body(m: Gp, d: Cdus) -> Body`**, `Body = { p, q, r: Angle }`, turns a CDU difference
  (an error, desired − current, or a change over a cycle) into body axes:
  p = d.x + m11·d.y, q = m21·d.y + m22·d.z, r = m31·d.y + m32·d.z, as DAPIDLER (DAPIDLER_PROGRAM.agc:
  280-320) and the P axis (PAX:189-240) do. Each sum saturates, as DAPIDLER's OVERSUB2 pins. The
  differences come from `wrap(a - b)` on the CDU angles.
- **`$att::smnb(cdus: Cdus) -> mat<dp<B1>>`**: the stable-member-to-navigation-base matrix,
  Luminary's XNB from FLESHPOT (PFS:327-420). Row i is body axis i in stable-member coordinates:
  row 0 = [cos y cos z, sin z, −sin y cos z],
  row 1 = [sin x sin y − cos x sin z cos y, cos x cos z, cos x sin z sin y + sin x cos y],
  row 2 = [sin x sin z cos y + cos x sin y, −sin x cos z, cos x cos y − sin x sin z sin y],
  that is Rx(x)·Rz(z)·Ry(y), the order of AX*SR*T (PFS:217-305). It is built element by element in
  basic code from the `sp` sines, as QUICTRIG gives SERVICER's LR path its sines (SRV:1235-1250):
  its bits are QUICTRIG's, not the interpreter's SINE. `smnb * v` is CDU*SMNB and
  `transpose(smnb) * v` CDU*NBSM, one `MXV` or `VXM`, interpretive, so in a job. A task can build
  the matrix but not multiply with it.
- Tests: each sub against the formulas at a grid of CDU angles (host-side, through the model), and
  `smnb` is a rotation: rows unit and perpendicular within the sp sines' error, and `smnb` at
  (0, 0, 0) the identity.

### 5.4 Pieces

1. `$rcs` and `SETJETS`, with the restart test. 1 piece.
2. `$att::gimbal_to_body`, `to_body`, `smnb`, once `sp` sin/cos land. 1-2 pieces.
3. The RADARUPT yaAGC patch (0026) and `// radar:`. 1 piece.
4. `$lr` and `RADAREAD`, `LRREQ`, `LRPOSJ` in RELATCH, a program test per good/bad case. 1-2 pieces.

Semantics 13's radar bullet ("returns the runtime's last sample") changes to the request and read of
5.2 when piece 4 lands.

## 6. Addendum (step 10e1): the trim gimbal

Status: **implemented with step 10e1, in review (speed rule 3)**, for gap 1b of docs/nassp.md
section 3.

```moonshot
$dps::trim(pitch: $dps::Drive::Plus, roll: $dps::Drive::Hold);   // drive + pitch, stop roll
```

- **`$dps::trim(pitch: Drive, roll: Drive)`**, `enum Drive { Minus, Hold, Plus }`: channel 12 bits
  9/10 drive the DPS gimbal + and − in pitch, 11/12 in roll, at 0.2 deg/s while set, to the 6 deg
  stops (nassp.md 2; Luminary's WRCHN12 under BGIM, 07400, TRIM_GIMBAL_CONTROL_SYSTEM.agc). A +
  pitch drive turns the LM + about body Y (Q), a + roll one + about Z (R). Each call sets both
  axes and keeps channel 12's other bits.
- **Runtime:** `SETTRIM` in hardware.agc, in fixed-fixed beside `SETJETS`: `WAND` then `WOR` on
  channel 12, each atomic, so any context calls it with interrupts on (11 mct). Six words of bank
  03, where the job and task tables are: the caller builds the mask, so it needs no constant. An
  output (`Output::Trim`) with one writer a program (E0905), repeatable: a restart clears channel
  12 (GOJAM), which stops the drive, and the next call sets it again.
- **Harness:** patch 0031 puts channel 12 in the world's answer; `harness::world` turns the gimbal
  at its rate to its stops and tilts the thrust about a pivot 1.49 m below the CoG, so an offset
  CoG (`// world: cog`) and a start angle (`gimbal P R deg`) torque the LM as they would.
  `// expect-world: trim-pitch LO .. HI deg, trim-roll LO .. HI deg` check the end angles.
- **Not here:** the trim law. Luminary's is in its DAP; ours is program code (examples/trim.moon),
  since the facility is the channel and the policy is the program's.

## 7. Addendum (step 10e8): the RHC and the isolation valves

Status: **implemented with step 10e8, in review (speed rule 3)**, for gap 1b of docs/nassp.md
section 3.

```moonshot
if $lm::rhc_out() {                      // channel 31 bit 15 clear: out of detent
    let s = $lm::rhc();                  // s.pitch, s.yaw, s.roll: int in -1 .. 1
}
let jets = $rcs::open();                 // the jets channel 32's valves leave
$rcs::fire_axes(jets: jets, p: $rcs::Torque::Plus, u: $rcs::Torque::None, v: $rcs::Torque::Minus);
```

- **`$lm::rhc_out() -> bool`**: channel 31 bit 15 (ACA out of detent) is clear. Luminary tests it
  before it reads the stick; a DAP can too, so the stick costs it only while it moves (39 MCT).
- **`$lm::rhc() -> Rhc`**, `Rhc = { pitch, yaw, roll: int in -1 .. 1 }`: channel 31 bits 1-6, the
  stick's direction switches (+/- pitch, yaw, roll), 0 on an axis with both or neither. Only the
  direction: Luminary's proportional command reads the RHC's counters (RHCP/Y/R through channel
  13 bits 8-9), which the runtime doesn't. Both through the runtime's `READ31`, channel 31
  as it is (6 MCT), which `$lm::att_hold` reads too (so `ATTHOLD` went: the two cost 6 words of
  bank 03, not 8), complemented in the stdlib, so bit 15 is the sign. Repeatable.
- **`$rcs::open() -> Jets`**, `Jets = { ch5, ch6: int }`: the jets the isolation valves leave, as
  channel 5 and 6 words (a set bit is a jet that may fire). Each of channel 32 bits 1-8 clear
  closes one channel 5 jet and one channel 6 jet, Luminary's 5FAILTAB and 6FAILTAB
  (RCS_FAILURE_MONITOR.agc): 1 A4D A4R, 2 A3U A3R, 3 B4U B4F, 4 B3D B3A, 5 B1D B1L, 6 A1U A1F,
  7 B2U B2L, 8 A2D A2A. Channel 5 loses each closed jet; channel 6 each yaw couple with a closed
  jet (+P B3A-A1F and B2L-A4R, -P B4F-A2A and A3R-B1L), so a yaw never pushes. Through the
  runtime's `READ32` (channel 32, 6 MCT), then about 300 MCT of
  stdlib: a program calls it as seldom as Luminary's RCSMON does (every 480 ms), not every DAP
  cycle. Repeatable.
- **`$rcs::fire_axes(jets: Jets, p: Torque, u: Torque, v: Torque)`**: fires about Luminary's P,
  U and V axes, the pairs of section 5.1, with only the jets in `jets`, and turns the rest off.
  A U or V pair with a closed jet fires its other jet alone (half the torque, and a push); P
  fires the couples left. It saves a DAP that works in U and V, as Luminary's does, `fire`'s
  pitch and roll conversion. Reselection against a closed jet is this mask, not Luminary's
  policy tables; which jet to lean on more is the program's.
- **Harness:** `harness::world` reads channel 32 from the script's inputs and fires only the
  jets the valves leave, counting each request of a closed jet;
  `// expect-world: isolated-requests LO .. HI` checks the count, and
  `turns P Q R deg/s within D deg/s from T s [to U s]` the body rate, as `holds` the attitude.
- **Not here:** the THC (translation), the RHC's counters, and alarms for an axis with no jets.
