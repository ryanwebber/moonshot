# Luminary 099 notes

These notes check the facts about the Apollo 11 LM flight software that `semantics.md` relies on.
They come from reading the source only: nothing was built or run. The source is the virtualagc
release 20221005 (commit `0cfe36b`), directory `Luminary099/`, plus `yaAGC/` from the same tree.
File references are `File.agc:line` in `Luminary099/` unless they name a yaAGC file. A line marked
"about" is within a few lines. Where a fact is inferred rather than stated in the source, it says so.

## 1. PHASCHNG: encoding and interrupts

**Answer.** `TC PHASCHNG` is followed by one octal word, and sometimes by one or two more. There are
three types, picked by bits 13 and 12 of the first word. PHASCHNG starts with `INHINT` and always ends
with `RELINT`, so it re-enables interrupts even if the caller had them off.

Evidence: the comment block is at PHASE_TABLE_MAINTENANCE.agc:92-200.

- **Type A** (fixed phase): `TL0 00P PPP PPP GGG`.
  - G (bits 1-3) is the group, 1-7; only 1-6 exist.
  - P (bits 4-10) is the phase, 7 bits. Phase numbers are written in octal: the tables go 2.17
    and then 2.21.
  - T (bit 15) also stores TIME2/TIME1 into TBASEg. L (bit 14) also stores it into LONGBASE.
  - Phase 0 makes the group inactive. Phase 1 means "restart the last display". An even phase uses
    a double table entry (two jobs/tasks/longcalls); an odd phase other than 1 uses a single entry.
  - The comment's examples: `OCT 00003` makes group 3 inactive, `00012` is 2.1, `40064` is TBASE4
    plus 4.6, and `20135` is LONGBASE plus 5.13.
- **Type C** (variable restart, bit 12 = 1): `TL0 1AD XXX CJW GGG`.
  - W = Waitlist task, J = job, C = longcall.
  - If D is set, a priority or delta-t word follows (an indirect one is written as `-GENADR`).
  - If A is set, a 2CADR of the restart point follows. Otherwise the restart point is the word after
    the parameters, which is also where PHASCHNG returns.
  - The comment's example: `TC PHASCHNG / OCT 05023 / OCT 23000` restarts at the return point as a
    group-3 job at priority 23. A negative priority word means NOVAC; a positive one means FINDVAC.
  - The variable restart is kept in PHSNAMEn, PHSBBn and PHSPRDTn. There is one such slot per group.
- **Type B** (bit 13 = 1): `TL1 DAP PPP PPP GGG`. It sets a variable job and one fixed table entry
  at the same time. The comment's example is `OCT 10015`.
- **2PHSCHNG** (PHASE_TABLE_MAINTENANCE.agc:190-206) takes two words: the first is type A, and the
  second can be A, B or C.

How the code runs:

- `2PHSCHNG` starts with `INHINT` (line 206), and so does `PHASCHNG`, the "NORMAL PHASCHNG ENTRY
  POINT" (line 232). `PHSCHNGA` starts with INHINT too.
- The common exit is `BELOW4`: `CS TEMPP / NDX TEMPG / TS -PHASE1 -2 / CA Q / LXCH TEMPBBCN /
  RELINT / DTCB`. The RELINT does not depend on the caller's state. UPDATE_PROGRAM.agc:323 relies on
  this: "INHINT (BECAUSE PHASCHNG DID A RELINT)".
- It uses ITEMP1-6 and RUPTREG1-4 as temporaries, so it can't be called from an interrupt that is
  using those.
- The order of writes is: PHASEn first (for type C, PHSPRDTn, PHSNAMEn and PHSBBn as well), then
  TBASEn or LONGBASE, then `-PHASEn` last.
- `-PHASEn` must equal the complement of PHASEn. If a GOJAM lands between the writes, the pair
  disagrees. GOPROG3 then raises alarm 1107 and does a fresh start (FRESH_START_AND_RESTART.agc:354,
  `DOFSTRT1`). Inside PHASCHNG interrupts are off, so only a hardware restart can land there.
- `FASTCHNG` (LUNAR_LANDING_GUIDANCE_EQUATIONS.agc:1433) is a cheaper special case. It just stores
  the caller's return address into PHSNAME3, so group 3's variable restart moves to that point. It
  has no INHINT and doesn't touch PHASE3 or -PHASE3. That is my reading of its `DXCH` sequence.

## 2. Counts

| Resource | Count | Evidence |
|---|---|---|
| Restart groups | 6 | ERASABLE_ASSIGNMENTS.agc:475-488 (`-PHASE1`..`PHASE6`); TBASE1-6 and PHSPRDT1-6 at 556-567; PHSNAME1-6 and PHSBB1-6 at 854-865; FRESH_START_AND_RESTART.agc:602 `NUMGRPS EQUALS FIVE`, which the CCS loop at GOPROG3 (297) and NXTRST (331) counts down to cover 6 groups |
| Phases per group | 7-bit field, 0-127 (octal 0-177). Only a few are defined: the highest is 4.37 octal (RESTART_TABLES.agc:252); group 2 goes to 2.21, groups 5 and 6 to .7 | PHASE_TABLE_MAINTENANCE.agc comments; RESTART_TABLES.agc: SIZETAB at 99-110, entry formats in the comments at 35-87 |
| Core sets (jobs) | 8, of 12 words each | ERASABLE_ASSIGNMENTS.agc:383-392, `ERASE +83D # EIGHT SETS OF 12 REGISTERS EACH`. EXECUTIVE.agc:162-167 has `NO.CORES DEC 7` with a stale comment, "SEVEN SETS OF ELEVEN", but the CCS loop on 7 runs 8 times; `COREINC DEC 12` is at EXECUTIVE.agc:323. Running out gives alarm 1202 (EXECUTIVE.agc:212-213) |
| VAC areas | 5, of 43 words plus a use word | ERASABLE_ASSIGNMENTS.agc:441-452 (`VACnUSE`, `VACn ERASE +42D`); FRESH_START_AND_RESTART.agc:595 `LTHVACA DEC 44`. Running out gives alarm 1201 (EXECUTIVE.agc:134-152) |
| Waitlist tasks | 9 | WAITLIST.agc:72, "9 TASKS MAXIMUM"; LST1 holds 8 deltas and LST2 holds 18 words (ERASABLE_ASSIGNMENTS.agc:840-841). Overflow gives alarm 1203 (WAITLIST.agc:99, 349) |
| DELAYJOB slots | 3 | `DELAYLOC ERASE +2` (ERASABLE_ASSIGNMENTS.agc:756); `DELAYNUM EQUALS TWO` (TAGS_FOR_RELATIVE_SETLOC_AND_BLANK_BANK_CARDS.agc:347) |

**The push-down list is about 34 words, not 43.** The VAC area is 43 words (0-42), but the
interpreter keeps fixed registers at the top of it (ERASABLE_ASSIGNMENTS.agc:151-158):

- `LVSQUARE` at 34D and `LV` at 36D, the ABVAL/UNIT results
- `X1` at 38D and `X2` at 39D
- `S1` at 40D and `S2` at 41D
- `QPRET` at 42D

INTERPRETER.agc:164 says "0-42 BEING RELATIVE TO THE VAC AREA", and `-ENDVAC DEC -45` is at line 270.
So words 0-33 are what a push-down chain can use without overwriting those registers. That limit is
inferred from the layout. I found no push-down overflow check in PUSH (INTERPRETER.agc:2424ff), though
I didn't search exhaustively. A job that goes over the limit overwrites its index registers without
any alarm.

## 3. DELAYJOB, and `CCS NEWJOB` / `TC CHANG1`

**DELAYJOB** is at SERVICE_ROUTINES.agc:116-178.

- It's called as `CAF DT / TC BANKCALL / CADR DELAYJOB`, with DT in centiseconds.
- It takes a free DELAYLOC slot (there are 3); if none is free, it calls BAILOUT1 with alarm 1104.
- It puts the task `WAKER` on the Waitlist and does `JOBSLEEP`. When WAKER runs, it clears the
  DELAYLOC slot, does `JOBWAKE` and then `TASKOVER`.
- So a sleeping job costs one Waitlist slot for the wait and one of 3 DELAYLOCs, and it keeps its
  core set (and VAC area, if it has one) the whole time. The source gives no cycle cost.

**`CCS NEWJOB` / `TC CHANG1`** is the standard voluntary yield, and it is confirmed.

- `NEWJOB` is the erasable word at 067, "MUST BE AT LOC 67 DUE TO WIRING"
  (ERASABLE_ASSIGNMENTS.agc:227).
- If it is positive (a higher-priority job is waiting), CCS falls through to `TC CHANG1`.
  `CHANG1` (EXECUTIVE.agc:77-80) does `LXCH Q` and goes to `CHANJOB`. The job resumes at the
  instruction after `TC CHANG1`.
- If it is zero or negative, CCS skips the TC.
- Uses: P20-P25.agc:2717-2718, R30.agc:280-281, AGC_BLOCK_TWO_SELF-CHECK.agc:441-442. The
  interpreter makes the same test between every pair of interpretive instructions (INTERPRETER.agc:90-91,
  `CCS NEWJOB / TCF CHANG2`).
- ERASABLE_ASSIGNMENTS.agc:245 says some temporaries are "EXEC TEMPORARIES WHICH MAY BE USED BETWEEN
  CCS NEWJOBS". In other words, scratch words don't survive a yield.
- Cost is not stated in the source. From instruction timing (inferred): CCS takes 2 MCT and TC 1 MCT,
  so about 35 µs when there is no switch.

**Night Watchman.** In yaAGC (`yaAGC/agc_engine.c:675-678` and 1998-2053), any access to address 067
resets the Night Watchman. If NEWJOB isn't read for 0.64-1.28 s, it causes a GOJAM. Two other alarms
also cause a GOJAM (agc_engine.c:2080-2110):

- Rupt Lock: 140 ms with no interrupt, or 140 ms stuck inside one.
- TC Trap: 5 ms of nothing but TC/TCF looping.

So a long run of basic code that never yields is a hardware restart, not just a scheduling problem.

## 4. What GOJAM resets

**In yaAGC** (`yaAGC/agc_engine.c:2181-2236`):

- Q is set to the old Z, and Z to 04000.
- Interrupts are enabled, HANDRUPT traps are cleared, and all pending interrupt requests are cleared.
- Channels 5, 6, 10, 11, 12, 13 and 14 are written 0.
- Bit 11 of channel 33 is set, channels 34 and 35 are cleared, and the RESTART light is turned on.

That zeroes the RCS jets (5, 6), channel 11 (engine on/off, bits 13/14, and the lamps), and
channel 14 (THRUST DRIVE, bit 4). The THRUST counter at erasable 055 is not cleared by yaAGC.

**In Luminary**, address 4000 (INTERRUPT_LEAD_INS.agc, about line 33) does
`INHINT / CAF GOBB / XCH BBANK / TCF GOPROG`. Then GOPROG (FRESH_START_AND_RESTART.agc:213) runs:

1. It does `INCR REDOCTR` and saves BBANK and Q in RSBBQ. If the erasable memory check fails, it
   goes to a fresh start.
2. `STARTSUB` (396), with STARTSB1 and STARTSB2:
   - It resets TIME3, TIME4 and TIME5, disables T6, and sets the T5 DAP idler.
   - STARTSB2 (435) does `WAND DSALMOUT` with 30001, which keeps only engine on/off and the ISS
     warning. It also does `WAND CHAN12` with 27470, and `WAND CHAN13` with 74160 followed by
     `WOR BIT12`.
   - `CAF BIT6 / WAND CHAN14` clears channel 14 except the gyro enable, which clears THRUST DRIVE.
   - It wipes the Waitlist (LST1/LST2, 482ff), sets all 8 core sets to PRIORITY = -0 and NEWJOB to
     clear (514ff), frees all 5 VACs (527ff), and clears DSPTAB, DELAYLOC 0-2 and pinball state.
3. `SETINFL` (256), which runs on a hardware restart only:
   - `CA BIT4 / WOR CHAN14 # TURN ON THRUST DRIVE` (274).
   - Re-issues engine ON (BIT13) or OFF (BIT14) to DSALMOUT, based on `ENGONFLG` (275-285). ENGONFLG
     is FLAGWRD5 bit 7 (FLAGWORD_ASSIGNMENTS.agc:657).
4. `GOPROG3` (297):
   - Checks each PHASE/-PHASE pair; a mismatch is alarm 1107 (PTBAD, 354), then DOFSTRT1.
   - Clears DIDFLAG, RODFLAG (322) and P21FLAG.
   - Restarts each active group through RESTARTS.
   - If no group is active and MODREG isn't -0, it goes to GOTOPOOH.

Points that follow from this:

- Luminary already latches the engine state in ENGONFLG. IGNITION sets it
  (BURN_BABY_BURN.agc:423-431); it's cleared at P40-P47.agc:475 and T4RUPT_PROGRAM.agc:799.
- RCS jet channels 5 and 6 are not re-issued by restart code. The DAP writes them on its next T6
  cycle.
- The Executive and Waitlist are wiped. The only jobs and tasks after a restart are the ones the
  phase tables re-create.
- The software restart `ENEMA` (288) is reached from BAILOUT, for example on alarms 1201 and 1202
  (ALARM_AND_ABORT.agc:153, `CADR ENEMA`). It runs STARTSB1, STARTSB2 and GOPROG3 but skips SETINFL.
  It leaves the engine bits alone but clears THRUST DRIVE and doesn't set it again. My inference is
  that THROTTLE's next `WOR CHAN14` re-enables it.
- The fresh start `DOFSTART` (72):
  - Writes BIT14 (engine off) to DSALMOUT and does `CS ZERO / TS THRUST`.
  - `DOFSTRT1` (78) writes 0 to channels 5 and 6 ("TURN OFF RCS JETS", 97-99), and to 12, 13 and 14.
  - `MR.KLEAN` (187) makes all 6 groups inactive (PHASE = +0, -PHASE = -0).
  - It sets MODREG to -0 and resets the flags (SWINIT).

## 5. THRUST counter and throttle

**Answer.** THRUST takes a signed change, in pulses. Luminary works out the change as commanded
minus **measured** thrust, not minus the last value it sent. Writing THRUST overwrites any pulses
not yet sent.

Evidence: THROTTLE_CONTROL_ROUTINES.agc.

- FC is the commanded thrust. FP is the present thrust, worked out from accelerometer data (ABDELV)
  at about lines 43-54.
- `PIF = FC - FP` (about line 128). FWEIGHT corrects for the engine's lag.
- `DOIT` (about lines 130-137): `CA PIF / AD PIFPSET / TS PSEUDO55 / TS THRUST / CAF BIT4 / EXTEND /
  WOR CHAN14`, and it sets TTHROT to TIME1. PSEUDO55 keeps a copy because THRUST counts down as
  it is sent.
- "FRATE IS THE THROTTLING RATE (32 UNITS PER CENTISECOND)" (about line 149), which is about
  3200 pulses/s.
- Throttle limits are about 10% and 94% (about lines 69-71). `FLATOUT` sends BIT13, which is
  4096 pulses (about line 197).
- Other writes to THRUST: BURN_BABY_BURN.agc:582, P40-P47.agc:490, P70-P71.agc:420,
  FRESH_START_AND_RESTART.agc:76.
- The source doesn't say whether a new `TS THRUST` cancels a pulse train already being sent. My
  inference is that it does, since the counter is just a register the hardware counts down.

**yaAGC doesn't model the THRUST output.** `yaAGC/agc_engine.h:254` calls 055-056 "spares", and
nothing handles channel 14 bit 4. A test harness has to read erasable 055 (or PSEUDO55) itself.

## 6. RADARUPT and landing radar timing

**Answer.** One altitude sample takes about 95 ms. A velocity reading is 5 samples and takes about
500 ms. Each sample ends with a RADARUPT.

Evidence:

- RNRAD is counter 046 (ERASABLE_ASSIGNMENTS.agc:138). Channel 13 bits 1-3 select the radar and
  bit 4 is RADAR ACTIVITY (INPUT_OUTPUT_CHANNEL_BIT_DESCRIPTIONS.agc:97-102).
- `INITREAD` (P20-P25.agc, about lines 2735-2790) sets the channel 13 bits:
  - LR altitude (OCT 17) takes 1 sample.
  - LR velocity X/Y/Z (OCT 14/15/16) takes 5 samples.
  - TIMEHOLD gets the midpoint, N × 4 cs, which implies about 8 cs per sample (inferred).
- `RADAREAD` (P20-P25.agc:2811) is the RADARUPT handler, reached from INTERRUPT_LEAD_INS.
  - It reads RNRAD and checks the data-good bits in channel 33 and the scale.
  - `RESAMPLE` sets activity bit 4 again for the next sample.
  - It finishes at `RGOODEND` or `RDBADEND` (3141/3147), which wake the waiting job through
    `RADSTALL` (IMU_MODE_SWITCHING_ROUTINES.agc:809).
- SERVICER.agc:
  - `LRHTASK` (675) is put on the Waitlist by READACCS below 25,000 ft. It starts LRHJOB
    (NOVAC, priority 32) "ABOUT 50 MS PRIOR TO PIPA READ".
  - `LRHJOB` (1544) does an LRALT read then RADSTALL: "SLEEP ABOUT 95MS".
  - `LRVJOB` (1482), below 15,000 ft, reads 5 velocity samples, "ABOUT 500 MS". RDGIMS reads the
    CDUs about halfway through.

**yaAGC has no RADARUPT source.** In `yaAGC/SocketAPI.c`, the only interrupts a client can raise
are the channel 015 key (KEYRUPT1) and 0173 (UPRUPT). It does accept counter increments when the
channel has bit 0x80 set. So driving RNRAD plus RADARUPT needs a change to yaAGC. That is open.

## 7. Noun tables and V36

**Noun table format** (comments at PINBALL_GAME__BUTTONS_AND_LIGHTS.agc:1153-1200; code tables at
PINBALL_NOUN_TABLES.agc:41-125).

Nouns below 40 (decimal) are *normal*: one machine address, and all components use the same
format. Nouns 40 and up are *mixed*: each component has its own address and format. LODNNTAB
(PINBALL_NOUN_TABLES.agc, about line 163) reads the tables, using `MIXCON = OCT 50` (40 decimal).

| Table | Normal noun entry | Mixed noun entry |
|---|---|---|
| `NNADTAB` (line 225) | one ECADR. +0 = unused; negative = "machine address to be specified"; 77776 = channel; -0 = augment | IDADDREL (an index into IDADDTAB) in the low 10 bits, component code in the high 5 |
| `NNTYPTAB` (line 392), packed `MMMMMNNNNNPPPPP` | component code / scale-factor routine / scale-factor constant | scale-factor constants for components 3 / 2 / 1 |
| `IDADDTAB` (line 663) | not used | one ECADR per component |
| `RUTMXTAB` (line 850), packed `QQQQQRRRRRSSSSS` | not used | scale-factor routines for components 3 / 2 / 1 |

The codes in those fields:

- Component code: 0, 1 or 2 means 1, 2 or 3 components; bit 4 means decimal only; bit 5 means
  no load.
- Scale-factor routines are numbered 0-13 (octal), for example DP1, DP3 and degrees.
- Scale-factor constants are numbered 0-34 (octal).
- `SFINTAB` (line 540) and `SFOUTAB` (line 601) hold the input and output scale constants.

Examples:

- N60: NNADTAB `OCT 24074` (310); NNTYPTAB `OCT 60512`, "VEL3, VEL3, COMP ALT" (473); IDADDTAB
  `VHORIZ`, `HDOTDISP`, `HCALC` (724-726); RUTMXTAB `OCT 10347`, "DP3, DP3, DP1" (871).
- N89: `OCT 24223` (370), `OCT 16143` (523), `LANDLAT`/`LANDLONG`/`LANDALT` (813-815),
  `OCT 10347` (900).

**V36** is `CADR SLAP1 # VB36 FRESH START` (PINBALL_GAME__BUTTONS_AND_LIGHTS.agc:1036). SLAP1
(FRESH_START_AND_RESTART.agc:45) does:

1. INHINT, then STARTSUB.
2. Clears FAILREG, REDOCTR and ERCOUNT.
3. DOFSTART: engine off, THRUST = -0, jets off, channels 12-14 = 0, all groups inactive,
   MODREG = -0, flags reset.
4. DUMMYJOB.

## 8. P64 to P66 on a ROD click

**Answer.** Luminary checks for P66 on every guidance pass (every 2 s), not at the moment of the
click. It enters P66 only if the mode control switch is in ATT HOLD **and** at least one ROD click
has been counted since the last pass. In AUTO, clicks are thrown away. Manual throttle selects P67
instead.

Evidence: LUNAR_LANDING_GUIDANCE_EQUATIONS.agc.

- SERVOUT enters `LUNLAND` (about line 124) every guidance pass. It does `PHASCHNG OCT 00035`, then
  `PHASCHNG OCT 05023 / OCT 21000`, then drops into `GUILDENSTERN`, which is R13 (135-235):
  - If channel 30 bit 5 shows manual throttle, it goes to `STARTP67`.
  - If already in P67, it goes to `STARTP66`.
  - `STABL?` tests channel 31 bit 13. If it is set (AUTO, not ATT HOLD), it goes to `GUILDRET`, which
    zeroes RODCOUNT.
  - In ATT HOLD and not yet in P66: if RODCOUNT ≠ 0, go to `STARTP66`; otherwise carry on with
    auto guidance.
  - Already in P66: if RODFLAG is clear (it is after a restart), go to `STRTP66A` to start again;
    otherwise go to `VERTGUID`.
- `STARTP66` (152) does `TC FASTCHNG`, `TC NEWMODEX / DEC 66`, and sets VDGVERT from HDOTDISP.
  `STRTP66A` sets RODFLAG and the rest of P66's state.
- The block comment says attitude hold alone selects P66. The code also needs RODCOUNT ≠ 0.
- RODCOUNT is counted by `DESCBITS` (1233), which is called from MARKRUPT (AOTMARK.agc:431, the
  KEYRUPT2 interrupt). Channel 16 bit 6 (DESCENT+) adds 1 and bit 7 (DESCENT-) subtracts 1
  (AOTMARK.agc:480-490, `SOMEKEY OCT 140`).
- `P66VERTA` (951) ends group 3 with `PHASCHNG OCT 00003`. `RODTASK` then runs every second
  (`TWIDDLE 1SEC`) and calls `RODCOMP`, which does VDGVERT += RODCOUNT × RODSCAL1.
- A restart clears RODFLAG (FRESH_START_AND_RESTART.agc:322), so P66 starts itself again.

## 9. Interpreter scaling of SQRT, SIN, COS, ASIN, ACOS, ABVAL, UNIT and DOT

- **SQRT** (INTERPRETER.agc:2364-2385): "THE BINARY POINT IS ASSUMED TO THE RIGHT OF BIT 15. THE
  ANSWER IS RETURNED WITH THE SAME SCALING".
  - The input is the 27-28 most significant bits of the triple-precision MPAC, and the result is
    double precision. The programmer has to make sure MPAC+2 holds the right value.
  - So the square root of a fraction is a fraction: if x is scaled B(2k), sqrt(x) is scaled B(k)
    (inferred from the above).
  - A negative input of -1.2×10⁻⁴ or less aborts with alarm 1302. A slightly negative input gives 0.
- **Trig functions** (INTERPRETER.agc:2636-2641):
  - `SIN` "COMPUTES (1/2)SINE(2 PI MPAC)".
  - `COS` "COMPUTES (1/2)COSINE(2 PI MPAC)".
  - `ASIN` "COMPUTES (1/2PI)ARCSINE(2 MPAC)".
  - `ACOS` "COMPUTES (1/2PI)ARCCOSINE(2 MPAC)".

  So SIN and COS take an angle in **revolutions** (B0: 1.0 is one revolution) and return the result
  at **B1**, that is sin/2. ASIN and ACOS take a B1 value and return revolutions. Their arguments
  wrap: SINE doubles the argument and handles the overflow.
- **ABVAL** (2355) is the square root of VSQ. For a vector at Bk the length is also **Bk**. Its square
  is left in LVSQUARE and the length in LV. ABS on a scalar is just the magnitude.
- **UNIT** (2204ff) returns a **half-unit** vector (B1): "SHIFTED RIGHT ONE TO PRODUCE A HALF-UNIT"
  (1944). It leaves the length in LV and its square in LVSQUARE, and it overflows (DVOVF) on a zero
  vector.
- **DOT/VSQ** (PREDOT at about 969-1003; VSQ at 2421): the three products are added with no extra
  shift, so the result is at **B(a+b)**. Overflow sets OVFIND ("IF OVERFLOW OCCURS", 987) and can be
  tested with BOV. The vector add and subtract instructions set OVFIND the same way (comment at 782).

**PIPA scale.** LANDING_ANALOG_DISPLAYS.agc:212 reads PIPAX as "DELV CM/SEC *2(-14)", so one LM PIPA
pulse is 1 cm/s = 0.01 m/s. KPIP and KPIP1 (CONTROLLED_CONSTANTS.agc:178-194) rescale it to m/cs.

## What the semantics doc gets wrong or should change

- **§6.1, lines 490-501** ("If Luminary's PHASCHNG does its own INHINT/RELINT (to confirm)"): it
  does both, and the RELINT doesn't depend on the caller's state. Calling it with interrupts already
  off turns them back on. The runtime needs a variant that doesn't RELINT for callers inside INHINT
  sections. It also can't be used from an interrupt that uses ITEMP or RUPTREG.
- **§6.1** (the journal): a GOJAM between the PHASEn and -PHASEn writes leaves them mismatched, and
  GOPROG3 then gives alarm 1107 and a **fresh start**, which loses every group. If the language keeps
  a journal, its redo must run before GOPROG3's check and must rewrite both words. Otherwise the doc
  should accept the fresh start.
- **§16.7, lines 1540-1572** (`OCT 04024 # group 4, phase 2`): wrong. Bit 12 makes 04024 a **type C**
  word: a variable job restart for group 4, at the word after the call, with the priority already in
  PHSPRDT4. Fixed phase 4.2 is `OCT 00024`, and an even phase is a *double* table entry, two
  restart points. A phase with one restart entry pointing at CDWN.BODY needs an odd phase, for
  example 4.3 = `OCT 00034`. A type C word would avoid a table entry altogether.
- **§16.7**: say that phase numbers are octal (they go 4.7, 4.10, 4.11 ...) and that the field is
  7 bits.
- **§12.4, lines 1037-1041**:
  - 6 restart groups: confirmed.
  - Core sets: **8** (not 7, despite `NO.CORES DEC 7`), with alarm 1202.
  - VAC areas: **5**, with alarm 1201.
  - Waitlist: **9** tasks, with alarm 1203.
  - Add DELAYJOB's 3 slots (alarm 1104).
  - Add that a restart wipes the Executive and Waitlist: only phase-table entries come back.
- **§3.4, line 360** (push-down list of 43 words): the VAC area is 43 words, but words 34-42 hold
  LVSQUARE, LV, X1, X2, S1, S2 and QPRET. The usable push-down depth is **34 words** (0-33), and
  nothing checks for overflow.
- **§7, line 604** (DELAYJOB): it's a Waitlist task (WAKER) plus JOBSLEEP/JOBWAKE. Each delay uses
  one Waitlist slot and one of 3 DELAYLOCs (alarm 1104 when they run out). The sleeping job keeps
  its core set and VAC.
- **§8.1, line 649** (`CCS NEWJOB / TC CHANG1`): confirmed. Add the Night Watchman: NEWJOB must be
  read at least every 0.64 s, or there is a hardware restart. Add the TC Trap (5 ms) and Rupt Lock
  (140 ms) too. Words marked as Exec temporaries don't survive a yield. A cost of about 35 µs with no
  switch is inferred, not stated in the source.
- **§9.1, line 805** ("a ROD click in P64 enters P66"): refine. It happens only in **ATT HOLD**
  (channel 31 bit 13 low), at the next guidance pass (up to 2 s later). Clicks made in AUTO are thrown
  away. Manual throttle (channel 30 bit 5) goes to P67, and P67 to P66. After a restart, P66 starts
  itself again because RODFLAG is cleared.
- **§9.2, line 853** (noun table format): replace it with the NNADTAB / NNTYPTAB / IDADDTAB / RUTMXTAB
  layout in section 7 above, with normal nouns below 40 and mixed nouns from 40.
- **§13, line 1065** (RADARUPT "across tens of ms"): one altitude sample is about 95 ms; a velocity
  reading is 5 samples, about 500 ms. LRHJOB starts about 50 ms before the PIPA read. The harness
  can't drive this until yaAGC is changed.
- **§13, lines 1077-1084** (THRUST):
  - THRUST does take a change. But Luminary works out the change from **measured** thrust
    (`PIF = FC - FP`), not from what it last sent, and it must also set channel 14 bit 4 (THRUST
    DRIVE) on every write. Journaling the commanded total and sending the difference from the last
    output differs from Luminary. It is acceptable only if the doc says so.
  - A restart re-enables THRUST DRIVE (hardware restart only). A fresh start sets THRUST to -0.
  - yaAGC doesn't model the counter, so the harness has to read erasable 055.
- **§13** (GOJAM and the engine latch): GOJAM clears channels 5, 6 and 10-14 in yaAGC. Luminary
  already latches engine on/off in ENGONFLG and re-issues it in SETINFL, so the runtime's latch
  copies Luminary, which is fine. RCS jets aren't re-issued; the DAP rewrites them. ENEMA (the
  software restart on 1201/1202) skips SETINFL.
- **§3.1, line 297** (sqrt/sin/cos scaling "to confirm"):
  - sqrt: B(2k) gives B(k). Confirmed, and the input is triple precision.
  - sin, cos: take revolutions, give B1 (half the value).
  - asin, acos: take B1, give revolutions.
  - Lines 294-296: the interpreter's **DOT is B(a+b)**, not B(a+b+2), and ABVAL is **Bk**, not
    B(k+1). Overflow sets OVFIND. If the language wants the extra headroom, it has to add shifts
    itself, and the doc should say so. `unit` at B1 (half-unit) is confirmed.
- **§16.4, line 1349** (`PIPA_SCALE = 0.01 m/s`, to confirm): confirmed. One PIPA pulse is 1 cm/s.
