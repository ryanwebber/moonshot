# Flying a moonshot program in NASSP

The goal: one day a moonshot program flies a lunar landing in NASSP (Project Apollo for Orbiter), as
a show, not a test. This document says what NASSP expects of a rope, what moonshot lacks to fly P63
to touchdown, the tools to get there, and the rule that keeps today's work from blocking it.

Read: github.com/orbiternassp/NASSP, branch `Orbiter2016`, commit `a38b8bfc` (21 Dec 2026). Paths are
relative to `Orbitersdk/samples/ProjectApollo/` unless they start at the repo root. **[V]** means
checked in the source, **[I]** means inferred or outside knowledge. NASSP is GPL: this document
describes it in our own words and copies none of its code.

Contents: 1. NASSP itself; 2. the rope's I/O contract; 3. the gap list; 4. tools; 5. the flyability
rule.

## 1. NASSP itself

### What it simulates for the LM
- An Orbiter add-on (vessel DLLs) aiming at "100% accuracy at the systems level" (`README.md`). [V]
- **Dynamics** are Orbiter's rigid-body integrator. NASSP sets mass, PMI and CoG
  (`src_lm/lemmesh.cpp:154-158`) and recomputes them after each 100 kg of fuel
  (`src_lm/LEM.cpp:2795-2812`). It makes real Orbiter thrusters for the 16 RCS jets and the DPS. The
  DPS has throttle, gimbal-actuator thrust direction and thrust-dependent Isp (`src_lm/lm_dps.cpp`).
  [V] Gravity, terrain and the integrator are Orbiter's. There is no slosh or bending. [I]
- **IMU/PIPA** (`src_sys/imu.cpp`): vessel acceleration is rotated into stable-member axes, with
  per-mission PIPA bias and scale and gyro drift taken from the Missions `.cfg` (`LMPIPABIASX=` …).
  Whole pulses go into PIPAX/Y/Z. The gimbals drive the CDU counters. [V]
- **Landing radar** (`src_lm/lm_lr.cpp`): range is altitude over cos(beam angle), with the Moon
  treated as flat. Velocity is ground speed rotated into antenna axes. No noise. [V] That is good
  enough for P63-P66. [I]
- **Also simulated**, one file each: APS, EDS, ECS, EPS, CWEA, RR, AGS (yaAGS), SCS (ATCA/DECA in
  `src_lm/lmscs.cpp`), telecom, DSKY. [V]

### How it embeds the AGC
- yaAGC is vendored in `src_sys/yaAGC/` with no socket front end. Its log runs to "07/16/24 MAS". It is
  a mid-2024 sync with upstream virtualagc, kept up by Mike Stewart. [V] NASSP's copy adds two things
  upstream 0cfe36b (our harness's yaAGC) lacks: a burst drain of the output counters, and RADARUPT
  generation (both in section 2). [V]
- **Stepping:** each Orbiter frame, `LEMcomputer::agcTimestep` (`src_lm/LEMcomputer.cpp:83-103`) runs
  floor(elapsed / 11.71875 µs) single steps and carries the remainder. PCM telemetry is interleaved
  every 156.25 µs. Under time acceleration the AGC moves to a worker thread when `MULTITHREAD` is set.
  [V]
- **Frame order** (`LEM::SystemsTimestep`, `src_lm/lemsystems.cpp:1498+`, from `clbkPreStep`):
  - AGC first: about 1400 MCT at 60 fps;
  - then DSKY, ASA/AEA, IMU, the CDUs, ATCA, RGA, …;
  - then LR, RR, the radar tape;
  - then DPS and APS propellant, RCS, the thrust chamber assemblies, DECA. [V]

  So PIPA pulses arrive in one lump a frame, after the AGC's burst. Jet and throttle commands reach
  the physics on the next Orbiter step. The AGC and the world couple at frame rate, not cycle rate. [V]
- **Power loss** resets the CPU registers (Z = 04000) but not erasable. [V]
- **Correction to the 27 Dec research:** `InitVirtualAGC` is never called (its call,
  `LEMcomputer.cpp:53`, is commented out). Its forcing of ch33 bit 14 is dead code. What runs is
  `agc_engine_init.c:205-208`, which sets input ch30 = 037777 and ch31-33 = 077777. Then the
  scenario's `VICHAN` lines override them. Loss of power clears only ch33 bit 15. [V]

### Ropes and loading
- 20 ropes ship in `Config/ProjectApollo/*.bin`. Apollo 11 uses `Luminary099`. [V]
- **Format:** the standard yaYUL `.bin` (`agc_load_binfile`, `agc_engine_init.c:99-180`):
  - 16-bit big-endian words, `value<<1 | parity`;
  - banks in the order 2, 3, 0, 1, 4…35;
  - at most 36×02000 words (Luminary099.bin is 73728 bytes);
  - any set parity bit turns parity checking on. [V]
- **Selection:**
  - The scenario line `APOLLONO <n|name>` (`src_lm/LEM.cpp:1844-1857`) loads the mission. A
    non-numeric name loads `Missions\ProjectApollo\<name>.cfg` (`src_aux/Mission.cpp:190-215`).
  - Its `LGCVersion=` names the rope; `LEMcomputer::SetMissionInfo` loads
    `Config/ProjectApollo/<LGCVersion>.bin` (`LEMcomputer.cpp:69-81`).
  - The load's result is ignored, so a missing file fails silently. [V]
- **No NASSP code change is needed** to fly our rope: a mission cfg with `LGCVersion=Moonshot`, a
  scenario with `APOLLONO Moonshot`, and our own AGC block (section 4). [V for the path; I end to end]
- The LM vessel code has no Luminary-specific logic. Only the IMU logger, the RTCC MFD and checklist
  automation assume Luminary's erasable addresses. [I]

### Platform, licence, automation
- **Windows only:** VS2017, Win32, Orbiter 2016. WINE "might" work (`README.md`). [V] NASSP V8.0 was
  released on 29 Dec 2026. The Orbiter 2024 x64 port is open PR #1288, unmerged. [V]
- **Licence:** NASSP and its yaAGC are GPLv2+ (yaAGC has an Orbiter-linking exception). [V] Our rope,
  compiler and tools cross only file and process boundaries (rope, scenario, TCP socket), so the GPL
  does not reach them. Don't link or fork NASSP code into ours. [I, not legal advice]
- **Hooks:**
  - The scenario is a text file holding all LM state, AGC erasable included (`apolloguidance.cpp`
    SaveState/LoadState). [V]
  - Orbiter Lua can press panel switches; NASSP ships `Script/ProjectApollo/dsky_lamptest.lua`. [V]
  - The LM PCM listens on TCP 14243: it sends the downlink and takes uplink words into INLINK, raising
    UPRUPT (`src_lm/lm_telecom.cpp:405-440, 756-770`). [V]
  - There is no headless mode. [I]

## 2. The rope's I/O contract with NASSP's LM

Channel bit *n* is `1 << (n-1)`. NASSP's bit enums (`src_lm/lm_channels.h`, `src_sys/ioChannels.h`) are
0-based: enum index *k* is AGC bit *k*+1. All rows here are [V] against `apolloguidance.cpp`,
`LEMcomputer.cpp`, `lmscs.cpp`, `lm_lr.cpp`, `imu.cpp`, `lm_telecom.cpp` and `yaAGC/agc_engine.c`
unless marked.

### Start-up
- NASSP starts the CPU at whatever Z the scenario saved (`EMEM0005`). A scenario written for us sets
  Z = 04000 (the GOJAM vector), so our GOPROG runs first. [V]
- Our fresh-start test is REDOCTR == 0 (`runtime/sched/restart.agc`); we don't read ch33 bit 14. A
  scenario that writes no EMEM line for our REDOCTR therefore gets a fresh start (FRESH2, FRESHGO,
  PROGINIT). That is what the generator in section 4 does. [V for our code; I for the NASSP run]
- **Inverted inputs:** NASSP's `SetInputChannel` stores channels 030-034 inverted (`val ^= 077777`).
  The rope sees a 0 bit for a true discrete, as on the real LM. [V] Our runtime already reads them
  that way: `$lm::att_hold` treats ch31 bit 13 clear as ATT HOLD.
- FRESH2 writes 0 to ch5, 6, 12, 13 and 14. For a scenario with the IMU already on (any pre-PDI
  scenario) that is harmless. The IMU keeps `TurnedOn`; ch12 bit 15 matters only during turn-on
  (`imu.cpp` `ChannelOutput` acts on it only while `!TurnedOn`; only power loss turns the IMU off). [V]

### Input channels (NASSP → rope)
| Ch | Bits the landing uses |
|---|---|
| 30 | 3 engine armed, 5 auto throttle, 9 IMU operate, 10 G&N control, 11 IMU cage, 12 IMU/CDU fail, 13 IMU fail, 14 ISS turn-on request, 15 temp in limits (all inverted) |
| 31 | 1-6 RHC out of detent / rate commands, 7-12 THC translation, 13 ATT HOLD, 14 AUTO, 15 ACA out of detent (inverted) |
| 32 | 1-8 thruster pair disabled, 9 descent gimbals disabled, 10 gimbal fail, 14 PROCEED (inverted) |
| 33 | 5 LR data good, 6/7 LR antenna position 1/2, 8 LR velocity good, 9 LR range low scale, 10 block uplink, 11/12 uplink/downlink too fast, 13 PIPA fail, 14 AGC warning, 15 oscillator alarm (inverted) |
| 15 | DSKY keys; raises KEYRUPT1 |
| 16 | 3 mark X, 4 mark Y, 5 mark reject, 6 ROD +, 7 ROD −; raises KEYRUPT2 |

The PDI T-15m scenario holds ch33 = 077755: bits 2 and 5 low. [V]

### Output channels (rope → NASSP)
| Ch | What NASSP does with it |
|---|---|
| 5, 6 | ATCA: RCS jets. Ch5 bits 1-8: B4U, A4D, A3U, B3D, B2U, A2D, A1U, B1D. Ch6 bits 1-8: B3A, B4F, A1F, A2A, B2L, A3R, A4R, B1L. Forced off unless PGNS has primary power. |
| 10 | DSKY relay words |
| 11 | 13 engine on, 14 engine off (DECA); also lamps |
| 12 | 6 enable the CDU error counters (FDAI needles); 9/10 +/− pitch trim, 11/12 +/− roll trim (DECA, unless K13/K14 put the ATCA in charge); 13 LR position command; 15 ISS turn-on delay complete |
| 13 | 1-3 radar select, 4 radar activity, 7 the downlist's word order, 8/9 RHC counter enable / read, 11 standby, 12-14 trap resets, 15 T6 enable |
| 14 | 2 altitude rate (else altitude) to the tape, 3 altitude meter drive, 4 thrust drive, 6-10 gyro, 11-15 CDU drive (also to the IMU) |
| 34, 35 | downlist words, read by the PCM on DOWNRUPT (runtime/downlink.agc sends them) |

### Counters
| Address | Counter | How NASSP drives it |
|---|---|---|
| 024-031 | TIME2, TIME1, TIME3-6 | the engine's own timers. T6 counts only while ch13 bit 15 is set; T6RUPT clears that bit. |
| 032-034 | CDUX/Y/Z | written directly from the IMU's gimbal angles each frame (`SetErasable`) |
| 037-041 | PIPAX/Y/Z | PINC/MINC pulses, one lump a frame (`UnprogrammedIncrement`) |
| 042-044 | RHCP/Y/R | written when ch13 bits 8 and 9 are both set |
| 045 | INLINK | uplink word, with UPRUPT |
| 046 | RNRAD | radar data, with RADARUPT |
| 050-054 | CDU and gimbal commands | drained in a burst, see below |
| 055 | THRUST | drained in a burst to ch 0142, see below |
| 060 | ALTM | drained in a burst to ch 0143 (radar tape), when ch14 bit 3 is set |
| 0174-0176 | CDU error counters | FDAI error needles, when ch12 bit 6 is set |

**Burst drain.** On every engine step NASSP's yaAGC outputs the whole of THRUST as channel 0142 and
zeroes it, while ch14 bit 4 is set (`agc_engine.c:2418-2422`). ALTM and the CDU commands work the same
way. The real LM sends these as pulses at 3.2 kpps. Upstream 0cfe36b doesn't drain them at all. [V]
The harness's yaAGC drains THRUST and ALTM the same way with `drain on` (patch 0025), which a run
with a world turns on (`crates/harness/src/world.rs`, a program's `// world:` header). [V]
- Our runtime sets THRUST DRIVE in RELATCH, at every restart, and keeps it through the fresh
  start. Luminary's DOFSTART clears it, and P40ZOOM sets it again at ignition. [V]
- The DECA adds 0.0035 V a pulse to its LGC thrust command, clamped to 0..12 V. Our full-scale
  `$dps::set_thrust` (43 400 N × BITPERF ≈ 3463 pulses ≈ 12.1 V) agrees with that to within 1%. [I
  arithmetic on V numbers]
- The DECA resets the LGC command to 0 whenever the engine isn't armed. Our THRJRNL journal then
  disagrees with it, which Luminary also lives with. [V for the reset; I for the effect]
- **Restarts in SETTHRST:** SETTHRST turns THRUST DRIVE off while it stages and writes a command, so
  the counter holds still until RELATCH turns the drive on again: a GOJAM between its TS THRUST and
  the clearing of THRPEND can't have THRFIN resend a step NASSP has already drained.
  `tests/programs/restart/throttle_world.moon` sweeps it against the world; with the drive left on
  it failed (the step sent twice). [V]

### Interrupts
| Interrupt | Source in NASSP | Our runtime today |
|---|---|---|
| T3RUPT | engine | waitlist (tasks) |
| T4RUPT | engine | clock, DSPOUT and pinball's 120 ms tick, which watches PRO (ch32 bit 14, `PROSEEN` for Luminary's `IMODES33`); no IMU, RCS or DAP monitors |
| T5RUPT | engine | the program's T5 task (`timer: Timer::T5`), through T5ADR (`runtime/adapted/t5disp.agc`) |
| T6RUPT | engine, when ch13 bit 15 is set | stub (DOT6RUPT only resumes) |
| KEYRUPT1/2 | `SetInputChannel` on ch15/16 | DSKY keys; ROD and marks (MARKRUPT) |
| RADARUPT | engine: about 90 ms after ch13 bit 4 is set (RadarGateCounter on TIME5 ticks reaches 9), clears bit 4, puts the reading in RNRAD | RADAREAD keeps the reading, with the clock, the CDUs and ch33, for `$lr` (`runtime/hardware.agc`) |
| DOWNRUPT | `LM_PCM::generate_stream_hbr`, 50 a second (`lm_telecom.cpp:813`); the engine's own is commented out | DODOWNTM (downlink.agc); yaAGC raises it every 20 ms too (patch 0034) |
| UPRUPT | uplink socket | stub |

Both yaAGCs model the Night Watchman, Rupt Lock and TC trap. [V]

**Landing radar readings** (`lm_lr.cpp`, `LEMcomputer.cpp`):
- Select codes, as ch13 bits 1-3 read (bit 1 = 1): 4 LR velocity X, 5 LR velocity Y, 6 LR velocity Z,
  7 LR range; 1 RR range, 2 RR rate; Luminary's LRVELX-LRALT write `OCT 14`-`17` with the activity
  bit (P20-P25.agc:2735-2745). NASSP's `radarBits` numbers them the other way round, ch13 bit 3 as 1
  (`apolloguidance.cpp` RadarRead, `ioChannels.h` RangeUnitSelectC = 0), so its `GetRadarData` cases
  read 1 X, 5 Y, 3 Z, 7 range, 4 RR range, 2 RR rate. [V]
- Range is 5.395 ft a count at 2500 ft and above (low scale off), 1.079 ft below.
- Velocity counts are offset from 12288:
  - X: 12288 − v/0.643966;
  - Y: 12288 + v/1.211975;
  - Z: 12288 + v/0.866807 (v in ft/s).
- The harness models them: patch 0028 raises RADARUPT as NASSP's engine does, and its world
  (`crates/harness/src/world.rs`, `World::radar`) gives the LR's counts and ch33 discretes from
  `LEM_LR::Timestep`'s beams over a flat Moon, a frame at a time. The rope can't drive the
  antenna back to position 1: NASSP's LDG ANT switch in AUTO only moves it to 2. [V the test]

**Jets are frame-sampled.** NASSP looks at ch5/6 once a frame and applies a 13 ms minimum impulse.
A jet the rope turns on and off within one AGC burst (about 16 ms at 60 fps) is never fired. Luminary's
DAP times its jets with T6, so its shortest firings rely on this. [V code; I impact]
The harness's world does the same: patch 0029's `world` answers with ch5/6 each frame, and
`harness::world` fires what it sees as NASSP's ATCA does (thrust from 19 ms after the frame that saw
a jet to 15 ms after the one that saw it stop, 13 ms at least), 444.82 N a jet. It turns the LM as a
rigid body (NASSP's descent-stage inertia, a fixed CoG) and writes CDUX-Z from its gimbal angles each
frame, as NASSP's IMU does. [V NASSP code; the harness's tests]

## 3. Gap list: flying P63 to touchdown on toolchain today

**The target** (Ryan): a safe, reasonable descent to touchdown near Tranquility Base. It need not match
Apollo 11's trajectory or descent profile. Simpler guidance than Luminary's is fine where it is still
safe, and the sizes below assume that.

**Start conditions** come from NASSP's own Apollo 11 scenario "Apollo 11 - PDI T-15m" (Eagle in its
descent orbit, IMU aligned, Luminary099 running), through the generator in section 4. That scenario's
Luminary erasable gives the REFSMMAT, the LM state vector, the landing site and TLAND. [V the scenario
and the symbols, 10d2]

**Reference data**, cited and not copied into the repo:
- [jumpjack/Apollo11LEMdata](https://github.com/jumpjack/Apollo11LEMdata): Apollo 11's descent,
  digitised from telemetry plots as CSV/TSV. Altitude, vertical velocity, throttle and fuel are
  against time, with the AGC's program, verb and noun registers alongside. It also cites the
  trajectory reconstruction (NTRS 19700014995) and the DAP postflight analysis (NTRS 19690031184).
  No licence is stated. [V the file list]
- [Apollo 11 Mission Report](https://www.nasa.gov/wp-content/uploads/static/apollo50th/pdf/A11_MissionReport.pdf)
  (MSC-00171): the descent timeline, the landing-site coordinates, propellant margins and the
  1201/1202 alarms. [I, not read in this sketch]

Use: a sanity check on our landing (altitude against time, rate of descent near the ground, throttle
level, fuel left at touchdown), not a target. Use them for pad-load figures only where the scenario
lacks one (for example TLAND, or the landing site if the symbol can't be found). [I]

Each gap is tagged **lang**, **stdlib**, **runtime** or **tool**. A piece is 1-2 hours, mergeable.
"P66" means a real P66 flown in NASSP needs it. Phase 9 built P66 on a simulated LM inside the rope;
10c6 moved it onto the harness's world, outside the rope, coupled as NASSP couples its LM.

**First milestone.** P66 alone, from a scenario at low gate saved under Luminary (about 500 ft, with the
DAP holding attitude). It needs gaps 1a, 2-4 and 6-9, but not the descent guidance. The full landing then
adds gap 5. Done (10c14) in the harness: p66.test.moon flies examples/p66.moon's flight build, with no
`$tests` and no test world in the rope, from a pad-loaded state 152 m (500 ft) up, descending at 1.5 m/s,
to touchdown against the harness's world, with the THRUST drain and RADARUPT, the DAP holding the
attitude, and SERVICER on the PIPAs and the LR: the crew's ROD clicks take it down to touch at about
59 s, 1.0 m/s down and 0.6 m/s sideways (`expect-world: touchdown …`), the rope's navigation within
12 m and 0.3 m/s of the world's, and the crew stops the engine as on the LM after the contact light.
restart::p66_touchdown flies the touchdown, ROD and the DAP in P66, across restarts and is swept
green. The flight build's memory and load reports, quoted in examples/p66.moon, are within their
limits: 563 of 582 words of erasable, 84.4% load in P66. p66 trims the GTS (10d5, 1b below), reads the
LR through a state with exits, and aborts to P71 when rodcomp's `requires` finds the propellant gone
(10f1). What it leaves out, in the program's header: P66's horizontal nulling, which the crew does on
the RHC, and the landing displays. Trimmed, a CoG off the thrust axis still drifts the LM sideways: the
thrust passes through the CoG, tilted from the attitude the DAP holds, and with the CoG 3.6 cm off it
lands 3.8 m/s sideways left alone (on the axis 0.5). The harness's world can fly the crew's nulling on
the RHC (`crew-nulls`, 10d8): with it, that flight lands 0.49 m/s sideways. DOWNRUPT's worst-case
latency in p66, 4109 mct, is over its 20 ms, so the load check says word pairs may be lost from the
downlist; in yaAGC none is in flight (gap 12). Not yet flown in NASSP.

| # | Gap | Tag | Pieces | P66 |
|---|---|---|---|---|
| 1a | **Minimal DAP**: attitude hold and rate damping on T5 (100 ms) from the CDUs; a phase-plane jet law; fixed jet selection by axis (the U/D/F/A/L/R quads, pitch/roll and yaw); attitude commands from guidance. Firings last whole 100 ms cycles, so no T6 and no RHC. Needs CDU-to-body maths (6a's vectors, sin/cos). Done (10c10): the DAP is program code, a T5 task in examples/p66.moon that both programs list, reading the CDUs with `$imu::task_cdus`; tests/programs/dap_hold.moon and restart::dap test it. | program + stdlib (`$rcs`, `$imu`) | 5-7 | yes |
| 1b | **Rest of the DAP**: T6 one-shot for firings shorter than a cycle (a runtime T6 facility; DOT6RUPT is a stub today), RHC rate command in ATT HOLD, failed pairs from ch32, GTS trim (below). GTS done (10e1): `$dps::trim` drives the gimbal through ch12 bits 9-12 (`SETTRIM`), the harness's world turns it and tilts the thrust (patch 0031), and examples/trim.moon's DAP trims an offset CoG out; restart::dap_trim tests it across restarts. examples/p66.moon trims with a cheaper law (10d5, below). RHC and failed pairs done (10e8): `$lm::rhc_out`/`rhc` read the stick's direction switches (ch31 bits 1-6, 15) and p66's DAP holds a fixed rate each way while it is out of detent, then the attitude it was let go at; `$rcs::open` decodes ch32 bits 1-8 into the jets left and `$rcs::fire_axes` fires only those, and the world fires only them too (`isolated-requests`). Not the RHC's proportional counters (RHCP/Y/R). T6 waits: 10c10 measured whole-cycle firings at 2-6 kg of RCS for P66. | runtime + stdlib | 4-6 | GTS, RHC, ch32 |
| 2 | **SERVICER on real PIPAs**: READACCS every 2 s with PIPA bias and scale compensation; average-G integration with lunar gravity in a REFSMMAT frame; the state vector as dp vectors; LR incorporation (weighting, the update tests). p66's SERVICER job is the skeleton. Done but LR (10c11): examples/servicer.moon reads the PIPAs every 2 s, compensates PBIAS and PIPASCF from the pad, and integrates average-G about a round Moon in REFSMMAT's stable-member axes from the pad state vector, in dp vectors; flown for 2 min in a world with PIPA bias and scale errors and central gravity, within 12 m and 0.15 m/s (`expect-world: position … velocity … at …`). LR incorporation done (10c12): an LRREAD job reads one range and one velocity beam every 2 s, and SERVICER weights them in with the POSUPDAT/VELUPDAT reasonableness tests, converging from a pad state vector 1200 ft high and 3 m/s off to within 15 m and 0.4 m/s by 60 s; what it simplifies is listed in the program. In p66 (10c18): SERVICER and LRREAD run in both P64 and P66 beside ROD and the DAP, above the DSKY job, and p66.test.moon converges from a pad state vector 1200 ft high to the world's within 12 m and 0.3 m/s by 40 s (5.3 m and 0.17 m/s measured). | stdlib + program | 5-6 | yes |
| 3 | **Landing radar**: a `$lr` module (select, activity, read RNRAD on RADARUPT, data-good from ch33, antenna position, low scale); a RADARUPT handler in the runtime; a yaAGC patch for the harness that generates RADARUPT and RNRAD as NASSP does. Done (10c7): patch 0028, `World::radar`, RADAREAD and `$lr` (`examples/landing_radar.moon`). | stdlib + runtime + tool | 3-4 | yes |
| 4 | **Pad load and state vector**: a storage class for words the ground or scenario loads (REFSMMAT, state vector, landing site, TLAND, the throttle and guidance constants) that fresh start and PROGINIT leave alone, and that the report lists with addresses. New language surface, so a short proposal first (speed rule 2). | lang | proposal + 2-3 | yes |
| 5 | **Descent guidance, PDI to low gate**: a simpler law than Luminary's quartic is fine. For example, an explicit two-target law (braking to a high gate state, then approach to a low gate a few hundred feet above the site), re-solved each SERVICER pass, with throttle-up from the fixed throttle point and attitude commands to the DAP. No LPD redesignation. Show at least N63-style altitude and rate on the DSKY. Done (10e2): examples/descent.moon, an explicit two-target law in a GUIDE job every 4 s (GUIDE's response can't be shown within 2 s beside the DAP and SERVICER), the throttle-up at 26 s, attitude commands to p66's DAP and N63; flown 700 s from PDI in the harness's world to 194 m at −7 m/s, the rope's velocity within 0.03 m/s of the world's. Since 10e18 it flies p66.moon's navigation with the landing radar, ROD, DAP and trim, shared word for word, to the handover at 771 s: P63 and P64 83.4% load, P66 85.1%, 562 of 582 words of erasable (GUIDE, SERVICER, LRREAD and ROD's workspaces in E3-E5). | program (+ stdlib) | 4-6 | no |
| 6 | **Flight build without the test world**: a way to build p66 with NASSP as its world: no `$tests`, no CHECK job, no EXIT spin at program end (section 5). Done (10c13): examples/p66.moon is the flight program alone, and its test, the header, CHECK and `state test`, is p66.test.moon, which the test build (`--test`) joins to the program's module with no new syntax (docs/testing.md); the example test checks the flight build has no `$tests` words. A rope whose jobs have all ended goes to P00, PROG 00, with the DSKY live. | lang/tool | 1-2 | yes |
| 7 | **Harness models NASSP's counters**: a yaAGC patch that drains THRUST to an output (the 0142 burst), plus a world model outside the rope that the harness drives by `inject` (PIPA, CDU), so tests and NASSP see the same rope. Done: patch 0025's drain and `harness::world`, an LM in lunar gravity that turns the drained pulses into thrust through the DECA and counts the PIPAs a frame at a time (10c4); rotation, the RCS jets from ch5/6 and the CDUs (patch 0029, 10c5); examples/p66.moon and restart::p66_rod fly on it, with an `expect-world:` test header for the truth the rope can't read (10c6); opt-in central gravity and PIPA bias and scale errors (NASSP's imu.cpp model), the rope's position and velocity checked against the world at its own time, and `max-time:` for longer flights (10c11). | tool + runtime | 3-4 | yes |
| 8 | **Rope `.bin` from the toolchain**: `moonshot build --rope out.bin`, the same assemble path `run --keep` uses. Done (10d1): it writes the rope and `out.lst` beside it, checked byte for byte against the harness rope (`crates/moonshot/tests/rope.rs`). | tool | 1 | yes |
| 9 | **Scenario AGC-block generator** (section 4). Done (10d2): `moonshot scenario` turns a Luminary099 scenario into ours, with the pad load converted from Luminary's REFSMMAT, LM state vector, RLS and TLAND; a test flies examples/pad_load.moon on its block in the harness (`crates/moonshot/tests/scenario.rs`). | tool | 2-3 | yes |
| 10 | **IMU monitor**: turn-on (ch12 bit 15 after the ISS turn-on request), CDU fail and IMU fail alarms. Only needed when a scenario starts with the IMU off; none does (PDI T-15m and low gate both start with it on), so not built (10e6). NASSP never sets the CDU fail bit, and sets IMU fail only when the IMU loses power. | runtime | 2 | no |
| 11 | **DSKY for the crew**: V37 to select a program, V06 N60/N63 monitors, PRO (ch32 bit 14). The first show can select P66 at fresh start instead. Done but V37 in p66 (10e3): pinball's 120 ms tick polls PRO (ch32 bit 14, `PROSEEN` for Luminary's `IMODES33`) and queues it as V33, the harness keys it as `P`; examples/p66.moon shows N60 and N63 with the `noun` hook (+0.5% DSKY load), checked by p66.test.moon's `keys: V16N60E`. V37 works (examples/dsky.moon), but its select charge takes P66 to 101% load, so p66 refuses it and selects P64 at fresh start. | stdlib | 3-4 | no |
| 12 | **Downlist**: ch34/35 words on DOWNRUPT, so NASSP's telemetry and the ground displays show our state. Done (10e4): runtime/downlink.agc sends Luminary's LM descent list (LMDSASDL, ID 77773) a pair each DOWNRUPT, word order in ch13 bit 7, with the runtime's words in their slots (REDOCTR, FAILREG, the CDUs, STATE, DSPTAB, TIME2/TIME1, channels 11-14 and 30-33) and zeros in the rest; patch 0034 raises DOWNRUPT every 20 ms as NASSP does, and `harness::downlist` decodes it. The load check charges DOWNRUPT 86 mct every 20 ms (5% of the CPU). A program fills the slots for its own words (RN, VN, RGU, TTF/8…) with a `downlist` block (10e10, semantics 9.5); examples/descent.moon sends its state vector, site, mass and time to go; the DAP's single-word slots (CDUXD…, OMEGAP…) are filled a word at a time (10e11), and examples/p66.moon sends them. A DOWNRUPT request that comes while a T5 task longer than its 1706 mct period runs merges with the next, and loses a pair: p66's DAP as one task (up to 2276 mct) lost 131 of 3258 pairs over its flight (10d6). Since 10d7 it is two T5 tasks, which the T5 round runs 5 cs apart: DAPREAD reads the CDUs and works out the rates and the errors (1135 mct), DAPFIRE picks and fires the jets (998), once the inline task end save and the LIR peephole made each task cheaper. p66 loses no pair in flight (programs.rs's `p66_downlist_loses_no_pair_in_flight`: worst latency 1355 mct), only two periods during the fresh start's INHINT; the test build's SERVICER wake is 161497 of its 170667 mct (200 cs), and the DAP looks 0.3 s ahead rather than 0.2 for the 5 cs between reading and firing. The load check's static bound on DOWNRUPT's latency (4109 mct) still says a pair can be lost. | runtime | 2 | yes |
| 13 | **FDAI needles**: attitude errors to 0174-0176 with ch12 bit 6. Done (10e5): `$fdai::show`, NEEDLER's sequence through the runtime's channel routines (NEEDSET, which is the trim's SETTRIM, NEEDBIT and NEEDGO: 8 words of bank 03); patch 0033 counts the pulses the harness's world reads, as NASSP does, only while bit 6 is set and bit 4 clear, and `needles` in `expect-world:` checks them; examples/fdai.moon and tests/programs/dap_hold.moon. p66 doesn't show them: its ROD job's response is too near its limit for the 300 mct a DAP cycle. | stdlib | 1 | no |

Total about 40-48 pieces; the P66 milestone is about 25. The landing-radar gap stays even with simple guidance: the state vector from PDI is off by thousands of feet in altitude, and only the LR corrects it. [I]

**Is GTS trim needed?** The DPS gimbal moves only on trim commands (DECA, ch12 bits 9-12). [V] Without
them it stays where the scenario left it while the CoG moves as propellant burns, and the offset torque
falls on the RCS. [V for the wiring; I for the effect] The RCS can hold against it at a propellant cost,
with whole-cycle firings making the cost worse: acceptable for P66's two minutes from low gate, doubtful
for the twelve minutes from PDI. So GTS (a simple trim drive that walks the gimbal toward the side the
pitch and roll jets keep firing on, 1-2 pieces of 1b) comes before the full landing, not before P66. [I]
Whole-cycle firings hold attitude with a wider limit cycle and more RCS use. Measured (10c10, a 1 deg
deadband): the attitude stays within about 1 deg (1.2 stated in the tests), and a single firing is
the limit cycle's rate step, about 1 deg/s in yaw and 0.46 deg/s on a U or V pair, so the LM rocks
at up to 0.9 deg/s. Undisturbed it costs 6-9 jet-seconds a minute, 1-1.4 kg of RCS propellant;
with the CoG 2 cm and 1 cm off the thrust axis at hover, about 19 jet-seconds a minute, 3 kg, the
extra spent holding against the offset torque. [V: a 60 s run of the same law on the harness's
world, in t:10c10-minimal-dap-gap-1a's notes; over the same 9 s the rope's own runs use 15-25% less
than it] So P66's two minutes cost 2-6 kg of RCS propellant without T6 or GTS, of the about 290 kg
the LM carries. [I] The DAP's run takes 33 ms of its 100 ms, all of it with interrupts off, and
is the program's longest inhibited stretch. [V, the load report]

GTS, measured (10e1, examples/trim.moon's law: net pitch and roll firings over a 2 s window, a drive
of half what a firing is worth at the thrust, about 4 cycles a firing at hover's 12 kN and 1.2 at
40 kN): at hover with the CoG 2 cm and 1 cm off, 3.8 jet-seconds in 30 s against 9.7 untrimmed, the
gimbal within 0.1 deg of the 0.38 and -0.77 deg that trim it; over 9 s, 1.9 against 2.8. At 40 kN and
15 t, as from PDI, with the CoG 1 cm and 0.5 cm off, 8.6 jet-seconds in 30 s and the gimbal on its
trim; with 2 cm and 1 cm off there the attitude diverges past 8 deg, trimmed or not: the offset
torque then is more than whole-cycle U and V firings hold on 15 t before the gimbal, at 0.2 deg/s,
catches up. So from PDI the trim must start at the scenario's gimbal angles, or the DAP needs T6 or
the P axis's help. [V: harness runs, t:10e1-rest-dap-gts-trim] The trim costs the DAP 687 mct a run
(2840 to 3527), too much for p66, whose SERVICER wake bound has a few thousand mct to spare. p66
trims with a cheaper law instead (10d5): the DAP only counts its U and V firings (50 mct a run),
and LRREAD, once a second, drives the gimbal 0.2 deg toward the side they net to. With the CoG
3.6 cm off and moving with the fuel, its jets fire for 16-18 s against 33-43 untrimmed
(`p66_trims_an_off_axis_cog`); on the axis it leaves the gimbal at 0. [V: harness runs, t:10d5-gts-trim-p66-hold]

**Known costs that may bite** (from 9a's list): erasable (582 words, E0818), fixed memory 3-4× Luminary
before 8d, and select's INHINT (5b-sel). A select now steps its rows with interrupts on between
steps, so a T5 task waits for at most one interrupts-off stretch (under 28.9 ms, by the Rupt Lock check) or
one other handler's run: 10c8 measured its worst lateness at 2.5 ms over 9 selects, against
30.4 ms, the longest of either in that program (programs.rs, `the_t5_task_waits_for_at_most_one_interrupts_off_stretch`).
[V] The load check bounds the T5 task's response the same way: one wait, the longest stretch or
other handler's run (T5RUPT is above every interrupt but T6RUPT's stub), then its run, so an
autopilot that runs beside program selects passes it (`t5_select_late.moon`; `err_t5_select_miss.moon`
truly misses). [V] In p66's flight to touchdown (10c14), its three selects run with interrupts off
for at most 441 mct (5.2 ms), and the DAP's 100 ms cycle runs at most 351 mct (4.1 ms) late, against
the test build's longest stretch, 1428 mct (programs.rs, `p66_selects_hold_the_dap_at_most_one_stretch`). [V]

## 4. Tools

### A rope `.bin` from the toolchain
- `moonshot build p66.moon --rope Moonshot.bin` assembles with yaYUL by the path `run` uses and writes
  the standard yaYUL `.bin` (36 banks of 02000 words, two bytes a word, no parity) and the listing
  beside it (`Moonshot.lst`), whose symbol table the generator reads. A test checks the file against
  the rope the harness runs, byte for byte (`crates/moonshot/tests/rope.rs`). A `--hardware` (parity)
  build isn't needed: NASSP checks parity only if the file has parity bits. [V]

### A generator for the scenario's AGC block
The scenario's LM AGC block (`apolloguidance.cpp` SaveState/LoadState) is text: [V]
- `EMEM%04o <value>`: octal address = E-bank × 0400 + offset (banks 0-7), octal value. Only non-zero
  words are written, plus Z (`EMEM0005`) always. The Apollo 11 PDI T-15m scenario's LM has 1511 of
  them.
- `VICHAN%03d` / `OCHAN%03d`: the channel number is decimal (VICHAN024-027 are channels 030-033), and
  so is the value, stored inverted as the engine holds it.
- `STATE` (a bitfield: Reset, isFirstTimestep, ExtraCode, AllowInterrupt, InIsr,
  SubstituteInstruction, PendFlag, PendDelay (3 bits), ExtraDelay (3), DownruptTimeValid, PadLoaded,
  then yaAGC's watchdog, standby, parity and trap flags), `STATE2` (radar gate counter), `NEXTZ`,
  `IDXV`, `VOC7` (the superbank), `VINTnnn` (interrupt requests; 000 is the one in progress),
  `SCALERCOUNTER`, `CRCOUNT`, `V10CHAN` (the DSKY relay rows), `ONAME`, `PROGALARM` and more.

`moonshot scenario` is the generator (gap 9): [V, `crates/moonshot/tests/scenario.rs`]

```
moonshot scenario examples/pad_load.moon --from "Apollo 11 - 10 - PDI T-15m.scn" -o Moonshot.scn \
    --pad REFSMMAT=refsmmat --pad nav.position=lm.position --pad nav.velocity=lm.velocity \
    --pad nav.at=lm.time --pad site=site --pad TLAND=tland
```

Each `--pad` names a pad var, or a part of one, and the Luminary quantity it loads from. Every number
of the program's pad (`moonshot report`'s pad lines) must come from one quantity, and each quantity
must fill the whole part it's given. It reads the LM (the vessel of class `ProjectApollo/LEM`) and
changes only its `APOLLONO`, to `Moonshot`, and its AGC block, which it leaves as a GOJAM would:
1. `EMEM`: every Luminary word is dropped but the hardware counters: TIME2 to CDUZ (024-034, the CDUs
   matching the IMU's gimbals) and the PIPAs (037-041). `EMEM0005 4000`, so the program starts as
   from a GOJAM. No word names a restart (REDOCTR), so the run starts fresh.
2. The pad load is written at the program's addresses, every word of it, zeros too, in the program's
   scales and units. Each number is converted exactly from the Luminary words and rounded once; one
   out of its type's range is an error.
3. `NEXTZ 2048` (04000); `IDXV`, `STATE2`, `VOC7` and every `VINT` 0; in `STATE`, ExtraCode, InIsr to
   DownruptTimeValid, ParityFail and TookBZF to Trap32 cleared, AllowInterrupt set.
4. The channels a GOJAM zeroes (5, 6, 010-014, 034, 035) lose their `VICHAN` and `OCHAN` lines, and so
   does channel 7's `VICHAN` (the program sets its superbank); channel 033 gets bit 11 (the AGC
   warning) set, as a GOJAM sets it. Every other `VICHAN`, `OCHAN` and line stays.

The Luminary quantities, from Luminary099's symbol table (scales from its erasable assignments and
INTEGRATION INITIALIZATION): [V the symbol table; `luminary_symbols_are_where_the_docs_say`]

| Quantity | Luminary words | Scale (moon; earth) | Unit |
|---|---|---|---|
| `refsmmat` | REFSMMAT E3,1733: 9 dp, rows in order | B1 | none |
| `lm.position` | RCVLEM E3,1660 + DELTALEM E3,1644 (3 dp each) | B27 + B18; B29 + B22 | m |
| `lm.velocity` | VCVLEM E3,1666 + NUVLEM E3,1652 | B5 + B−1; B7 + B3 | m/cs |
| `lm.time` | TETLEM E3,1642, the state vector's time | B28 | cs |
| `site` | RLS E4,1422: 3 dp, moon-fixed | B27 | m |
| `tland` | TLAND E5,1400 | B28 | cs |

The LM's permanent state vector is a conic (RCV, VCV) plus a deviation (DELTA, NUV), both at TET;
MOONFLAG (FLAGWRD0, 074, bit 12) says which body it is about, and so which scales apply. RN, VN and
PIPTIME are SERVICER's and stale before ignition, so they aren't used. The times are on the
computer's clock (TIME2/TIME1, kept), which `$clock::now()` reads, so they need no offset. The
Apollo 11 PDI T-15m scenario decodes to a unit REFSMMAT, |r| = 1783.11 km, |v| = 1666.56 m/s, |RLS|
= 1735.418 km and TLAND 26.4 minutes after the clock. [V]

The symbol table comes from `scripts/install-agc-tools.sh`, which assembles Virtual AGC's Luminary099
(the pinned commit) with the tools it builds and keeps the listing as `.agc-tools/bin/Luminary099.lst`;
`--luminary FILE` or `MOONSHOT_LUMINARY` names another. That source is NASSP's rope:
`Config/ProjectApollo/Luminary099.bin` differs from yaYUL's only in bit 0 of the low bytes, the
parity bits, so the addresses hold for NASSP's scenarios. [V NASSP a38b8bfc against virtualagc
0cfe36b]

The test, on the Mac (`crates/moonshot/tests/scenario.rs`): a synthetic scenario in Luminary's layout
and scales (NASSP's data is GPL and not in the repo) goes through the CLI; the test checks the block
by the rules above, pokes its `EMEM` lines into the harness's yaAGC, runs examples/pad_load.moon and
checks it reads back its pad and the clock. With `MOONSHOT_NASSP_SCENARIO` naming a real scenario
(checked on Apollo 11's PDI T-15m), the same checks run on it. [V]

### Run checklist: a Windows VM on the Mac
Untested end to end; each step is [I] unless marked.
1. A Windows VM on the Mac (UTM, VMware Fusion or Parallels; Windows 11 on Arm runs 32-bit x86 programs
   through emulation). Orbiter 2016 needs Direct3D: enable 3D acceleration.
2. Install Orbiter 2016, then NASSP V8.0 (`Project-Apollo-NASSP-V8.0.zip` from the GitHub release,
   unzipped over Orbiter) and the Orbiter 2016 textures it lists. [V the release exists]
3. Fly the stock Apollo 11 PDI scenario once under Luminary099, to know the VM is fast enough (the
   AGC is about 85 000 steps a second of sim time).
4. Copy in our files:
   - `Moonshot.bin` → `Config/ProjectApollo/`;
   - `Moonshot.cfg` (a copy of `Missions/ProjectApollo/Apollo 11.cfg` with `LGCVersion=Moonshot`) →
     `Missions/ProjectApollo/`;
   - the generated scenario → `Scenarios/Project Apollo/`. [V for the paths]
5. Launch it. Check, in order:
   - no restart storm: PROG light off, and no lit RESTART;
   - the DSKY shows what the program displays;
   - the FDAI holds attitude (DAP);
   - the throttle answers (DPS thrust on the panel);
   - the radar tape moves.
6. Save the scenario on exit and diff its AGC block against our listing, to see the state the rope
   reached.
7. A missing or misnamed rope fails silently: an AGC that does nothing means check step 4 first. [V]

## 5. The flyability rule

**Rule.** A flight program touches hardware only through stdlib hardware modules, and those use
Luminary's real channels, counters and interrupts, with the bit meanings and scales of section 2. A
test's world (the simulated LM) lives outside the program, or in code a flight build leaves out. Then
the rope that passes the tests on yaAGC is the rope that flies in NASSP.

What holds today [V]:
- `$pipa::read` (PIPAX-Z, 037-041), `$imu::cdus` and `task_cdus` (CDUX-Z, 032-034), `$dps` (THRUST 055 with ch14
  bit 4, engine on/off on ch11 bits 13/14) and `$lm` (ATT HOLD on inverted ch31 bit 13, the ROD switch
  on ch16 bits 6/7 through KEYRUPT2) all use Luminary's addresses and bits.
- The harness's `input:` lines and `inject 16` match what NASSP does for ch16 (KEYRUPT2) and ch31
  (yaAGC patch 0020).
- `examples/p66.moon` has no test world in the rope: it flies the harness's world (gap 7), and its
  test checks the LM's end state with `expect-world:`.
- `examples/p66.moon` has no test code in the rope either: its test is p66.test.moon, built in only
  by `--test`, and its flight build has none of `$tests`' words and no CHECK job (gap 6). A program
  whose jobs all end selects P00, so PROG shows 00 and the DSKY takes keys. [V]

What breaks it today:
1. **The harness's yaAGC differs from NASSP's.** It drains THRUST and ALTM only in a run with a world (p66
   has one). [V] A rope tuned to the one may misbehave on the other. Fix: gap 7. (RADARUPT
   matches: patch 0028.)
2. **The fresh start keys on REDOCTR, not ch33 bit 14.** That is fine for NASSP, because the generator
   leaves REDOCTR at 0. A scenario saved by NASSP mid-run and reloaded is a restart, not a fresh start,
   which is correct. [V for our code; I for NASSP]

Keep it true: every new hardware module names the Luminary symbol, channel and bit it uses, with
the scale, and a reviewer checks it against section 2.
