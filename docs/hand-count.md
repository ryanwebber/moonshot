# A hand count of the 16.5 report

Checkpoint F asks that the report for semantics 16.5 show numbers a hand count of the generated
listing agrees with. This is that count, for `tests/programs/ex16_5.moon` (16.5 in full: the job
ROD_GUIDANCE, the task READ_RADAR, the DSKY, END), built with

```bash
moonshot build tests/programs/ex16_5.moon -o ex16_5.agc
moonshot report tests/programs/ex16_5.moon
```

Each instruction is counted at its AGC time: 1 MCT for `TC`, `TCF`, `EXTEND`, `INHINT`,
`RELINT`; 2 for `CA`, `CS`, `TS`, `XCH`, `AD`, `SU`, `INDEX`, `MASK`, `CCS`, `DOUBLE`, `COM`,
`WRITE`, `ROR`; 3 for `DCA`, `DXCH`; `BZF`/`BZMF` 1 taken and 2 falling through; `TC Q` and
`TC L` 2 (a `TC` to a register takes a second cycle). 1 cs is 853⅓ MCT. The compiled code is
counted from the listing; the runtime's routines from their source in `runtime/`; a declared
interface cost (`runtime/interface.moon`) is checked against yaAGC by
`crates/harness/tests/costs.rs`, and the count checks the declared figure is at least the path.

## What the count found

The count agreed with the report everywhere but one place: **SLEEPJOB and T3RUPT undercounted
SETT3's folded wrap.** When a sleep or a T3RUPT sets TIME3 for an entry due past TIME3's wrap
(`SETT3HI` to `SETT3NEG`), the path is about 20 MCT longer than the ones costs.rs measured.
costs.rs now has a wrapped variant of each (`E list, wrapped`, `not due, wrapped`); they failed
at the figures before them, and the declared costs are now the worst they measure: SLEEPJOB's base 185
and T3RUPT's run 175.

One gap the count saw and no test can yet show: with no task in the program, SLEEPJOB's worst
path is 12 MCT above its declared cost. Every program costs.rs builds has a task, so the case is
never measured; a program with waits and no tasks could undercount a sleep by 12.

## The pieces

### The dispatch: 446 = 146 + 60 × 5 jobs

From `CHJREL` (`runtime/sched/sched.agc`) with no select pending: `INHINT`, `CCS SELPEND`, the
superbank and bank switch into bank 42 (`JOBPARK0`) and `CHANJOB1`'s clears, 23. Each job row
that is ready and the best so far costs 60 (the word test 9, `SLOTOF` 19 with its `TC`, the
sleep test 6, the priority test 8, taking it 10, the loop's step 8); the last row's step takes its
`BZF`, 58. Then the best row's setup to its start-or-resume test, 35, and the start, the dearer
of the two ways in: the test's `BZF` taken 1, `JOBVAC` 11, `JOBIN` 20 (a 6-word slot), the start word 7, `CHJGO` 6,
`RESUMEAT` 34, `RELINT`, `TCF` and `SUPDXCHZ` 11, 90 in all (the resume is 39). So 23 + 5 × 60
− 2 + 35 + 90 = 446. A job that interprets adds 67 (the 59-word slot's copies in `JOBIN`, 58,
and `JOBVAC`'s push-down reset, 9), which no job here does.

### rod_hold's pass: 1098

The report: `dispatch 446 + 71 + AGREE 20 + 13 + LIMIT 13 + 41 + ALARM 49 + 8 + LIMIT 13 + 21 +
LIMIT 13 + 32 + LIMIT 13 + 71 + SETTHRST 53 + 6 + CLOCKNOW 7 + 21 + AGREE 20 + 4 + OWNWORD 21 +
2 + SAVE 54 + 15 + SWRETURN 42 + OWNWORD 29`. The compiled pieces between the calls, counted
from the listing on the worst path, sum to 305; the runtime's to 347 (each routine counted from
its source: `AGREE` 20, `LIMIT` 13, `ALARM` 49, `SETTHRST` 53, `CLOCKNOW` 7, `OWNWORD` 21 and 29
where it leaves, `SAVE` 54, `SWRETURN` 42). 446 + 305 + 347 = 1098, to the MCT.

### ROD_GUIDANCE's wake: 1857

From the wake's dispatch to the next sleep: the dispatch 446, the wait state's arm and save 147,
`rod_hold.then.elapsed` 157, rod_hold without its dispatch and with `OWNWORD`'s return instead
of its leave 646, 6 to the call, and `SLEEPJOB` 455 (185 + 54 × 5 timer entries, each a job
entry due with it). 1857, as the report's `1857 mct a wake`.

### READ_RADAR's run: 438, and 842 at its own step

`8 + TASKNEXT 217 + 93 + SAVE 54 + 15 + TASKAGN 8 + SWRETURN 42 + 1`. The 8 is the copy of
`samples` and the `DCA` before `TASKNEXT`. The 93 is the far call into `velocity_z` and back, 7
and 7, `CAF` 2, and `velocity_z` itself, 77 on its dearest static path (both range tests falling
through; the `TS` overflow skip to `LIMIT` and `CHKFAIL` is pruned, as the report says). The 15
is the save routine's copy back. `TASKNEXT` is declared 25 + 48 a step: counted by hand, its
path at 1 to 6 steps is 73, 112, 151, 190, 212 and 216, each within the declared 73, 121, 169,
217, 265 and 313.

The load and the response take READ_RADAR at 1 step (`TASKNEXT k=1`, 73): 294 of its own, with
T3RUPT's run 175 and a due task's 163 + 42 × 5 timers, 373: 842, the report's `842 mct every 10
cs`.

### The load: P66 at 65.2% of 85%

The shares, at 8533⅓ MCT in 10 cs, each shown rounded up to a tenth:

- READ_RADAR: 842 / 8533 = 9.87%, shown 9.9%.
- ROD_GUIDANCE: each wake is its activation less the dispatch it counts once, two switches of
  `CHANG1` 72 plus the dispatch, and T3RUPT's run with a due wake, 175 + 64: (1857 − 446 + 2 ×
  518 + 239) / 17067 = 2686 / 17067 = 15.74%, shown 15.8%.
- Interrupts: T4RUPT's `pass` 69 each 2 cs, `send`'s 95 more each 4 cs and `cost`'s 99 more each
  12 cs (7.79%), T5RUPT 54 each 10 cs (0.63%), DOWNRUPT 86 each 2 cs (5.04%), the four
  counters' cycles (0.47%):
  13.93%, shown 14.0%.
- At interrupt level: 13.93 + 9.87 + ROD_GUIDANCE's wake in T3RUPT, 239 / 17067 = 1.40: 25.20%,
  shown 25.3%.
- The declared background, 15%.

DSKY's 10.6% is pinball's declared costs at the keys' and lights' rates; it isn't counted here.
The rest sum to 54.54%, so the report's 65.2% puts DSKY between 10.56% and 10.66%, which 10.6%
is.

### READ_RADAR's response: 4050 within 10 cs

The least `w` with `w = blocking + own + interrupts(w) + 15% w`, in thirds of an MCT, at w =
4050 MCT (4.75 cs):

| Term | MCT |
| --- | --- |
| blocking, the longest interrupts-off stretch | 1168 |
| its own run, with T3RUPT and its entry | 842 |
| two job wakes due in the window (ROD_GUIDANCE's, END's), 239 each | 478 |
| T4RUPT: 3 passes of 69, 2 sends' 95 more, one tick's 99 more | 496 |
| T5RUPT, once | 54 |
| DOWNRUPT, 3 × 86 | 258 |
| the stub, once | 125 |
| the counters: 5 cs × 4, and TIME2 once | 21 |
| background, 15% of 4050, rounded up in thirds | 608 (1823 thirds) |
| **sum** | **4050** |

### ROD_GUIDANCE's wake response: 12622 within 25 cs

ROD_GUIDANCE is the highest priority, so no job preempts it. At w = 12622 MCT (14.79 cs):

| Term | MCT |
| --- | --- |
| a lower job running to its switch point: DSKY's run, 4079, and the switch, 518 | 4597 |
| its own wake activation | 1857 |
| READ_RADAR, 2 runs × 842 | 1684 |
| two job wakes due, 239 each | 478 |
| T4RUPT: 8 passes of 69, 4 sends' 95 more, two ticks' 99 more | 1130 |
| T5RUPT, 2 × 54 | 108 |
| DOWNRUPT, 8 × 86 | 688 |
| the stub, once | 125 |
| the counters: 15 cs × 4, and TIME2 once | 61 |
| background, 15% of 12622, rounded up in thirds | 1894 (5680 thirds) |
| **sum** | **12622** |

DSKY's run, 4079, is the compiler's longest way between two of its switch points; DSKY.show's
pass, counted as the others are, is 4081 with the 2 its leave adds after the switch point.

## Keeping it true

The figures above are the report's at the commit that added this page; a change to a runtime
routine or an interface cost moves them. What keeps them honest without a recount: costs.rs
checks each declared cost against yaAGC, `crates/compiler/src/analysis/wcet/tests.rs` and
`load/tests.rs` check the compiler's sums against hand formulas on small programs, and every
program run checks measured ≤ static for each segment it reaches (`moonshot::timing::check`).
