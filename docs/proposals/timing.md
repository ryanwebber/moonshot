# Proposal: worst-case execution time on LIR, checked on yaAGC

Status: **draft, 30 Dec 2026, for review** (t:5a-wcet-per-task-job). Phase 5, step 5a
(docs/implementation-plan.md): WCET per task, job segment and runtime routine, and the harness
check that measured ≤ static. `@budget`, `@period`, `@deadline`, the load check and response
time are 5b; the full timing report is 5c. This note is what 5a builds; semantics 12.1 and 12.5
say what it is for.

## 1. What 5a computes

All in MCT, on the final LIR (after banking, so far transfers are instructions like any other):

| Measure | From | To | Who uses it |
|---|---|---|---|
| **job segment**, per job's copy of each state | the state's entry | its `goto`, `done`, `exit` or abort, through the save | 5b's load and response time; `@budget` on a state |
| **task run**, per task | its entry, from T3RUPT | `TASKOVER` or `TASKEND`, through its end save | load; the blocking every job and interrupt sees |
| **sub**, per instance | entry | `RETURN` | the report only: a sub's cost is part of its callers' |
| **inhibited stretch**, per `INHINT` in compiled code | `INHINT` | the `RELINT` (or the routine that releases) | 5b's blocking term |
| **runtime routine**, per entry of the interface | the calling `TC` | the instruction after the calling sequence | every measure above, and the report's trusted list |

A job segment is CPU time charged to the job: the time other jobs run after a yield isn't in it,
the yield's own part (saving and restoring the job) is. Interrupts aren't in it either; 5b adds
them as interference.

## 2. The model

### 2.1 The graph

One graph per program, of instructions, built from LIR with the rules the overlay verifier
already follows (verify/overlay.rs `Graph::build`), moved into one module both use,
`lir::flow`: fall-through; `TCF`, `BZF`, `BZMF` to labels; the skips of `TS` (unless `Fits`) and
`CCS` (`skips`, with `NEWJOB` and request words never negative); `TC` of a sub to a copy of the
sub for that call, which returns to that call only; `TC SAVE` after `CAF` of a CADR into its
routine, and `TCF SWRETURN` back past the call; an exit's `INDEX`ed table to each routine in its
own copy, and `TCF RESUMEGO` to the point that routine committed; the runtime's other routines as
calls that return past their inline words, or don't return. A stray skip, a label that isn't
there, a jump into data: the verifier refuses them today, and WCET relies on that.

One edge rule differs: a `BZF` or `BZMF` that falls through costs the hardware one MCT more than
yaAGC charges (agc/isa.rs). WCET charges it, so the bound holds for the real AGC and stays ≥ what
yaAGC measures. Every other instruction costs `Op::cost`.

Subs get a copy per call, as in the verifier. A sub with no point inside (2.2) costs the same
from every caller, so its longest path is worked out once and reused; only subs with a yield,
an `INHINT` or a runtime call inside are walked per copy.

### 2.2 Points and pieces

A **point** is a place in compiled code where the analysis starts or stops counting, and where
the harness marks the run (section 5):

```rust
enum PointKind {
    Entry,                       // a state's, a task's or a sub's first instruction
    Call(rt::Symbol),            // a TC or TCF into the runtime (CHANG1, SAVE, SLEEPJOB, ENDOFJOB…)
    Return(rt::Symbol),          // the instruction after its calling sequence, if it returns
    SaveEntry, SaveEnd,          // a save routine's first instruction, its TCF SWRETURN
    Inhibit, Release,            // an INHINT; the instruction after a RELINT
}
struct Point { instance: InstanceId, item: usize, kind: PointKind }
```

A **piece** is compiled code between two points: every path from point `p` that reaches no other
point first, ending at point `q`. The analysis gives `piece(p, q)`, the longest such path, for each
pair a path joins. Pieces contain no runtime code: a runtime call is two points, and its cost is
the interface's (section 3). Every measure in section 1 is a longest path through pieces and
declared runtime costs, from its start point to its end points.

### 2.3 Loops

Every loop in compiled code is a MIR `for` or `while … bound N`, and each has a constant bound
(semantics 4). MIR building records it, and lowering hands it on, as data:

```rust
struct LoopBound { head: Label, back_edges: u32 }   // in LirBody.loops: hi - lo for a for, N for a while
```

The analysis finds back edges itself (dominators from each entry) and requires the head of each
to have a `LoopBound`. One without is a compiler bug, reported as a verifier error, as is an
irreducible loop. Then, innermost first, a loop with head `h` and bound `n` becomes one node:
reaching an exit `x` (or a point inside it) costs `n × iter + path(h → x)`, where `iter` is the
longest path from `h` round to `h` with inner loops already collapsed. A path that starts inside
the loop (a piece from a yield at its head) is counted as entering it, with `n` iterations to go.
Conservative, and simple enough to explain in a message: "8 times round at 41 MCT, then 12".

Every other cycle in the graph goes through a point: a state's `goto` to itself enters its own
entry, a wait's sleep is `TC SLEEPJOB`. So pieces never go round one.

### 2.4 Saves, exits and banks

- **A save** is `INHINT; TC OWNWORD; CAF; TC SAVE; …; RELINT`: points at the `INHINT`, at each
  call and return, and at the routine's entry and `SWRETURN`. The routine's own code is pieces,
  the `SAVE` wrapper is the interface's two costs, in (to the routine) and out (from
  `SWRETURN`), and the requests it makes (`JOBSTART`, `TASKARM`…) are runtime calls with their
  declared costs.
- **An exit through a table** enters every routine of the table, one copy each, so its segment
  is the worst of its sites' routines; `TCF RESUMEGO` is a call that ends the segment.
- **Banked calls**: banking puts the far transfer (`DCA` pair, `DXCH FBANK`, and the return's
  `DXCH`) into the LIR before WCET runs, so they're counted as written. A body placement moved
  into another bank costs what its new transfers cost, and the report shows it.

### 2.5 How measures compose

- **Job segment** of state `S`: the longest path from `S`'s entry to a point that leaves it: the
  `TCF` into the next state's entry, `TCF ENDOFJOB`, `TCF RESUMEGO`, `TCF ABTGO`, `TC BAILOUT`,
  or `TC CHKFAIL` when the job's `on_error` doesn't continue. A yield at the entry or a loop head
  (`CCS NEWJOB; TC CHANG1`) takes either path: on, or through `CHANG1` at the job's own part of
  it. `goto wait(…)` ends at the wait state's entry; the wait state is a segment of its own, to
  its `TC SLEEPJOB`.
- **Task run**: from its entry to `TCF TASKOVER` or `TCF TASKEND`, through `TASKNEXT` and its end
  save at their declared costs. T3RUPT's way in and `RESUME` are the runtime's (section 3).
- **Inhibited stretch**: from an `INHINT` to the next `Release` point, or a call that releases
  (`SLEEPJOB`, `ALARM`, `CHKFAIL`, `RESUMEGO`), with the runtime's part at its declared
  inhibited cost. A task's whole run is inhibited, with T3RUPT's way in and out.

## 3. The runtime's costs

Every routine compiled code calls gets an entry in `runtime/interface.moon` with a `cost`. Today
only five have one, and the scheduler's routines aren't in the file at all: 5a adds them
(`CHANG1`, `OWNWORD`, `JOBSTART`, `JOBSTOP`, `JOBWAKE`, `TASKARM`, `TASKAT`, `TASKDSRM`,
`TASKNEXT`, `SLEEPJOB`, `SELECTP`, `SWRETURN`, `RESUMEGO`…). A cost is either fixed or grows with
a table the compiler sizes:

```moonshot
extern fn $runtime::task_arm(t: time, task: int) {
    label: "TASKARM", cost: 38mct + 11mct * timers, ...   // a walk of the timer list
}
```

```rust
struct Cost { base: Mct, per: Option<(Quantity, Mct)> }
enum Quantity { Jobs, Tasks, Timers /* jobs + tasks: entries on the list */ }
```

The compiler knows each quantity for the program, so every call has a number. Routines that
leave the job (`CHANG1`, `SLEEPJOB`, `JOBSLEEP`, `ENDOFJOB`, `TASKOVER`, `RESUMEGO`) declare
their cost up to the runtime label where the job is off the CPU (`until: "CHJLOOP"`), and the way
back in (`CHJSTART`, `RESUMEAT` to the job's `LOC`) is declared once, as `$runtime::dispatch`.
`SAVE` declares two, in and out. Each routine that inhibits declares its inhibited part too.
T3RUPT's dispatch of a task and `RESUME` are entries of their own.

These numbers are **trusted**: the compiler can't check them, so the report lists every one a
program uses. Two tests keep them honest:
- `the_interface_matches_the_runtime` grows to measure each routine at its worst case, a program
  in tests/runtime/ that fills the list to the quantity, at three sizes: measured ≤ declared at
  each, and equal at the worst, so a declaration that is too high is caught too;
- every run checks every call it makes (section 5): measured ≤ declared.

## 4. What it can't bound

| Case | What happens |
|---|---|
| a back edge with no `LoopBound` (a lowering bug) | verifier error, as an internal error: no build |
| an irreducible loop | the same |
| `@asm` that jumps backwards | can't happen yet (single-instruction `@asm`); when blocks come, E-code: a loop in `@asm` needs `@budget`, which is trusted (semantics 13) |
| a runtime routine with no `cost` that compiled code calls | the build fails (interface error), and the interface test names it |
| interpretive code | none yet; phase 6 adds the interpreter's cost table |
| the time other jobs and interrupts take | not WCET: 5b's response time |
| counter increments (PIPA, CDU, radar) | not WCET: `@background` (5b) |
| a restart's own cost (`GOPROG` to the job resuming) | runtime, declared as one entry (docs/runtime.md 7 puts it near 1440 MCT with seven tasks); reported, not checked per run |

Nothing else is unbounded: there's no recursion (E0105), no unbounded loop in the language, and
every cycle across segments goes through a point.

## 5. What the harness measures

### 5.1 Marks in yaAGC

A new patch, `0018-marks.patch`:
- `mark ADDR` (as `break` takes it, bank and address) marks an instruction. Arriving at a marked
  instruction appends `M cycle timers isr Z BB` to the I/O log and goes on: no stop, no round
  trip. A table of 64K flags, indexed as `Place` is, so the cost is one load an instruction.
- an **ISR counter**: the MCTs since start spent in interrupts, from the RUPT sequence through
  `RESUME`, less the timers'. `info cycles` prints it too. `reset` clears marks and the counter.

Its test: a job loop with T3RUPT and T5RUPT firing through it measures the same job time as the
loop without them.

### 5.2 Matching a mark to a point

The compiler hands the harness a **timing map** with the build: each point as its instance's entry
label and a word offset from it (emit knows both), with its `PointId`, and the static tables. The
harness looks the entry labels up in the listing's symbol table, as it does for breakpoints, and
marks every point and the runtime labels of section 3.

A run's marks split it into intervals, each from one mark to the next. An interval belongs to the
context of the mark that starts it: a job (from the instance's root) if `isr` didn't change at
the mark, the interrupt otherwise. A job interval's time is `Δcycle − Δtimers − Δisr`; an
interrupt's, `Δcycle − Δtimers`. Then per run:
1. **pieces**: each interval from point `p` to point `q` in compiled code: `(p, q)` must be a
   pair the analysis has, and its time ≤ `piece(p, q)`. A pair it doesn't have means the graph
   missed a path, and fails the test like an overrun.
2. **runtime calls**: each `Call` to its `Return` (or to its `until` label), ≤ the declared cost
   with the program's quantities.
3. **segments, task runs, stretches**: the sum of a context's intervals from the start point to
   the end point, ≤ the static measure. A stretch must also show `Δisr = 0`: interrupts really
   were off.

Each failure names the segment, the two points with their source spans, measured and static.
Runs after a GOJAM in a sweep aren't marked: they check restarts, and an interrupted piece
measures nothing. The sweep's undisturbed run and every ordinary program run are.

### 5.3 What no test reached

Each program run writes the segments and pieces it reached to `target/tmp/timing/<name>.txt`,
and `scripts/timing-coverage.sh` lists, across them, every segment of every tested program no run
reached (with `jq`, from `moonshot report --json`'s segment list). The report shows the static
side only; reaching is a property of the tests, not the build.

### 5.4 The cost to the test run

The analysis is linear in the graph's size, with subs that have no point counted once. Marks
cost yaAGC a table load an instruction, and the harness parses a few hundred lines a run. I
expect under a second on the default run (~24 s) and a few seconds on the full sweep (~2 min);
I'll measure both before publishing, and move the check off the hot path if it's more.

## 6. The types

```rust
pub struct Mct(u32);                                // agc: Add, Mul<u32>, Display "41 mct (0.48 ms)"
pub struct PointId(u32);                            // index into Timing.points
pub struct SegmentId(u32);
pub enum SegmentKind { State { root: Row }, Task(TaskRow), Sub, Inhibited }
pub struct Segment { kind: SegmentKind, instance: InstanceId, start: PointId, ends: Vec<PointId>, wcet: Mct, worst: Vec<PointId> }
pub struct Piece { from: PointId, to: PointId, wcet: Mct }
pub struct Timing { points: IndexVec<PointId, Point>, pieces: Vec<Piece>, segments: IndexVec<SegmentId, Segment>, runtime: Vec<(rt::Symbol, Cost)> }
```

`analysis::wcet::analyse(&Lir, &Interface) -> Result<Timing, Vec<VerifyError>>`; the harness
gets `Timing` and the map from `Compilation`, never by name. `worst` is the path's points, so the
report can say where the time goes.

## 7. The report

`moonshot report` gains a timing section (numbers illustrative):

```
timing (MCT; 1 MCT = 11.72 µs):
  job ROD_GUIDANCE
    state rod_hold        412 mct  (4.83 ms)   entry → save → wait
    state start            96 mct  (1.13 ms)
  task READ_RADAR          188 mct  (2.20 ms)   with TASKNEXT 49, end save 61
  longest inhibited        203 mct  (2.38 ms)   READ_RADAR's run
  subs: velocity_z 31, set_thrust 44
  runtime costs this program uses (trusted, measured by the_interface_matches_the_runtime):
    CHANG1 18 until CHJLOOP · OWNWORD 9 · SAVE 22 in, 11 out · TASKARM 38 + 11 × 7 timers · …
```

`--json` has the same, from the same struct.

## 8. Tests

- **Hand counts**: three programs, each a `.wcet` listing beside it written by hand from
  `--dump=lir` (straight line; a `for` and a `while` with a sub; ex16_5, for Checkpoint F): the
  report must match each number.
- **Mutations**, as the overlay's are (`Options::wcet_mutation`): undercount one instruction,
  drop a loop's multiplier, leave a sub's cost out, skip the extra MCT of a falling-through
  `BZF`, lower a runtime cost by one. Each must fail the measured ≤ static check on at least one
  tested program, and a test asserts that.
- **The interface**: section 3's worst-case measurements.
- examples/: `control_flow.moon` gets a `moonshot report` excerpt in its header comment showing
  the loop's bound in the timing section, and the README says how to see it.

## 9. Open questions for the review

1. **Pieces as the unit of the check.** Measuring every piece, as well as whole segments, checks
   paths a segment's total would hide (a short path under a long bound), and finds graph errors
   (a pair the analysis doesn't have). It costs a mark at every runtime call. I think it's worth
   it; the alternative is marks at segment ends only.
2. **Hardware or yaAGC costs.** I propose charging the hardware's extra MCT on a falling-through
   `BZF`/`BZMF`, so the bound is the AGC's. The alternative is yaAGC's numbers, exactly what the
   tests see, and a note that the hardware may run a few MCT longer.
3. **Runtime costs in `interface.moon`.** Moving the scheduler's routines into the interface
   file, with costs, makes the file the one place the compiler learns the runtime's timing, as
   architecture 8 says. Today the compiler knows them only as `agc::runtime::Symbol`.
