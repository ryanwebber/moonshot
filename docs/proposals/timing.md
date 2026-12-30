# Proposal: worst-case execution time on LIR, checked on yaAGC

Status: **draft 2, 30 Dec 2026, for re-review** (t:5a-wcet-per-task-job). Draft 1 (7d524e8) had a
three-agent review; section 10 lists what changed. Phase 5, step 5a (docs/implementation-plan.md):
WCET per task, job segment and runtime routine, and the harness check that measured ≤ static.
`@budget`, `@period`, `@deadline`, the load check and response time are 5b; the full timing report
is 5c. Semantics 12.1 and 12.5 say what it's for.

## 1. What 5a computes

Everything is in MCT, on the LIR the build emits: after banking, in the build mode the harness
runs, so far transfers are instructions like any other.

| Measure | From | To |
|---|---|---|
| **job segment**, per job's copy of each state | the state's entry, or the return of a routine that left the job (2.5) | a mark that ends it: the next state's entry, a routine that leaves the job, an abort |
| **task run**, per task | its entry, from T3RUPT | `TASKOVER` or `TASKEND`, through its end save |
| **sub**, per instance | entry | `RETURN` (report only: a sub is part of its callers) |
| **inhibited stretch**, per `INHINT` in compiled code | the `INHINT` | the first instruction where an interrupt can be taken again (2.5) |
| **runtime routine** and **interrupt**, per interface entry | declared (section 3) | declared |

A job segment is CPU time charged to the job. That includes the scheduler's work on its behalf: a
yield's way out and way back in, and the dispatch that starts or resumes it. Other jobs aren't in
it, and neither are interrupts: 5b adds those as interference.

There is **one cost model, the hardware's**:
- `Op::cost` charges a `BZF` or `BZMF` 2 MCT when it branches and 3 when it falls through, each
  with its `EXTEND`.
- yaAGC is patched (5.1) to charge the extra MCT on the path that falls through.
- Runtime costs are measured under that patch.
- The existing cost tests, and the five declared costs, move up to match.

## 2. The model

### 2.1 The graph

The graph is one instruction graph per program, built by `lir::flow`. That module is the overlay
verifier's graph builder (verify/overlay.rs `Graph::build`, `Builder::edges`, `skips`), moved out
in a refactor commit of its own before any WCET code, with typed edges:

```rust
enum Edge {
    Next,                     // fall through
    Jump,                     // TCF, BZF/BZMF taken, an exit table's INDEX
    Skip(u8),                 // TS's overflow skip (none if Fits), CCS's 1..4
    NotTaken,                 // BZF/BZMF falling through: +1 MCT
    Call(rt::Symbol),         // into the runtime: weighted by the interface (section 3)
    Restart,                  // OWNWORD's to_start: kept for the overlay verifier, ignored by WCET
}
```

These rules are the verifier's today:
- a sub gets a copy per call;
- `TC SAVE` after `CAF` of a CADR enters its routine, and `TCF SWRETURN` returns;
- an exit's `INDEX`ed table enters each routine in its own copy;
- a stray skip, a missing label or a jump into data is refused.

WCET reads the same graph, with its edge weights.

### 2.2 Marks

A **mark** is a place in compiled code that the harness logs and the analysis names. Static bounds
aren't built from marks: they're longest paths on the instruction graph (2.3). Marks exist so that
a run can be cut into intervals and each interval checked (section 5).

```rust
enum MarkKind {
    Entry,                    // a state's, an arm's, a task's or a sub's first instruction
    Call(rt::Symbol),         // the TC or TCF into the runtime
    Return(rt::Symbol),       // the instruction after the calling sequence (if the routine returns)
    SaveEntry,                // a save routine's first instruction
    SaveReturn,               // its TCF SWRETURN
    Inhibit,                  // an INHINT
    Release,                  // the first instruction that can take an interrupt after a RELINT
}
struct Mark { segment: SegmentId, item: usize, kind: MarkKind }
```

Conventions:
- **A mark fires on arrival.** It's logged when its instruction runs, before that instruction's
  cycles are charged.
- **A piece**, `piece(p, q)`, is the longest path from mark `p` to mark `q` that passes through no
  other mark. It counts `p`'s instruction and leaves out `q`'s.
- **An interface cost includes its calling `TC`.** A piece that ends at a `Call` mark doesn't
  count that `TC`; a piece that starts at a `Return` mark starts after the calling sequence.

A hand-counted test puts a `DV` (6 MCT) at `q` to show it's excluded. Pieces are derived after
the bounds, from the same graph, for the harness's table only.

### 2.3 Loops

Every loop in compiled code is a MIR `for` or `while … bound N`, and each has a constant bound. MIR
building records it, and lowering carries it to LIR as data:

```rust
struct LoopBound { head: BlockId, back_edges: u32 }   // mir::Body.loops: hi − lo for a for, N for a while
```

`mir::Body.loops` is the one record. `yields.rs` reads it to place its loop-head yields, and
lowering turns it into `LirBody.loops` (by `Label::Block`).

Verifier rules check each bound against the loop's shape, in MIR and again in LIR:
- the head dominates the body;
- there is one back edge;
- a top-tested `for` from lo to hi has exactly hi − lo back edges, and claiming hi − lo + 1 fails;
- a `while` has at most N.

`--dump=mir` and `--dump=lir` print the bounds, with a snapshot test.

WCET finds back edges itself, by dominators from each segment's start, with two exceptions:
- **an `Entry` is a sink.** A state's `goto` to itself ends the segment there, so it isn't a loop.
- **`Restart` edges are ignored.**

Each back edge's head must have a `LoopBound`. A back edge without one, or an irreducible loop, is
a verifier error (an internal error, no build).

Loops are collapsed on the instruction graph, innermost first:
- **Runtime calls inside a loop are weighted edges.** Examples: the yield `CCS NEWJOB; TC CHANG1`
  that yields.rs puts at a loop head when there's more than one job, `CHKFAIL`, `AGREE`, `LIMIT`,
  `CLOCKNOW`.
- **`INHINT`/`RELINT` and subs inside a loop collapse like any other code.**
- **The head and the loop's cost.** A loop with head `h` and bound `n` is entered once per
  arrival at `h`. Its head runs `n + 1` times, and its body `n` times. With `iter` the longest
  path `h → h` (inner loops already collapsed), leaving at `x` costs
  `n × iter + path(h → x)`, where `path(h → x)` includes the head's final visit.
- **A yield at the head is paid `n + 1` times.** Nested loops multiply.

The worst path is explained in the report as data, not prose. A `WorstStep` is a run of
instructions, or a loop with its count and `iter`, or a call with its cost. The report renders it
as "8 × 41 + 12, with CHANG1 9 times".

### 2.4 Saves, exits and banks

- **A save** is `INHINT; TC OWNWORD; DEC N; CAF CADR; TC SAVE; DEC N; …; RELINT`. In the graph:
  - `OWNWORD` is a `Call` edge at its declared cost;
  - `SAVE` is two weighted edges: `in`, from the `TC` to the routine's entry, and `out`, from
    `SWRETURN` to the instruction after the calling sequence;
  - the routine's own code is graph code;
  - its requests (`JOBSTART`, `TASKARM`, …) are `Call` edges.
- **An exit through a table** enters every routine of the table, one copy each, so its cost is the
  worst site's. `TCF RESUMEGO` is a `Call` edge for RESUMEGO's full path into the arm's entry,
  where the segment ends (the arm's entry is an `Entry`, so a sink).
- **Banked calls**: banking puts the far transfer (`DCA` pair, `DXCH FBANK`, the return's
  `DXCH`) into the LIR, so it's counted as written. The report shows a body placement's bank.

### 2.5 Where segments start and end

The interface says how each routine behaves (section 3). The compiler reads that, not a list of
symbols:
- **`yields`** (`CHANG1`): the routine comes back. Its edge weight is the routine's `path` plus
  `$runtime::dispatch`, and the segment goes on through it.
- **`leaves`** (`SLEEPJOB`, `ENDOFJOB`, `TASKOVER`, `TASKEND`, `BAILOUT`, `ABTGO`): the segment ends
  at the call, charged the routine's `path` up to where the job is off the CPU. If the routine
  returns (`SLEEPJOB`), its `Return` mark **starts a segment**, charged `dispatch` plus the
  longest path from there to its end. That segment is the code after a wait wakes:
  `INHINT; TC OWNWORD; INDEX; CAF; TC SAVE`, the worst save routine, `TCF RESUMEGO`, to the arm's
  entry.
- **`continues_to_entry`** (`RESUMEGO`): a call edge whose cost runs into the arm's entry; the
  segment ends there.
- `CHKFAIL` leaves the job when its `on_error` doesn't continue, and is an ordinary call when it
  does.

The measures, built from these rules:
- **A job segment** of state `S` is the longest path from its start to an end, with yields taken
  on whichever path costs more.
- **A task run** goes from its entry to `TCF TASKOVER` / `TCF TASKEND`, with `TASKNEXT` and its end
  save as calls. T3RUPT's way in and `RESUME` are an interrupt cost of their own (section 3).
- **An inhibited stretch** starts at an `INHINT` and ends at its `Release`.
  - `Release` isn't the instruction after `RELINT`. yaAGC takes no interrupt while A holds an
    overflow, so `Release` is the first instruction after `RELINT` where A can't overflow.
    `may_overflow` decides this, and moves to `lir::flow`.
  - A call can release instead: `SLEEPJOB`, `ALARM`, `CHKFAIL`, `RESUMEGO`, `CHANG1` (it releases
    only in dispatch), `ENDOFJOB`. Such a call is charged its declared `inhibited` cost, plus
    `dispatch.inhibited` when it goes through dispatch.
  - A task's whole run is inhibited, with T3RUPT's way in and out.
- **Too long for the hardware.** The report warns when a task run or a stretch exceeds the
  hardware's rupt lock (about 140 ms), which would cause a GOJAM.

## 3. The runtime's costs

### 3.1 A typed interface

The compiler parses `runtime/interface.moon` into a typed `Interface`, keyed by
`agc::runtime::Symbol`:
- this is in 5a's scope;
- it replaces the overlay verifier's `call(symbol)` table and the harness test's own reader;
- a symbol the compiler emits with no entry, or an entry with no `cost`, is an interface error, so
  there's no build.

```rust
struct Interface { entries: HashMap<rt::Symbol, Entry> }
struct Entry { label: rt::Symbol, behaviour: Behaviour, cost: RuntimeCost, /* contexts, pass, … */ }
enum Behaviour { Returns, Yields, Leaves { returns: bool }, ContinuesToEntry }
struct RuntimeCost { path: Cost, inhibited: Cost }             // inhibited ≤ path
struct Cost { base: Mct, terms: Vec<(Quantity, Mct)>, square: Option<(Quantity, Mct)> }
enum Quantity { Jobs, Tasks, Timers /* entries on the list: jobs + tasks */ }
pub struct Mct(u64);                                           // checked Add, Mul<u64>
```

`square` exists for the restart, which walks the timer list once per entry.

### 3.2 What the file declares (numbers illustrative)

```moonshot
extern fn $runtime::task_arm(t: time, task: int) {
    label: "TASKARM", contexts: [job, interrupt], interrupts: inhibited,
    cost: { path: 38mct + 11mct * timers, inhibited: path },
}

extern fn $runtime::yield() {
    label: "CHANG1", contexts: [job], yields,
    cost: { path: 23mct, inhibited: 21mct },       // the TC to the first arrival at CHANJOB
}

extern path $runtime::dispatch {
    from: "CHANJOB", to: "the dispatched job's next instruction",
    cost: { path: 31mct + 24mct * jobs, inhibited: 28mct + 24mct * jobs },
}

extern interrupt T3RUPT { cost: …, per_task: "TASKOVER" }
```

`extern path` and `extern interrupt` are the new forms:
- **`extern path`** names a stretch of runtime code that no instruction calls: dispatch, the
  restart (`GOPROG` to the first job's instruction, with its quadratic term), the abort's run
  (`ABTGO` to `ABTRUN`).
- **`extern interrupt`** declares an interrupt handler: from the RUPT sequence through `RESUME`.

Semantics 12.1 asks for every interrupt handler in the runtime, so 5a declares T3RUPT (the way in
and out; each task's run is its own measure), T4RUPT, T5RUPT, KEYRUPT1/2 and UPRUPT. T4RUPT is
Luminary's DSKY driver; its worst branch is chosen by hand and named in its test.

`JOBSLEEP` and `JOBWAKE` aren't called by compiled code, so they get no entries.

### 3.3 Where the scheduler's time goes

The cut is at `CHANJOB`, which isn't a loop head. Every MCT from one job's last instruction to the
next job's first falls in exactly one declared cost:
- **The leaving routine** (`CHANG1`, `SLEEPJOB`, `ENDOFJOB`/`OWNEND`) runs from its calling `TC`
  to its first arrival at `CHANJOB`.
- **`dispatch`** runs from `CHANJOB` to the dispatched job's first instruction. It covers:
  - `CHJLOOP`'s walk, a term per job;
  - one of the two ways out: `CHJSTART` (`RESUMEAT`, `RELINT`, `SUPDXCHZ`), or the way back in
    (`JOBIN`, `RELINT`, `DXCH LOC`, `SUPDXCHZ`).
- **`RESUMEGO`** never reaches `CHANJOB`. It's a call from its `TCF` to the arm's entry, through
  `RESUMEAT` and `SUPDXCHZ`.
- **Idle time** (`DUMMYJOB` through `IDLEGO`) is charged to nobody: it runs only when no job is
  ready.

### 3.4 Trusted, and tested

Interface costs are **trusted**, as are the range analysis's claims that prune edges: a `Fits` on
a `TS`, and a skip that's never taken. All of them go in `Report.trusted`, which the report lists.

Two tests keep the costs honest:
- **`the_interface_matches_the_runtime`** measures each entry at three sizes of each quantity,
  with worst-case inputs built on purpose:
  - `TASKARM` linking at the list's tail;
  - `TMRFOLD`'s longer branch;
  - `CHJLOOP` with every row ready and each one better than the last;
  - `dispatch` both ways out;
  - `SLEEPJOB` linking at the tail.

  At every size measured ≤ declared, and at the worst inputs they're equal, so an overestimate
  fails too.
- **Every program run checks every call it makes** (5.4).

## 4. What it can't bound

| Case | What happens |
|---|---|
| a back edge with no `LoopBound`, or a bound that doesn't match the loop's shape | verifier error (internal): no build |
| an irreducible loop | the same |
| a compiled-code call to a symbol with no interface entry or no cost | interface error: no build |
| `@asm` | single instructions only, so no loops; when blocks come, a loop in one needs `@budget` (trusted, semantics 13) |
| interpretive code | none yet; phase 6 adds the interpreter's cost table |
| other jobs' and interrupts' time; counter increments | not WCET: 5b's response time (increments are fixed interference, and those under `INHINT` go in the blocking term) |
| the restart, an abort's run | declared `extern path`s, listed; the harness doesn't check them per run (5.3) |
| a stretch that never releases (`TCF EXIT` at the program's end) | reported as "no release", not bounded |

Nothing else is unbounded: there's no recursion (E0105) and no unbounded loop in the language, and
a cycle between states goes through an `Entry`.

## 5. What the harness measures

### 5.1 The yaAGC patches

**0018: the not-taken `BZF`/`BZMF`.** An extra MCT goes on the falling-through path
(`ExtraDelay++`):
- it doesn't touch 0008's timer delta;
- the existing cost tests and the five declared costs move up to match;
- a unit test checks each instruction both ways.

**0019: marks.**
- **Commands.** `mark LABEL` takes a label from the listing's symbol table, as `break` does.
  `mark-file PATH` reads one label a line, because a verified build has a thousand or more marks
  (every `TC CHKFAIL` is a `Call`). Every command stays under 128 bytes.
- **Labels.** yaAGC can't break on an `EQUALS`, so emit writes a label at every mark
  (`M` and its id, up to 8 characters). The harness passes names, and doesn't parse the symbol
  table.
- **The table.** 64K flags, indexed as a `Place` is: one load an instruction.
- **The log line.** Arriving at a marked instruction appends one line to the I/O log and goes on,
  with no stop:

  ```
  M <cycle> <stolen> <isr> <Z> <BB> <InIsr> <AllowInterrupt> <rupt> <CURJOB> <SUPERBNK>
  ```

  `parse_io_log` and `parse_cycles` change with this format.
- **When a mark is logged.** In `agc_engine`, *after* the interrupt decision, so a mark is logged
  once for each time its instruction really runs:
  - **an interrupt taken at a marked instruction** logs nothing then. `RESUME` re-runs the
    instruction from BRUPT, and that run is the one logged. If BRUPT holds a substitute
    (`OWNENDTC`, from `RSMEND`), that run still counts as the instruction's, and the `OWNEND`
    mark after it breaks the context (5.3);
  - **a breakpoint stop and `cont`** don't log twice. The patch keeps its own flag, "logged since
    this instruction started", set when a mark logs and cleared when the next instruction starts.
    0007's `InstructionStarted` serves another purpose.
- **`stolen`** counts every counter increment: TIME1–6, PIPA, CDU, radar, gyro and
  `ServiceCduFifo`.
- **`isr`** is the cycles from each RUPT decision to the end of its `RESUME`, less the stolen
  cycles in that span. The patch's first test pins how yaAGC charges the RUPT sequence itself,
  before the counter depends on it.
- **`reset`** clears the marks, `isr`, `stolen` and the flag. `reset_matches_a_fresh_yaagc` grows
  to check this.
- **Its tests:**
  - a marked job loop, with KEYRUPT1 injected at every instruction of the loop in turn: every
    interval is identical to the run without interrupts;
  - T3RUPT and T5RUPT firing through the same loop change nothing;
  - a KEYRUPT1 injected inside a stretch is held to its `Release`;
  - a breakpoint at a mark, then `cont`, logs one line.

### 5.2 The timing map

The compiler hands the harness a `Timing` (section 6) with the build. It holds, for each mark, its
label, kind and `SegmentId`, plus the pieces, segments and interface costs. The harness gets it
from `Compilation`, never by name. After each `reset` it sends `mark-file` with the build's marks,
and the runtime labels of 5.3.

### 5.3 Cutting a run into intervals

The harness's interval tracker is a state machine over M lines. It keeps the last mark per
context:
- **a job's context** is keyed by CURJOB and needs `InIsr = 0`;
- **an interrupt's context** is keyed by `InIsr` and its `rupt` number.

The time of an interval:
- **a job's interval** `p → q` is `Δcycle − Δstolen − Δisr`, even when an interrupt came between
  `p` and `q`. This is exact at every phase of the interrupt, which 0019's test shows;
- **an interrupt's interval** is `Δcycle − Δstolen`.

Runtime labels are marked as context breakers, and each one has an explicit rule:

| Label | Rule |
|---|---|
| `CHANJOB` | closes the leaving routine's interval (charged to that routine); opens dispatch |
| the dispatched job's first mark | closes dispatch, charged to that job's segment |
| `DUMMYJOB`, `IDLEGO` | the CPU goes off a job, and comes back on; nobody is charged in between (`ADVAN` is never marked: it would flood the log) |
| `OWNEND` | the job is dropped (its word was 0 or JSNEW, or an interrupt's `RSMEND` substituted `OWNENDTC`); its open interval and segment are truncated |
| `GOPROG` (4000), `ENEMA` | a restart: every open interval is truncated |
| `ABTGO`, `ABTRUN`, `BAILOUT`, `CHKFAIL` without continue | the job's segment ends (2.5); the abort's run up to the restart is excluded |
| `EXIT` | the program's end |

A truncated interval or segment is dropped and reported in the coverage file. It isn't failed,
because a partial run says nothing about a bound.

Restart sweeps work like this:
- a run that restarts at a label is marked up to its GOJAM;
- the harness cuts at the restart's entries;
- the restart's own path and the stretches that don't return are excluded and listed;
- a plain run that restarts (an abort, `goto restart`) keeps checking from the first mark after.

### 5.4 The checks

Each run makes three checks:
1. **Pieces.** Every closed interval from mark `p` to mark `q` in compiled code must be a pair the
   analysis has, and take at most `piece(p, q)`. An unknown pair means the graph missed a path, and
   fails like an overrun. This check catches one-MCT undercounts and missing edges.
2. **Runtime calls.** Each `Call` to its `Return`, or to `CHANJOB` for a leaving routine, and each
   dispatch, must take at most the declared `path` with the program's quantities.
3. **Measures.** A context's intervals, summed from a segment's start to its end, or a task's, or a
   stretch's, must take at most the static bound. A stretch in job context must also show
   `Δisr = 0`, and `AllowInterrupt = 0` at every mark inside it. (A task runs inside T3RUPT, so its
   `isr` moves.)

Each failure names the measure, the two marks with their source spans, and the measured and static
times.

The harness also keeps, per piece and per measure, the largest time measured. A piece where that
equals the static bound is **tight**. Tight pieces are what the undercount mutation targets.

### 5.5 Coverage

Each program run writes `target/tmp/timing/<name>.json`:
- its contents: the static list of segments, pieces and stretches, from the same `Compilation`,
  keyed by stable source names (`job ROD_GUIDANCE / state rod_hold`), with each one's largest
  measured time, or "not reached";
- the truncated intervals, and a category for segments reached only through a restart;
- the file is stamped with the build and rewritten each run;
- mutated runs don't write one.

`scripts/timing-coverage.sh` lists, with `jq`, every segment that no run reached. The report shows
only the static side, because reaching a segment is a property of the tests, not the build.

### 5.6 What it costs

There are thousands of M lines per run, not hundreds. I'll measure each of these separately:
- the analysis, over 3–5 compiles of each program;
- the `mark-file` setup per reset;
- the parse and the checks;
- the mutation runs.

Each goes against the default run (~24 s) and the full sweep (~2 min). If the hot path grows by
more than a few percent, the parse moves into yaAGC's log format or the checks batch per build.

## 6. The types

```rust
pub struct Mct(u64);                      // agc; checked arithmetic; Display "41 mct (0.48 ms)"
pub struct MarkId(u32);
pub struct SegmentId(u32);                // also indexes instances: one per (root, body) segment owner
pub enum SegmentKind { State { root: Row, start: Start }, Task(TaskRow), Sub, Inhibited }
pub enum Start { Entry, AfterLeave(rt::Symbol) }
pub struct Segment { kind: SegmentKind, start: MarkId, ends: Vec<MarkId>, wcet: Mct, worst: Vec<WorstStep> }
pub struct Piece { from: MarkId, to: MarkId, wcet: Mct }
pub struct Timing {
    marks: IndexVec<MarkId, Mark>,
    segments: IndexVec<SegmentId, Segment>,
    pieces: Vec<Piece>,
    interface: Vec<(rt::Symbol, RuntimeCost, Mct /* at this program's quantities */)>,
}
```

`analysis::wcet::analyse(&Lir, &Interface) -> Result<Timing, Vec<VerifyError>>` runs on every
build's emitted LIR. `--verify-analyses` changes LIR, so WCET runs after it, in the mode the
harness builds in.

Docs that change with the code: the architecture diagram and §6 analyses table, and the ir.md
table of differences (loop bounds in MIR and LIR).

## 7. The report

`moonshot report` gains a timing section. The numbers here are illustrative:

```
timing (MCT; 1 MCT = 11.72 µs):
  job ROD_GUIDANCE
    state rod_hold              412 mct  (4.83 ms)   entry → 3 × 96 + 64 (CHANG1 4 times) → save → wait
    state wait, after SLEEPJOB   88 mct  (1.03 ms)   dispatch 55 + exit → arm
  task READ_RADAR               188 mct  (2.20 ms)   TASKNEXT 49, end save 61
  longest inhibited             203 mct  (2.38 ms)   READ_RADAR's run
  interrupts: T3RUPT 41 + tasks · T5RUPT 37 · KEYRUPT1 12
  subs: velocity_z 31, set_thrust 44
  trusted:
    runtime: CHANG1 23 · dispatch 31 + 24 × 4 jobs · SAVE 22 in, 11 out · TASKARM 38 + 11 × 7 timers · …
    ranges: 3 TS skips pruned (Fits), 1 CCS arm never taken
```

`--json` renders the same struct.

## 8. Tests

**Hand counts.** Three programs get a `.wcet` listing beside them, counted by hand from
`--dump=lir`. The report must match every number:
- `addition.moon`: straight line, with the `DV` at a mark;
- `for_loop.moon`: a `for` and a sub, plus a `while … bound`;
- `restart/ex16_5.moon`: Checkpoint F's.

**Unit tests** in `lir::flow` and `wcet`:
- `BZF`/`BZMF` both ways;
- a loop's `n + 1` head visits;
- nested loops;
- a yield at a head;
- a self-`goto`, which isn't a loop.

**Mutations** (`Options::wcet_mutation`, as the overlay's are). Each mutation is pinned to a
program and the first failure line it must produce. A test asserts both, so a mutation that stops
failing fails the test.

| Mutation | Program | First failure |
|---|---|---|
| undercount one instruction (`CA` as 1) | `addition.moon`, a tight piece | `piece main.entry → ENDOFJOB call: measured N > static N−1` |
| drop a loop's multiplier | `for_loop.moon` | `segment main: measured … > static …` |
| leave out a sub's cost | `function_call.moon` | `piece … call → … return: measured … > static …` |
| no extra MCT on a falling-through `BZF` | `if_else.moon` (its tested path falls through) | `piece …: measured N > static N−1` |
| ignore `TS`'s skip | `saturate_and_wrap.moon` | `unknown piece …` |
| charge a yield nothing | `jobs_preempt.moon` | `segment …: measured … > static …` |
| lower `CLOCKNOW`'s cost by one | `goto_waits.moon`, and `the_interface_matches_the_runtime` | `CLOCKNOW: measured 7 > declared 6` |

**The interface.** Section 3.4's worst-case programs are in tests/runtime/.

**examples/.** `control_flow.moon` gets a `moonshot report` excerpt in its header comment, showing
its loop's bound and count. The README says how to see it.

## 9. Answers settled in review

1. **Pieces.** The harness checks every piece, because that catches 1-MCT undercounts and missing
   edges, and records which ones are tight. Bounds are computed on the instruction graph, not from
   pieces.
2. **Costs.** There's one model, the hardware's, with yaAGC patched to match it.
3. **The scheduler.** Its costs move into `interface.moon`, which the compiler parses into a typed
   `Interface`. Behaviour comes from fields there, and the declared costs cover the scheduler's
   time completely (3.3).

## 10. Changes from draft 1

- Bounds come from longest paths on the instruction graph, with calls as weighted edges and loops
  holding yields and calls (B1). Pieces exist for the harness only.
- `RuntimeCost { path, inhibited }`, `extern path` and `extern interrupt` are new, and costs can
  have a square term; the cut is at `CHANJOB` (B2).
- Leaving routines, dispatch and `RESUMEGO` now cover the scheduler's time completely (B3).
- A segment starts at the return of a leaving routine (B4).
- Marks are logged after the interrupt decision, with their own flag against logging twice (B5).
- Intervals are attributed by context, using CURJOB, `InIsr` and `isr` (B6).
- Context-breaking labels are explicit, and truncated intervals are dropped, not failed (B7).
- Each mutation is pinned to a program and a first failure (B8).
- The non-blocking items are folded in:
  - the mark conventions, labels and `mark-file`;
  - what `reset` clears, and every counter increment as stolen;
  - `Release` placed after overflow can clear, and the stretch checks;
  - `lir::flow` as a refactor commit first;
  - renames (`Mark`, `Mct(u64)`, `SegmentId`), with the worst path as data;
  - `LoopBound` in MIR, with its shape checks;
  - `Report.trusted`, and WCET on the emitted LIR;
  - the interrupts declared;
  - coverage as JSON, and the cost measurements split out;
  - the rupt-lock warning.
