# Proposal: worst-case execution time on LIR, checked on yaAGC

Status: **draft 4, 30 Dec 2026** (t:5a-wcet-per-task-job); section 12 records where the
implementation differs. Draft 1 (7d524e8) had a full review (B1–B8), draft 2 (1f7ef44) a
re-review (C1–C8), and draft 3 (e8264a4) a focused check (C7, C8, N1, N2 and five text fixes).
Section 11 maps each item to where this draft handles it.

Scope: Phase 5, step 5a (docs/implementation-plan.md): WCET per task, job segment and runtime
routine, and the harness check that measured ≤ static. `@budget`, `@period`, `@deadline`, the load
check and response time are 5b; the full timing report is 5c. Semantics 12.1 and 12.5 say what
it's for.

## 1. What 5a computes

Everything is in MCT, on the LIR of each `Compilation` (2.6).

| Measure | From | To |
|---|---|---|
| **job segment**, per job's copy of each state | a start (2.5): the state's entry, arrived at or dispatched into, or the return of a routine that left the job | an end (2.5) |
| **task run**, per task | its entry, from T3RUPT | `TASKOVER` or `TASKEND`, through its end save |
| **sub**, per instance | entry | `RETURN` (report only: a sub is part of its callers) |
| **inhibited stretch**, per `INHINT` in compiled code | the `INHINT` | the latest instruction where an interrupt can be taken again (2.5) |
| **runtime call, path and interrupt** | declared in the interface (section 3) | |

A job segment is CPU time charged to the job, including the scheduler's work for it:
- a yield's way out and back in;
- the dispatch that starts or resumes the job;
- the way out of a routine that leaves.

Other jobs and interrupts aren't in it: 5b adds those as interference.

**One cost model, the hardware's:**
- `Op::cost` stays the cost of a `BZF`/`BZMF` that branches (2 MCT with its `EXTEND`), and so do
  `lir::cost` and `straight_line_cost`;
- the extra MCT of one that falls through belongs to `Edge::NotTaken` (2.1);
- yaAGC is patched to charge it (5.1), and runtime costs are measured under that patch.

## 2. The model

### 2.1 The graph

`lir::flow` builds one instruction graph per program. It is the overlay verifier's builder, moved
out of verify/overlay.rs in a pure refactor: `Graph::build`, `Builder::edges`, `skips`, `Landing`,
`stray_skips` (which lib.rs's `asm_skips` uses) and `may_overflow`. Nothing the verifier uses is
lost: the `Save`/`Saved` edges and `to_start` (a node field, not an edge, since a restart there is
no path WCET weighs) stay, and each node's reads and writes are a side table the verifier owns.
WCET adds its own reading of the same edges. Commit 1 has all but `Leave`, which comes with
its reader, WCET (commit 5), from the interface's behaviours:

```rust
enum Edge {
    Next, Jump,               // fall through; TCF, BZF/BZMF taken, an exit table's INDEX
    Skip(u8),                 // TS's overflow skip (none if Fits); CCS's 1..4
    NotTaken,                 // BZF/BZMF falling through: +1 MCT
    Save, Saved,              // TC SAVE into a routine; SWRETURN back past the call
    Call(rt::Symbol),         // a runtime call: weighted by the interface (section 3)
    Leave(rt::Symbol),        // a call's way out of the job (OWNWORD, SLEEPJOB, …): to a sink
}
```

The rules are the verifier's:
- a sub gets a copy per call;
- an exit's `INDEX`ed table enters each routine in its own copy;
- a stray skip, a missing label or a jump into data is refused.

### 2.2 Marks

A **mark** is where the harness logs a run. Static bounds aren't built from marks: they're longest
paths on the graph (2.3). Marks only let a run be cut into intervals that can each be checked
(section 5).

```rust
enum MarkKind {
    Entry(EntryKind),         // State, Arm, Wait, Task, Sub
    Call(rt::Symbol),         // the TC or TCF into the runtime
    Return(rt::Symbol),       // the instruction after the calling sequence, when it returns
    SaveEntry, SaveReturn,    // a save routine's first instruction; its TCF SWRETURN
    Inhibit, Relint,          // an INHINT; a RELINT
}
struct Mark { kind: MarkKind, place: Place, item: (InstanceId, usize), segments: SegmentSet }
```

**One place can hold several marks**, so the harness maps a place to a set of marks:
- MAIN's entry is also its checkpoint's `INHINT`;
- in `TC X; TC CHKFAIL`, the second `TC` is a `Return` and a `Call`;
- `CCS NEWJOB`'s +0 skip lands on `Return(CHANG1)`;
- sub copies and an exit table's routine copies share code.

A mark also belongs to a *set* of measures: an `INHINT` inside a state is in the job segment and in
its own stretch.

Conventions:
- **A mark fires on arrival**, before its instruction's cycles are charged.
- **`piece(p, q)`** is the longest path from mark `p` to mark `q` that passes through no other
  mark. It counts `p`'s instruction and leaves out `q`'s.
- **An interface cost includes its calling `TC`.** A piece that ends at a `Call` doesn't count the
  `TC`. A piece that starts at a `Return` starts after the calling sequence.

0019's hand-written test (5.1) puts a `DV` (6 MCT) at `q` to show it's excluded.

### 2.3 Loops

Every loop in compiled code is a MIR `for` or `while … bound N`. MIR building records each:

```rust
struct LoopBound { kind: LoopKind, head: BlockId, back: BlockId, back_edges: u32, span: Span }  // mir::Body.loops
enum LoopKind { For { counter: SlotId, lo: i16, hi: i16 }, While { left: SlotId, bound: i16 } }
```

`mir::Body.loops` is the one record. yields.rs reads it to place loop-head yields, and lowering
carries it to `LirBody.loops`, keyed by `Label::Block`. `--dump=mir` and `--dump=lir` print it, with
a snapshot test.

**The shapes.** A bound is checked against the exact shape MIR builds (mir_build.rs 573–680), and
anything else fails:
- **`for i in lo..=hi`** is bottom-tested and inclusive (mir_build.rs 573–614). The head is the
  body's entry, and the order is body → latch → step → head: the latch compares the slot with
  the constant hi and leaves when they're equal, and only then is the slot stepped +1 and the
  back edge taken. In LIR that is `CAE s; AD −hi; EXTEND BZF exit; CAF 1; ADS s; TCF head`. The
  slot starts at the constant lo and has no other write. So the bound is hi − lo back edges, and
  the head runs hi − lo + 1 times.
- **`while c bound N`**: the `left` counter starts at N and is decremented on every path to the back
  edge. Running out takes the ran-out exit. So there are at most N back edges.

The LIR check is the same shape, read from instructions, and is ≤ the bound: range pruning and
`--verify-analyses` traps may remove a back edge, never add one.

**Back edges.** WCET finds them by dominators from each segment's start:
- **an `Entry` of a state, arm, wait or task is a sink**, so a state's `goto` to itself isn't a
  loop;
- **a sub's `Entry` isn't a sink**: the `TC` into its copy goes on through it;
- **`Restart` edges are ignored, and `Leave` edges go to a sink.**

A back edge whose head has no `LoopBound`, or a bound that fails its shape, or an irreducible loop,
is a verifier error: an internal error, so no build.

**Collapsing.** Loops collapse on the instruction graph, innermost first:
- calls inside a loop are weighted edges: the loop-head yield, `CHKFAIL`, `AGREE`, `LIMIT`,
  `CLOCKNOW`;
- `INHINT`/`RELINT` and subs inside a loop collapse like other code;
- a loop with head `h` and n back edges, entered at `h`, costs `n × iter + path(h → x)` to leave
  at `x`. Here `iter` is the longest `h → h` cycle (inner loops already collapsed), and `path`
  includes the head's last run;
- the head runs n + 1 times, so a yield there is paid n + 1 times, and nested loops multiply.

The worst path is data, `Vec<WorstStep>`: a run of instructions, a loop (count and `iter`), or a
call (its cost). The report renders it as "8 × 41 + 12, CHANG1 9 times".

### 2.4 Saves, exits and banks

**A save** lowers to `INHINT; TC OWNWORD; DEC N; CAF CADR; TC SAVE; DEC N; TC OWNWORD; DEC N;
RELINT; TCF next`. Its parts:
- **`OWNWORD` both returns and leaves** (C3):
  - it returns when the job goes on;
  - it leaves through `BZF OWNEND` → `CHANJOB` when the job's word is 0 or JSNEW;
  - the first `OWNWORD` leaves when a select or an abort stopped the job;
  - the second always leaves after a `done` that makes requests or writes a var, which lowers to a
    save with `then: ENDOFJOB` (lower.rs 2113–2124);
  - in the graph it's a `Call` edge at `ret` and a `Leave` edge at `leave` (up to `CHANJOB`);
  - a stretch through the leave is charged `leave.inhibited + dispatch.inhibited`.
- **`SAVE`** is two weighted edges: `in`, from the `TC` to the routine, and `out`, from `SWRETURN`
  past the call. The routine's code is graph code, and its requests (`JOBSTART`, `TASKARM`, …) are
  `Call` edges.

**An exit** comes in two forms:
- **with several sites**, it saves through an `INDEX`ed table, then `TC OWNWORD; DEC N;
  TCF RESUMEGO` (lower.rs 2211–2221). It enters each routine in its own copy, so it costs the
  worst site's. `RESUMEGO` is a call edge that runs into the arm's entry, where the segment ends;
- **with a single site** (goto_waits' `wait`), it has no table and no `RESUMEGO`: a plain save,
  `RELINT; TCF arm`.

**Banked calls**: banking puts the far transfer into the LIR, so it's counted as written. The
report shows a placement's bank.

### 2.5 Where segments start and end

Behaviour comes from interface fields (3.1), not from a list of symbols in the compiler.

**Ends of a job segment:**
- a state, arm or wait `Entry` (the next state; `RESUMEGO`'s arm);
- a `Leave` edge (`OWNWORD`'s, `SLEEPJOB`, `ENDOFJOB`, `BAILOUT`, `ABTGO`, `EXIT`);
- `CHKFAIL` where it `DependsOnError` and the root's `on_error` doesn't continue. A root that
  continues makes it an ordinary call. Tasks call it too.

**Starts of a job segment**, each with a `Start`:
- `Start::Arrived`: a state Entry reached by a `TCF` from the state before it. Bound: the path.
- `Start::Dispatched` (C5): an Entry that is a restart point (a state, arm or wait entry, and
  point 1 at JSNEW), or the `Return` of a routine that left the job. Bound: `dispatch` plus the
  path. These cover:
  - every job's first run (`CHJSTART` to point 1);
  - a job resumed after a restart (`RSTJLOOP` fills its slot, and `CHANJOB` dispatches it through
    `JOBIN` into the Entry);
  - `OWNWORD`'s JSNEW case;
  - the code after a wait wakes, from `Return(SLEEPJOB)` to the arm's entry.

**Yields.** `CHANG1` is a weighted edge, its `path` (Call to its first `CHANJOB`) plus `dispatch`,
and the segment goes on through it.

**Task runs and stretches:**
- **A task run** goes from its Entry to `TCF TASKOVER`/`TCF TASKEND`, with `TASKNEXT` and its end
  save as calls. T3RUPT's own cost is the interrupt's (3.2).
- **An inhibited stretch** (C8) starts at an `INHINT` and is bounded at the *latest* instruction
  after its `RELINT` where yaAGC could take an interrupt. yaAGC takes one only when
  `!ExtraCode && !PendFlag && !Overflow` and the instruction isn't `EXTEND`, `INHINT` or `RELINT`.
  So the walk goes forward from `RELINT`:
  - it skips those instructions and any where A may overflow;
  - "A may overflow" uses `may_overflow`, extended with a per-call interface fact,
    `a_clean_on_return`, so a `TC OWNWORD` doesn't count as overflowing. `may_overflow` is true at
    every `Item::Data`, and every `TC OWNWORD` is followed by its inline `OCT N`, so the walk
    skips a call's inline data words (it returns past them) rather than stopping at them;
  - the walk crosses Entry sinks.

  A call that releases instead (`SLEEPJOB`, `ALARM`, `CHKFAIL`, `RESUMEGO`, `CHANG1` and `OWNWORD`'s
  leave, which release only in dispatch) is charged its `inhibited` cost, plus
  `dispatch.inhibited` when it goes through dispatch. A task's whole run is inhibited, with
  T3RUPT's way in and out.
- **The rupt lock.** The report shows how far each task's run, and each state's or sub's longest
  stretch, is under the hardware's rupt lock (about 140 ms), and warns when one is over it, which
  would GOJAM.

### 2.6 Which build

`analysis::wcet::analyse` runs on every `Compilation`: the default build, `--poison`, verify with
spread and poison, and the restart runs' builds. The harness checks each run against the `Timing`
of the `Compilation` it assembled. `--verify-analyses` is a lowering flag, not a pass: it changes
the LIR that WCET reads.

## 3. The runtime's costs

### 3.1 A typed interface (C1)

Nothing parses `runtime/interface.moon` today. The contract is hard-coded in three places:
- `agc::runtime::Symbol`;
- verify/overlay.rs `call()`, with reads and writes the file can't express (`CHANG1` writes A and
  L; `AGREE`, `LIMIT`);
- resolve.rs's `$clock::now`.

docs/runtime.md said "the compiler has the real parser"; this draft corrects it, and step 2
rewrites it once the parser exists, with the same comment at crates/harness/tests/runtime.rs:159.
The harness gains a dependency on the compiler crate to read the typed `Interface`.

5a adds the parser as its own commit. It's a small recursive-descent parser over the syntax crate's
lexer, in crates/compiler/src/interface.rs, because programs can't write `extern`. It produces:

```rust
struct Interface {
    calls: HashMap<rt::Symbol, Call>,
    paths: EnumMap<PathId, Path>,          // no rt::Symbol: compiled code never names them
    interrupts: EnumMap<Rupt, Interrupt>,
}
struct Call {
    behaviour: Behaviour, cost: CostShape,
    reads: Regs, writes: Regs, a_clean_on_return: bool,
    contexts: Contexts, interrupts: Interrupts, pass: Pass,
}
enum Behaviour { Returns, Yields, Leaves, ReturnsOrLeaves, ContinuesToEntry, DependsOnError }
enum CostShape {
    Call(RuntimeCost),
    Save { in_: Cost, out: Cost, inhibited: Cost },
    ReturnsOrLeaves { ret: RuntimeCost, leave: RuntimeCost },   // OWNWORD
}
struct RuntimeCost { path: Cost, inhibited: Cost }             // inhibited ≤ path
struct Cost { base: Mct, terms: Vec<(Quantity, Mct)>, square: Option<(Quantity, Mct)> }
enum Quantity { Jobs, Tasks, Timers }                          // Timers: entries on the list
enum PathId { Dispatch, Idle, Restart, Abort }
enum Rupt { T3, T4, T5, T6, Stub }
pub struct Mct(u64);                                           // checked Add, Mul<u64>
```

What the parser feeds:
- **the overlay verifier**: `Interface` replaces `call()`, through `reads`, `writes` and
  `Behaviour`;
- **resolve**: `$clock::now` resolves through it;
- **the harness test**: it reads `Interface` through `compiler`.

A symbol the compiler emits with no entry, or an entry with no cost, is an interface error, so
there is no build.

**The template's routines.** `AGREE`, `LIMIT` and `EXIT` are code in the program template
(program.agc.in), not LIR. They get interface entries like the runtime's, and
`the_interface_matches_the_runtime` measures them in an assembled program. So the rule above holds
for every build.

**Tracker labels.** The labels the harness's tracker marks are a separate `rt::Breaker` enum:
`CHANJOB`, `DUMMYJOB`, `IDLEGO`, `OWNEND`, `GOPROG`, `ENEMA`, `ABTRUN`. Keeping them out of
`rt::Symbol` keeps "`@asm` may name these and nothing else" true.

### 3.2 What the file declares (numbers illustrative)

```moonshot
extern fn $runtime::own_word(row: int) {
    label: "OWNWORD", contexts: [job], interrupts: inhibited, pass: { row: inline },
    returns_or_leaves, a_clean_on_return,
    cost: { ret: 11mct, leave: { path: 17mct, inhibited: path } },   // leave: to CHANJOB
}

extern fn $runtime::yield() {
    label: "CHANG1", contexts: [job], yields, writes: [A, L],
    cost: { path: 23mct, inhibited: 21mct },                          // to the first CHANJOB
}

extern path dispatch {
    from: "CHANJOB", to: next_job_instruction,                       // from its last arrival
    cost: { path: 31mct + 24mct * jobs, inhibited: 28mct + 24mct * jobs },
}

// CHANJOB → DUMMYJOB's RELINT, ADVAN's walk, IDLEGO → CHANJOB
extern path idle { cost: { inhibited: 9mct + 20mct * jobs } }

extern interrupt T3RUPT {
    cost: 30mct,                                                     // way in, T3DONE, RESUME
    // task: T3TASK and TASKOVER's TMRLINK
    per_due: { wake: 14mct, disarmed: 10mct, task: 22mct + 11mct * timers },
    exit_to_ownend: 9mct,                              // RSMEND → OWNENDTC → OWNEND → CHANJOB
}
```

**Paths and interrupts.**
- **Paths** (`extern path`) are runtime code no instruction calls: dispatch, idle, the restart
  (`GOPROG` to the first job's instruction, with its square term), the abort's run (`ABTGO` to
  `ABTRUN`).
- **Interrupts** (`extern interrupt`) are the handlers semantics 12.1 asks for:
  - T3RUPT, with a term for each due entry by kind, since every entry can be due at once;
  - T4RUPT, which is cut to its clock (T4RUPT_PROGRAM.agc), so fixed;
  - T5RUPT;
  - T6RUPT's stub;
  - `Stub`, the one handler `KEYRUPT1`, `UPRUPT`, `MARKRUPT`, `DODOWNTM` and `RADAREAD` all go to
    (stubs.agc).

  Each interrupt's cost includes `RESUME`, and its `exit_to_ownend` (`RSMEND` → `OWNENDTC` →
  `OWNEND` → `CHANJOB`) when it dropped the job (C4).

**Not declared.** `JOBSLEEP` and `JOBWAKE` aren't called by compiled code, so they get no entries.

### 3.3 Where the scheduler's time goes

The cut is at `CHANJOB`. Every MCT from one job's last instruction to the next job's first falls in
exactly one declared cost:
- **a leaving routine** (`CHANG1`, `SLEEPJOB`, `ENDOFJOB`, `OWNWORD`'s leave) is charged from its
  `TC` to its first arrival at `CHANJOB`;
- **`dispatch`** runs from the *last* arrival at `CHANJOB` to the job's first instruction. `IDLEGO`
  and `RSTGO` both `TCF CHANJOB`, so `CHANJOB` can be reached more than once. Dispatch covers:
  - `CHJLOOP`'s walk, a term per job;
  - one way out: `CHJSTART` (`RESUMEAT`, `RELINT`, `SUPDXCHZ`), or `JOBIN`, `RELINT`, `DXCH LOC`,
    `SUPDXCHZ`;
- **`idle`**: from `CHANJOB` to `DUMMYJOB`, the idle loop and `IDLEGO`, charged to nobody but
  inhibited in parts. 5b gets its inhibited cost;
- **`RESUMEGO`** is a call from its `TCF` to the arm's entry, through `RESUMEAT` and `SUPDXCHZ`.

### 3.4 Trusted, and tested

**Trusted.** These go in `Report.trusted`, and the report lists them:
- interface costs;
- the range analysis's claims that prune edges (a `Fits` on a `TS`, a skip never taken).

**`the_interface_matches_the_runtime`** measures every call, path and interrupt at three sizes of
each quantity, with worst-case inputs built on purpose:
- `TASKARM` and `SLEEPJOB` linking at the list's tail;
- `TMRFOLD`'s longer branch;
- `CHJLOOP` with every row ready and each one better than the last;
- dispatch both ways out;
- T3RUPT with every kind of entry due.

At each size measured ≤ declared. At the worst inputs they're equal, so an overestimate fails too.

**Every program run** also checks every call, path and interrupt it reaches (5.4).

## 4. What it can't bound

| Case | What happens |
|---|---|
| a back edge with no `LoopBound`, or one whose shape fails 2.3; an irreducible loop | verifier error (internal): no build |
| an emitted symbol with no interface entry or cost | interface error: no build |
| `@asm` | single instructions only, so no loops; when blocks come, a loop needs `@budget` (trusted, semantics 13) |
| interpretive code | none yet; phase 6 adds the interpreter's table |
| other jobs, interrupts, counter increments | not WCET: 5b (increments are fixed interference; those under `INHINT` go in the blocking term) |
| the restart, an abort's run | declared paths, listed; not checked per run (5.3) |
| a stretch that never releases (`TC EXIT`) | reported "no release", not bounded |

Nothing else is unbounded: there's no recursion (E0105) and no unbounded loop, and a cycle between
states goes through an Entry.

## 5. What the harness measures

### 5.1 The yaAGC patches

**0018: the not-taken `BZF`/`BZMF`.**
- `ExtracodeTiming` is 0 for those quarters, so the patch adds `else State->ExtraDelay++;` to cases
  0112–0117 and 0162–0167, and fixes the stale "extra cycle is added AFTER" comment.
- 0008's timer delta is untouched.
- A unit test checks each instruction both ways.

**0019: marks.**
- **Commands**, each under 128 bytes:
  - `mark-file PATH`: one `LABEL INDEX` a line, where INDEX is a u16 into the build's mark places;
  - `mark-word LABEL`: an erasable to log with each mark (CURJOB, a rope erasable, not a
    register);
  - `marks on|off|clear`.
- **Labels.** yaAGC can't break on an `EQUALS`, so emit writes one label per mark place (`M` and
  the index), and the harness passes names.
- **The table**: 64K u16 entries, indexed by place.
- **The log line**: arriving at a marked instruction appends one line to the I/O log and goes on,
  with no stop:

  ```
  M <index> <cycle> <stolen> <isr> <InIsr> <AllowInterrupt> <rupt> <word> <BB> <SUPERBNK>
  ```

  `parse_io_log` and `parse_cycles` change with it.
- **When a mark is logged.**
  - **One frame.** yaAGC does `CycleCounter++` at the top of each call, before the interrupt
    decision. The mark is logged after the decision, with `cycle`, `isr` and `stolen` read in that
    one frame.
  - **An interrupt taken at a marked instruction** logs nothing then. `RESUME`'s re-run logs
    ZRUPT's place, not Z. A substitute in BRUPT (`OWNENDTC`) still counts as that run.
  - **A breakpoint stop and `cont`** don't log twice: the patch's own "logged since this
    instruction started" flag stops it. The flag clears on the next instruction and in
    `agc_gojam`.
- **`stolen`** counts every counter increment: TIME1–6, PIPA, CDU, radar, gyro, `ServiceCduFifo`.
- **`isr`** is the cycles from each RUPT decision to the end of its `RESUME`, less the stolen
  cycles in that span. The patch's first test pins how yaAGC charges the RUPT sequence.
- **`reset`** clears `isr`, `stolen` and the flag, and keeps the table: it's the same rope, and the
  harness resets between runs of one build. `reset_matches_a_fresh_yaagc` checks this.
- **Tests**, in hand-written tests/runtime/marks.agc:
  - a marked job loop with KEYRUPT1 injected at each of its instructions in turn: every interval is
    identical;
  - T3RUPT and T5RUPT through the same loop change nothing;
  - a KEYRUPT1 inside a stretch is held to after its `RELINT`;
  - a breakpoint at a mark, then `cont`, logs one line;
  - a `DV` at `q` is outside the interval `p → q`.

### 5.2 The timing map

`Timing` (section 6) comes with each `Compilation`. It holds:
- every mark with its `Place`;
- the index table, from index to `Vec<MarkId>`;
- the pieces and measures;
- the interface's calls, paths and interrupts at the program's quantities.

The harness takes it from the `Compilation`, never by name. It sends `mark-file` and
`mark-word CURJOB` once per yaAGC process.

### 5.3 Cutting a run into intervals

The tracker is a state machine over M lines:
- **a job's context** is keyed by the logged CURJOB, with `InIsr = 0`;
- **an interrupt's context** is keyed by its `rupt`.

It keeps the last mark per context, and an explicit **`PendingDispatch`** state. sched.agc:187
sets the new CURJOB before the job's first mark, so dispatch has to be tracked on its own.

The time of an interval:
- **a job's interval** `p → q` is `Δcycle − Δstolen − Δisr`, even when interrupted, and is exact
  at every interrupt phase (0019's test);
- **an interrupt's** is `Δcycle − Δstolen`.

| Label | Rule |
|---|---|
| `CHANJOB` | closes the open leaving `Call` (charged to that routine); enters `PendingDispatch` (or stays in it) |
| first job mark in `PendingDispatch` | closes dispatch, from the last `CHANJOB`, charged as `Start::Dispatched` to that job |
| `DUMMYJOB`, `IDLEGO` | idle: nobody is charged; `ADVAN` is never marked |
| `OWNEND` after an open `Call(OWNWORD \| ENDOFJOB \| SLEEPJOB)` | closes that call's leave interval, which is checked (C4) |
| `OWNEND` otherwise | the job was dropped (`RSMEND`'s `OWNENDTC` in an interrupt's exit, which is charged to the interrupt): its open interval and segment are truncated |
| the run's first `GOPROG` | the power-up pass (GOJAM at 4000 → `GOPROG` → `POWERUP`): the run's start, not a restart. Tracking starts here |
| a later `GOPROG`, or `ENEMA` | a restart: everything open is truncated, and checking stops |
| `ABTRUN` | an abort's run, excluded |

A truncated interval or segment is dropped and listed in the coverage file, not failed.

**Unmeasured.** Two stretches of runtime code are counted in the static costs but never checked
against a measurement: `OWNEND` → `CHANJOB` after a call's leave closes at `OWNEND` (about 6 MCT,
inside the declared leave cost), and an interrupt's `exit_to_ownend` after `RESUME`. Both are
listed as unmeasured in `Report.trusted`, with the interface's other trusted costs.

**Restarts.** The rule is one rule:
- every run is checked up to its first GOJAM after power-up, and nothing after it;
- the GOJAM sweep's disturbed runs send `marks off`, since their prefix is the undisturbed run's;
- segments reached only after a restart are their own coverage category.

### 5.4 The checks

Three checks run per run:
1. **Pieces.** Each closed interval in compiled code, from index `i` to index `j`, is checked
   against the candidate pairs `(p, q)` with p in marks(i) and q in marks(j) that the analysis has.
   It must take at most the largest of their `piece(p, q)`. No candidate pair means the graph missed
   a path, which fails like an overrun.
2. **Runtime.** Each call (`Call` to `Return`, or to `CHANJOB` or `OWNEND` when it leaves), each
   dispatch and each interrupt must take at most its declared cost, at the program's quantities.
3. **Measures.** A context's intervals, summed from a measure's start to its end, must take at most
   the static bound. A job-context stretch also needs `Δisr = 0` from its `Inhibit` mark to its
   `Relint` mark, and `AllowInterrupt = 0` at every mark after the `Inhibit` mark, through the
   `Relint` mark. Marks fire before their instruction runs, so the `Inhibit` mark itself still
   logs `AllowInterrupt = 1` (yaAGC clears it when `INHINT` executes, agc_engine.c 2545). (A task
   runs inside T3RUPT, so its `isr` moves.)

Each failure names the measure, the two marks with their source spans, and measured and static.
The harness keeps the largest measured time per piece and measure. A piece where that equals the
static bound is **tight**.

### 5.5 Coverage

Each run writes `target/tmp/timing/<name>.json`:
- the `Compilation`'s static list (segments with their starts, pieces, stretches, runtime entries),
  keyed by stable source names (`job LOW / state start / dispatched`);
- each item's largest measured time, or "not reached";
- the truncated intervals;
- a "restart only" category.

It's stamped with the build and rewritten each run, and mutated runs don't write one.
`scripts/timing-coverage.sh` lists, with `jq`, what no run reached.

### 5.6 The commit plan, and what each step costs

| Step | Commit |
|---|---|
| 1 | `lir::flow`, a pure refactor |
| 2 | the interface parser and typed `Interface`; overlay, resolve and the harness test read it; runtime.md corrected |
| 3 | 0018 (BZF); the cost tests and declared costs move up; `Edge::NotTaken`; the ir.md table. This shifts measured costs, so it goes early |
| 4 | `LoopBound` in MIR and LIR, with the shape rules and dump snapshot; yields reads it |
| 5 | `analysis::wcet`, the report section, the hand counts |
| 6 | 0019 marks, the timing map and the tracker |
| 7 | the checks, the mutations, coverage, examples/ |

I'll measure each step's test cost against the default run (~24 s) and the full sweep (~2 min),
and give it in that commit. Steps 5 and 6 get the analysis over 3–5 compiles a program, the
mark-file setup and the parse, each on its own. There are thousands of M lines a run. If the hot
path grows by more than a few percent, the parse moves into yaAGC or the checks batch per build.

## 6. The types

```rust
pub struct MarkId(u32);
pub struct SegmentId(u32);
pub enum SegmentKind { State { root: Row }, Task(TaskRow), Sub, Inhibited }
pub enum Start { Arrived, Dispatched }
pub struct Segment {
    kind: SegmentKind, start: MarkId, how: Start,
    ends: Vec<MarkId>, wcet: Mct, worst: Vec<WorstStep>,
}
pub struct Piece { from: MarkId, to: MarkId, wcet: Mct }
pub struct Timing {
    marks: IndexVec<MarkId, Mark>,
    places: Vec<Vec<MarkId>>,                       // a mark index → its marks
    segments: IndexVec<SegmentId, Segment>,
    by_instance: IndexVec<InstanceId, Vec<SegmentId>>,
    pieces: HashMap<(MarkId, MarkId), Mct>,
    calls: Vec<(rt::Symbol, CostShape, Mct)>,       // at this program's quantities
    paths: EnumMap<PathId, (Path, Mct)>,
    interrupts: EnumMap<Rupt, (Interrupt, Mct)>,
}
```

`analysis::wcet::analyse(&Lir, &Interface) -> Result<Timing, Vec<VerifyError>>`.

Docs that change with the code: the architecture diagram and §6's analyses table, the ir.md table
of differences, and runtime.md §5.

## 7. The report

`moonshot report` gains a timing section (numbers illustrative):

```
timing (MCT; 1 MCT = 11.72 µs):
  job LOW
    state start, dispatched     9,071 mct  (106 ms)   dispatch 79 + 3000 × 3 + 12 (3001 CHANG1)
  job HIGH
    state start, dispatched        96 mct  (1.13 ms)
    state wait, after SLEEPJOB     88 mct  (1.03 ms)   dispatch 79 + save → stop_low
  task READ_RADAR                 188 mct  (2.20 ms)   TASKNEXT 49, end save 61
  longest inhibited               203 mct  (2.38 ms)   READ_RADAR's run
  interrupts: T3RUPT 30 + per due entry · T4RUPT 41 · T5RUPT 37 · stub 12
  trusted:
    runtime: CHANG1 23 · dispatch 31 + 24 × 3 jobs · OWNWORD 11, leaves 17
             SAVE 22 in, 11 out · …
    ranges: 3 TS skips pruned (Fits), 1 CCS arm never taken
```

`--json` renders the same struct.

## 8. Tests

**Hand counts**, as `.wcet` listings counted from `--dump=lir`. The report must match each number:
- `addition.moon`: straight line, a sub copy, MAIN's start with its save;
- `for_loop.moon`: a `for` and a sub;
- `goto_waits.moon`'s `wait`: a single-site wait, entry → `SLEEPJOB`, then dispatched from
  `Return(SLEEPJOB)` through the save to the arm's entry;
- `restart/ex16_5.moon`: Checkpoint F's.

**Unit tests** in `lir::flow` and `wcet`:
- `BZF`/`BZMF` both ways;
- a `for`'s hi − lo + 1 head runs;
- a `while`'s N;
- nested loops, and a yield at a head;
- a self-`goto`;
- `OWNWORD`'s leave;
- a sub Entry that isn't a sink;
- the shape rules failing on a hand-built loop that claims one more back edge.

**Mutations** (`Options::wcet_mutation`, as the overlay's). Each is pinned to a program and its
first failure, from the programs' `--dump=lir`. A test asserts both, so a mutation that stops
failing fails the test.

| Mutation | Program, where | First failure |
|---|---|---|
| undercount one instruction (`CAE` as 1) | `addition.moon`: `main`'s entry to `exit_with`'s entry, straight line, tight | `piece main.entry → $tests::exit_with.entry: measured 15 > static 13` |
| drop a loop's multiplier | `for_loop.moon`: `main`, whose loops hold no marks | `piece main.entry → $tests::exit_with.entry: measured … > static …` |
| leave out a sub's own cost | `function_call.moon`: `test`'s entry through its return to `exit_with`'s entry | `piece test.entry → $tests::exit_with.entry: measured 20 > static 9` |
| no extra MCT on a falling-through `BZF` | `saturate_and_wrap.moon`: TESTW6's `EXTEND MP k6; EXTEND BZF i0.l10`, the first `BZF` that falls through | `piece Return(LIMIT) → Call(LIMIT)`: from the return after TESTW5 on the `l7` path to the `TC LIMIT` at `i0.l9`, measured N > static N−1 |
| ignore `TS`'s skip | `saturate_and_wrap.moon`: `saturate(a + b)`'s `TS` skips its `TCF` into the first `TC LIMIT` | `unknown piece main.entry → LIMIT call` |
| charge a yield nothing | `jobs_wait_their_turn.moon`: the run's one yield, `main`'s `CCS NEWJOB; TC CHANG1` after MAIN.start's `JOBSTART`s (LOW outranks HIGH, so LOW never yields); the program's stale header is fixed with it | `segment main: measured … > static …` |
| lower `CLOCKNOW`'s cost by one in the compiler's `Interface` | `goto_waits.moon`: `main`'s first `TC CLOCKNOW` | `call CLOCKNOW: measured N > declared N−1` |

The mutation can't fail `the_interface_matches_the_runtime`, which measures the file. Lowering the
*file's* cost is caught by that test's equality at the worst case.

**The interface**: 3.4's worst-case programs live in tests/runtime/.

**examples/**: `control_flow.moon` gets a `moonshot report` excerpt in its header comment showing
its loop's bound and count, and the README says how to see it.

## 9. Answers settled in review

1. **Pieces**: the harness checks every piece and records which are tight. Bounds come from the
   instruction graph.
2. **Costs**: one model, the hardware's; yaAGC is patched by 0018.
3. **The scheduler**: it moves into `interface.moon`, parsed into a typed `Interface`, with
   behaviour from fields, and costs that cover its time completely (3.3).

## 10. Not in 5a

- `@budget`, `@period`, `@deadline`, load and response time (5b);
- the full timing report (5c);
- an `@asm` block's own loops (no blocks yet).

## 11. Review items

| Item | Where |
|---|---|
| C1 parser, template routines, runtime.md | 3.1, step 2 of 5.6 |
| C2 data model (CostShape, paths, interrupts, DependsOnError, Breaker, T3RUPT terms, InstanceId) | 3.1, 3.2, 6 |
| C3 OWNWORD returns or leaves | 2.1 `Leave`, 2.4, 3.2 |
| C4 OWNEND closes a call; the interrupt's exit to OWNEND | 3.2, 5.3 |
| C5 `Start::Dispatched`; dispatch from the last `CHANJOB`; idle | 2.5, 3.3 |
| C6 several marks a place; CURJOB by `mark-word`; `PendingDispatch` | 2.2, 5.1, 5.3, 5.4 |
| C7 mutations pinned from `--dump=lir` | 8 |
| C8 the latest release; checks up to `RELINT`; inline data after a call | 2.5, 5.4 |
| N1 the power-up `GOPROG` starts a run | 5.3 |
| N2 `AllowInterrupt` checked after the `Inhibit` mark | 5.4 |
| the `for` shape; OWNEND rows and what is unmeasured; the harness comment and dependency | 2.3, 5.3, 3.1 |
| Entry sinks, loop shapes, which build, the logging frame, restarts, yields, the pure refactor, `Op::cost`, T4RUPT/UPRUPT, exit sequences, the commit plan | 2.3, 2.6, 5.1, 5.3, 2.5, 2.1, 1, 3.2, 2.4, 5.6 |

## 12. Where the implementation differs

Found while building it, in the commit that made each change.

**The runtime's costs (step 3's tests, moved after `LoopBound`).**
- `interface.moon` had costs for five routines, so the costs come before `analysis::wcet`, which
  needs them all.
- The cost tests are crates/harness/tests/costs.rs, not `the_interface_matches_the_runtime`. That
  test keeps the symbol checks. The measuring program is the compiler's template
  (`compiler::emit::TEMPLATE`) with a compiled program's tables, so `AGREE` and `LIMIT` are
  measured in the code programs run. It runs at four sizes, (jobs, tasks) = (2, 1), (3, 5),
  (4, 2) and (2, 4), so that the jobs, the tasks and the timers (3, 6, 8) each take three values.
- Each declared cost is its model of what was measured, and the test checks that exactly:
  - a fixed cost is the worst case, the same at every size;
  - `dispatch` is a line in the jobs through the worst case at each size;
  - a routine that walks the timer list between fixed work (`TASKARM`, `TASKAT`, `SLEEPJOB`,
    `JOBSTOP`, `TASKDSRM`) is each fixed part's worst plus a line in the timers through each
    walk's worst. The parts' worst cases may come from different inputs. So `TASKARM` (177 + 67 ×
    timers, 538 measured at its worst against 579 at 6 timers) and `TASKAT` aren't tight;
    `SLEEPJOB`, `JOBSTOP` and `TASKDSRM` are.
  - `SELECTP`'s is a bound, 34 + 57 × jobs + 192 × tasks + 67 × timers², checked only against
    every case. A job's row is at most a start or an `ENDROW` with its wake at the end of the
    list, 124 + 23 × (timers − 1). A task's row is at most a `TASKNOW` linking at the end with
    `SETT3`'s longest tail, 259 + 67 × (timers − 1). Both are under 67 × timers more than a
    constant, and jobs + tasks = timers gives the square. It's 2–3× the worst select measured at each size.
    5b can tighten it by costing each program's rows.
- An undercount of each kind fails (`an_undercount_fails`): a fixed cost an MCT under, a line an
  MCT a timer slower, and `SELECTP` without its square.
- `TASKAT` arms a task armed or not, so its walks are two, an unlink and a link. The first count
  had it with the entry off the list, at 117 + 67 × timers. That was 130 MCT under the worst case
  at 6 timers. It is 128 + 90 × timers.
- There's no `CostShape` or `RuntimeCost`. Each `Behaviour` carries its own cost
  (`Returns(Cost)`, `ReturnsOrLeaves { ret, leave }`, `Leaves(Option<Cost>)`, …), so a behaviour
  can't be given the wrong costs. The inhibited cost equals the path cost until 5b, which needs
  them apart, so it isn't kept. The flow graph and the analysis read the one `&Interface` they're
  given.
- `SLEEPJOB` is `Behaviour::Sleeps`, not `Yields`: the job is out until its wake, so its way back
  is a dispatch that starts a segment.
- The only path is `dispatch`. `idle`, the restart and the abort's run come with 5b, which is
  what reads them.
- A cost is required unless the entry leaves. One that leaves to a task's end, an abort, a
  restart or the exit has none, because nothing after it is followed. `ENDOFJOB`'s ends at
  `CHANJOB`, so it has one.

**Measuring on yaAGC.** These are traps that a measuring program meets:
- Interrupts must come in. A program that runs its cases under `INHINT`, with `RELINT` and
  `INHINT` back to back, takes no interrupt for 140 ms, and the rupt lock restarts it. A `NOOP`
  after each `RELINT` lets a pending one in.
- An interrupt inside a measured span counts its handler's cycles too. T4RUPT comes every 120 ms,
  and T5's idle task every 100 ms. Each case with interrupts on starts by bringing both in and
  waiting for them, and a span that an interrupt's exit (`NOQRSM`) falls in fails the test.

**`analysis::wcet` and the report (step 5).**
- There's no `Leave` edge. A call's way out of the job is read from its behaviour in the
  `Interface`, so `OWNWORD`'s `leave` cost is part of its `CallCost`, and the graph keeps one
  `Call` edge a call.
- `Segment.start` is an `At` (an instance and item) until the marks come in step 6. Inhibited
  stretches are a list of their own (`Stretch`), not a `SegmentKind`: they cross segments.
- A sleep's return starts a segment of its own, `Start::Woken(SLEEPJOB)`, as the dispatch back
  into a job is part of it.
- `RESUMEGO` releases interrupts (`interrupts: releases` in `interface.moon`), so a stretch
  ends at it. A leave with no cost (`ABTGO`) ends a stretch at its `TC`: nothing after it is
  the job's.
- A sleep inside a loop wakes inside it, so the woken segment's bound is the loop's from the
  wake on: the rest of the round, then the rounds left. An `@asm` whose code WCET can't bound
  (a `TC` into the runtime that goes on another way than the interface says) is E0306, and one
  the overlay verifier can't follow (a `TC SAVE` with no `CAF` before it) E0307, not a compiler
  bug. Either is the `@asm`'s only when every failure is in code the `@asm` is in: one in other
  code is the compiler's.
- `INDEX` and `EXTEND` (checked against yaAGC, agc_engine.c 2513–2562). yaAGC takes an
  interrupt only when the instruction about to run isn't `RELINT`, `INHINT` or `EXTEND`, so an
  `EXTEND` holds one off through its instruction; in LIR the two are one node, and a stretch's
  walk ends after the node, which is right. `INDEX` doesn't hold one off: the indexed
  instruction's effect is saved in `BRUPT` and run after the `RESUME`, so a release after an
  `INDEX` is right too. yaAGC may also take an interrupt just before the instruction after a
  `RELINT`; the walk counts through that instruction, which is one more than needed.
- A loop's test is its counter step's own `BZF` (a `BZMF` there is a compiler bug), which falls
  through to the step and must jump out of the loop. Two loops with one head are a compiler bug.
- A loop counter's start is the nearest write of it that every way in passes (its dominator),
  with no other write on the way from it to the loop. "The one other write" wasn't enough:
  `--poison`, which every program test builds with, writes each frame word at the entry too.
- The hand counts are unit tests on small programs in `analysis/wcet/tests.rs`, each number
  counted from `--dump=lir`, rather than `.wcet` listings beside the programs.
- `control_flow.moon` quotes its report's timing section in step 5, not 7. The examples test
  checks that each section an example quotes is, in order, what `moonshot report` prints.

**Marks (step 6).**
- A mark is an `EQUALS` label on its instruction's address, so the binary is unchanged. One must
  not come between an `EXTEND` and its instruction: yaAGC would log it on the extended
  instruction, whose address the analysis doesn't know as a mark.
- The log line has no `BB` or `SUPERBNK`: a mark's place is its index, so the bank isn't needed.
  It's `M index cycle stolen isr InIsr AllowInterrupt rupt word`.
- Each arrival logs a line. There's no table of the timing map in the harness: `Mark`s go to the
  observation in the order logged, and the checker in `moonshot::timing` reads them with the
  `Compilation`.
- `reset` clears the marks too, and the harness sends `mark-file` again for each run.
  `reset_matches_a_fresh_yaagc` turns marks on in both runs, and its dirty run stops inside an
  interrupt with marks on, so a reset that kept `StolenCycles`, `IsrCycles` or the open
  interrupt shows in the first mark.
- The hand-counted program is crates/harness/tests/agc/marks.agc, beside the other patches' tests,
  not tests/runtime/. Its interrupt handler saves A: one that doesn't changes the loop it
  interrupts, and the steps then differ by the handler's effect, not its time.

**The checks (step 7).**
- **`RETURN` costs 2 MCT, not 1.** It's `TC Q`, and the AGC then runs Q, the return address, as
  a `TC` to it. 59 programs failed the first checked run by 1 to 9 MCT, one for each `RETURN` on
  the way. `Op::cost` is fixed, and every bound with a sub in it is that much higher.
- There's no `PendingDispatch` state and no table of runtime labels. A runtime call is checked
  as the piece from its `Call` mark to its `Return` mark, which the analysis bounds with the
  interface's cost like any piece. A step between two marks of one job that the analysis doesn't
  have fails ("unknown piece"), unless it's from a call that may leave or sleep to a `Start`
  mark: such a call comes back at the job's next start, or not at all. A yield comes back to its
  `Return` mark, so the segment goes on past it, and a run that ends at one cut it short. A call
  the interface doesn't have fails.
- A job's step from a yield's `Call` mark to another job's mark is that yield, and must take at
  most the yield's longest piece to its `Return`. `jobs_preempt` is the program whose run yields.
  Any other switch to another job must follow a call that may leave or sleep, or an interrupt
  (`isr` moved): one that doesn't fails ("switch").
- **Leave and dispatch costs are checked only in costs.rs.** A program run checks a call from
  its `Call` mark to its `Return` mark, and a yield to the next job's first mark. Where a call
  leaves, or a dispatch runs before a segment's `Start` mark, the run's marks don't bound that
  runtime code: crates/harness/tests/costs.rs measures it against the declared costs.
- Each inhibited stretch is checked (5.4, check 3). It opens at its `INHINT`'s mark, in a job.
  Every mark of the job up to its `RELINT`'s mark must log interrupts held off with the same
  `isr`, and the stretch, `Δcycle − Δstolen`, must take at most its bound. A mark with interrupts
  allowed, or another context's, may come only after a call that releases, or one that may go to
  another job (a leave, sleep or yield, `OWNWORD`'s leave), as the walk has it. A stretch that
  ends where a releasing call comes back is timed to that mark; one the job leaves or sleeps in
  isn't timed.
- Measuring counters only go up: one that goes back between two marks fails, rather than
  wrapping.
- A segment's measure starts at its `Start` mark, after the dispatch that the static bound
  starts with, so it's checked against the WCET less that leading dispatch.
- Restarts: a run's marks are checked up to its first restart, and the restart runs and the
  verified runs are checked the same way. The GOJAM sweep's runs aren't marked.
- Interrupt contexts are keyed by `rupt` and a step is consecutive only while `isr` is the same.
- Coverage is one file a run, `target/tmp/timing/<test binary>/<program path>-<run>.json`, with
  segments, pieces, yields and stretches, each with its static bound and what was measured
  (`null` if nothing). A segment's measure ends at the next start, a switch to another job, or a
  call that may not come back; one the run's first restart or its end cuts short isn't a measure,
  and is the segment's `cut_short` (still checked against its bound). A segment whose start the
  run reached only after its first restart is `restart_only`. The script says so beside each
  segment it lists. The first write in a test binary empties its directory, so the files are one test
  run's. `scripts/timing-coverage.sh` merges a program's runs: the first default run left 22
  segments unreached, most of them arms' dispatched segments that only a restart reaches.
- Each mutation's first failure is pinned in `each_undercount_fails_a_program_where_pinned`,
  poisoned and (under `MOONSHOT_SWEEP=full`) unpoisoned, since the poison writes move the
  addresses and the counts. The pins differ from 8's table:

  | Mutation | Program | First failure (poisoned) |
  |---|---|---|
  | `CaeCostsOne` | `addition` | `piece main i0 (start) → $tests::exit_with i1+3 (EXIT call): measured 30 > static 27` |
  | `NoLoopMultiplier` | `for_loop` | `segment job MAIN, state main, dispatched: measured 681 > static 363`: the loop holds no mark, so its piece is the segment |
  | `NoSubCode` | `function_call` | `piece main i0 (start) → $tests::exit_with i2+3 (EXIT call): measured 37 > static 14` |
  | `NoFallThrough` | `saturate_and_wrap` | `piece main i0.l7+3 (LIMIT return) → main i0.l9+1 (LIMIT call): measured 25 > static 24` |
  | `NoTsSkip` | `saturate_and_wrap` | `unknown piece main i0 (start) → main i0+70 (LIMIT call) (measured 141)` |
  | `FreeSwitch` | `jobs_preempt` | `yield LOW.start i2.bb1+1 (CHANG1 call) → wait i5.bb1.checkpoint (start, INHINT, SLEEPJOB return): measured 263 > static 0`; `jobs_wait_their_turn`'s run never yields |
  | `FreeInhibitedCalls` | `goto_states` | `stretch from MAIN.start i3.bb0.checkpoint (start, INHINT): measured 133 > static 9`: the pieces still count the calls, so only the stretch fails |
  | `EarlyReturnMark(OWNWORD)` | `goto_states` | `unknown piece MAIN.start i3.bb0.checkpoint+1 (OWNWORD call) → MAIN.start i3.bb0.checkpoint+3 (SAVE call) (measured 23)`: the mark on the call's inline data never logs |
  | `Cheaper(CLOCKNOW)` | `goto_waits` | `piece main i0+12 (CLOCKNOW call) → main i0+13 (CLOCKNOW return): measured 7 > static 6`: the call is a piece, not a check of its own |
