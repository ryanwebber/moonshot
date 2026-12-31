# Proposal: budgets, periods, deadlines, the load check and response times

Status: **draft 3, 30 Dec 2026** (t:5b-budget-period-deadline-load). Draft 1 (`5a0a2f1`) and draft 2
(`b5d0f81`) were reviewed. This draft answers round 2, whose items are cited as N1-N4 (new
blocking), B2/B3/B6 (draft 1's blocking items still open) and by topic. The table at the end of
this preface says where each one is answered.

Scope: Phase 5, step 5b (docs/implementation-plan.md): `@budget`, a job's `period` and
`deadline`, a program's `load_limit` and `background`; the load check; response times, with
interrupts-off stretches as blocking; the hardware alarms (Rupt Lock, Night Watchman, TC Trap);
the capacity checks; and the runtime change the Rupt Lock check needs, a bounded select (5). It
builds on 5a's WCET (docs/proposals/timing.md, `analysis::wcet`, `Timing`). 5c does the full
timing report; 5b adds only the lines its checks need.

Contents: 1 what is declared · 2 data model · 3 the runtime's interrupts and costs · 4 WCET fixes
first · 5 the runtime change: a bounded select and a restart window · 6 activations and rates · 7
the load check · 8 response times · 9 hardware alarms · 10 the report · 11 diagnostics and their
tests · 12 the tests and examples · 13 Checkpoint F · 14 capacity · 15 what is trusted · 16 docs
to change · 17 commits.

| Round 2 item | Where |
|---|---|
| N1 restart and stop edges | 6.6, 7.1, unit tests in 11 |
| N2 switches in the load | 3 (`switch`), 6.2, 7.1 |
| N3 the select stretches; a bounded save | 5, 9.1 |
| N4 commits that each pass | 12, 17 |
| B2 rest: G, restarts, inside interrupts, the bound | 9.1 |
| B3 rest: the watchman | 9.2 |
| B6 rest: restart edges, request cycles, self-arms, Slack requesters, H's wakes | 6.1, 6.5, 6.6, 8.3 |
| TC trap | 9.3 |
| `TASKNEXT` steps | 4.2, 8.4 |
| the jitter fixpoint, `Rates`, `ProgramIdx` | 2, 8.5 |
| samples | 1, 10 |
| `deadline` → `due` | 16.1 |
| Checkpoint F | 13 |
| nits: DOWNRUPT, TIME2, E1005's burst, "strictly lowest", T3 latency, `per_due.wake` | 3, 6.5, 8.1, 8.3, 11 |

## 1. What is declared, and where

The jobs proposal (jobs-and-scheduler.md 2.2 and 8, approved and built) settled the spelling.
What configures a job, task or program is a **named header argument**, and the one annotation is
`@budget`, a claim about code. Header arguments are the existing `Comma<Arg>` in the item's
parentheses, as `priority:` and `every:` are, so only annotations change the grammar.

| Declaration | Where | Type | Default | Means |
|---|---|---|---|---|
| `@budget(t)` | before a `sub` or a `state`, a task's `sub run()` among them | a constant duration (`mct`, `ms`, `cs`, `s`) | none | each segment of the state, each run of the sub, or the task's run, has WCET ≤ t |
| `period: t` | job header | `time in 1cs .. 1_296_000s` | worked out | the least time between two of the job's releases where the compiler can't time them (6.4) |
| `deadline: t` | job header | `time in 1cs .. 1_296_000s` | none | each release's activation finishes within t of the release, pre-emption included (8.3) |
| `every: t` | task header (exists) | | one-shot | a periodic task's period, and its deadline (8.2) |
| `load_limit: p` | program header | `int in 1 .. 100` | 100 | the program's load, in percent of the CPU, is ≤ p (7) |
| `background: p` | program header | `int in 0 .. 99` | 0 | load the compiler can't see, in percent: counter cycle stealing beyond the clocks, downlink, DSKY, radar (7) |

```moonshot
task READ_RADAR (every: 10cs) {
    @budget(10ms)
    sub run() { altitude_rate = saturate((altitude_rate - 1) as Rate); }
}

job ROD_GUIDANCE (priority: 22, deadline: 150ms) {
    state start () { goto hold(); }
    state hold () {
        commanded = saturate((altitude_rate + 2) as Rate);
        goto wait(for: 20cs) then goto hold;
    }
}

job SERVICER (priority: 20, period: 2s, deadline: 1500ms) { … }   // wakes by wait_until (6.4)

program P66 (number: 66, load_limit: 85, background: 15) { ROD_GUIDANCE, READ_RADAR }
```

This sample, without its annotation and the new header arguments, compiles today
(notes/samples/p66.moon in the task): `READ_RADAR`'s run is 790 mct (9.26 ms), under its 10 ms
(853 mct) budget, and 4's fixes only lower it. Commit 1 adds it as `budget_fits`, and every sample
in this document is compiled against `moonshot report` before it's quoted (16).

**Grammar.** One rule changes:

```lalrpop
Item: Item = <annotations:Annotation*> <item:BareItem> => …;      // BareItem: today's Item
Annotation: Annotation = <lo:@L> "@" <name:Ident> "(" <args:Comma<Expr>> ")" <hi:@R> => …;
```

The lexer gains `"@"` beside `"@asm"` (which stays a token: `@asm` is a statement, not an
annotation). An annotation in statement position is the parser's E0002 ("expected a statement"),
like any stray token, and an `@` the lexer can't read is its E0001. Resolution knows one name,
`budget`: any other is E1001.

**`@budget`.** It takes one constant duration. It's exact or it's `~`, as every literal is
(E0209): durations are counted in thirds of an MCT (2), where 1 mct is 3, 1 ms 256 and 1 cs 2560,
so whole `mct`, `ms`, `cs` and `s` are always exact and only fractions like `1.5mct` need a `~`.
E1001 if it's on anything but a `sub` or a `state`, twice on one item, not a positive constant
duration, or on a state of `<stdlib>`.
- **A state's budget** applies to each of its segments in every job's copy: arrived, dispatched
  and woken (timing 2.5), each with the dispatch it starts with. A sub's applies to each
  instance, from entry to return. A task run's goes from T3RUPT's call to `TASKOVER`, with
  `TASKNEXT` at the task's steps (8.4).
- **A budget includes per-program runtime terms**: `dispatch` costs 98 + 60 × jobs, `TASKAT` 128 +
  90 × timers, and so on. So adding an unrelated job or task can break a budget that held. E1002's
  message lists the runtime calls in the segment with their costs, so this shows.
- **A `run` without `@budget` has no budget.** The jobs proposal gave it a 1 ms default, but a
  minimal periodic task's run is 700-790 mct (8.2-9.3 ms) today: it pays `TASKNEXT` and its end
  save. 4's fixes shrink that, but not to 85 mct. A default would also be policy. The load check
  and the task's response time bound every run, budget or not. This is a dated amendment to
  jobs-and-scheduler.md 2.2 (16).

**Header arguments** go through resolve.rs `header` and `hir::Field`, so an unknown, repeated,
mistyped or out-of-range one gets its existing error. `hir::Job` gains `period` and `deadline`;
`hir::Program` gains `load_limit` and `background`. `background ≥ load_limit` is E1006 at the
header: nothing would fit.

**`deadline`.** The word now means a job's response bound. The stdlib's `wait` keeps its saved
wake time in a parameter called `deadline`; it becomes `due` (`state wait (due: time)`), so the
word means one thing. 16.1 lists every use. Semantics 12.2's per-*state* deadline is gone: a
deadline is per job, from each release (8.3). A response bound on one state is that state's job's
`deadline` when the state starts a release's activation. Semantics says so.

**MAIN.** It comes from the prelude, so it can't declare `period:` or `deadline:`. A program whose
`state main` loops on `wait_until` gets E1003 with a note: move the loop into a declared job, and
have MAIN start it. examples/testing.moon, restart/ex16_2.moon, restart/wake_kept.moon and the
16.4 sample change this way. No gap is derived from `due + d` arithmetic.

## 2. The data model

A new pass, `analysis::load`, runs on each `Compilation`, after WCET. It has two halves.
- **Rates** (6) need only MIR (the state graphs, the `for:` gaps the `goto`s record) and `Roots`
  (who requests whom). E1003-E1005 come from this half, and it runs even when WCET fails.
- **Load, responses and alarms** (7, 8, 9) need `Timing`, and run only if WCET succeeded.

```rust
/// Time in thirds of an MCT: 1 mct = 3, 1 ms = 256, 1 cs = 2560. Every duration the language
/// writes is a whole number of these, so nothing is rounded.
pub struct Thirds(u64);

pub struct Load {
    pub rates: Rates,                  // 6: MIR and Roots only, no jitter
    pub programs: Vec<ProgramLoad>,    // one per Roots::programs entry, in that order
    pub unlisted: ProgramLoad,         // the roots in no program, checked as P00
    pub responses: Responses,          // 8.5: the joint fixpoint over every root
    pub steps: Vec<u8>,                // TASKNEXT's steps, 1..=4, per task in Roots::tasks order (8.4)
    pub alarms: Alarms,                // 9
}
pub struct Rates {
    pub jobs: Vec<JobRate>,            // in Roots::jobs order (MAIN first)
    pub tasks: Vec<TaskRate>,          // in Roots::tasks order
}
pub struct JobRate {
    pub graph: ActivationGraph,        // 6.2: without restart or stop edges
    pub loops: Loops,                  // Ratio(ρ) (6.6), None (no cycle), Sleepless(Cycle) (6.5)
    pub slack: bool,                   // the strictly lowest job's sleepless cycle (6.5)
    pub prefix: PrefixWork,            // W_s and G_min (6.6), as segment sums
    pub starts: Starts,                // 6.7
}
pub struct Starts { pub sources: Vec<(Writer, Curve)>, pub stoppable: bool }
pub enum Curve {                       // how many releases in a window: the jitter is in Responses
    Periodic { gap: Thirds, burst: u32 },
    Bounded(u32),                      // at most n, ever
    Unknown(Why),                      // a request cycle, an untimed requester, a Slack requester
}
pub struct ProgramLoad {
    pub roots: Vec<Writer>,
    pub terms: Vec<LoadTerm>,          // each task, job, interrupt, the counters, background
}
pub struct LoadTerm { pub of: LoadSource, pub rate: Ratio, pub note: Option<Cycle> }
pub struct Responses {
    pub jitter: Vec<Thirds>,           // per root, roots.rs order (Writer's index)
    pub of: Vec<Response>,             // per root and release
    pub busy: Bound,                   // the interrupt-level busy period (8.1)
}
pub struct Response { pub of: Writer, pub release: At, pub bound: Bound, pub terms: Vec<RtaTerm> }
pub enum Bound { Met(Thirds), Over(Thirds), Unbounded }
pub struct Ratio { num: u128, den: u128 } // checked arithmetic, compared by cross-multiplying
```

`Writer` is roots.rs's root type (`Job(usize)`, `Task(usize)`), `ProgramId`, `JobId` and `TaskId`
hir's, `At` and `SegmentId` wcet.rs's. A program's total, its limit, a response's deadline and the
margins are worked out from these when needed (`ProgramLoad::total()`,
`Response::deadline(&Hir)`), never stored twice. Percentages are rounded only when printed, and a
margin is printed rounded towards failing.

The **largest cycle ratio** (6.6) uses Howard's policy iteration on exact `Ratio`s, over graphs
with no restart or stop edges, so every cycle's ratio is linear. It ends at the exact optimum in
finitely many steps, and on these graphs (tens of nodes) in a few. A unit test checks it against
brute-force cycle enumeration on random small graphs.

`Load` goes in `Compilation` beside `Timing`. `moonshot report` renders it, and `--json` emits it
(10).

## 3. The runtime's interrupts, and the costs 5b adds

5a declared the calls and the `dispatch` path. 5b adds what it needs to interface.moon; costs.rs
measures each item the way it measures calls, and an undercount fails there.

```moonshot
extern interrupt T3RUPT {
    cost: …,                                        // way in, T3DONE, SETT3, RESUME
    per_due: { wake: …, disarmed: …, task: … + … * timers },
}
extern interrupt T4RUPT { cost: …, every: 12cs }   // cut to its clock: 120 ms
extern interrupt T5RUPT { cost: …, every: 10cs }   // T5IDLE: 100 ms with no T5 task
extern interrupt stub   { cost: … }                // T6RUPT, KEYRUPT1/2, MARKRUPT, UPRUPT, DOWNRUPT, RADARUPT
extern path idle        { cost: … + … * jobs }      // CHANJOB → DUMMYJOB: inhibited
extern path switch      { cost: … + … * jobs }      // a yield that switches (below)
extern path restart     { to_window: …, rest: … }  // 5.2: GOJAM to the window, the window to CHANJOB
extern path select_step { cost: … + … * timers }    // 5.1: one row of a select
extern counters         { cost: 1mct, every: 1cs, clocks: 4, overflow: 16384cs }
```

The values are placeholders until commit 2 measures them. Notes:
- **`switch`** is one switch at a yield, with its dispatch: `CHANG1` to `CHANJOB`, then the
  dispatch to the job it picks. A pre-emption is two of them, one in (the lower job yields to H)
  and one back (H sleeps or ends, and `CHANJOB` dispatches the lower job again). Both are charged
  to H's release, in the load (7.1) and in responses (8.3). H's own segment already starts with a
  dispatch, so this counts one dispatch twice; the overcount is kept for simplicity.
- **`every`** is the least time between two of the interrupt. T5RUPT always comes at least every
  100 ms: T5DISP sets TIME5 on every run, to the T5 task's period or to T5IDLE's 100 ms
  (t5disp.agc). A program's own T5 task (only through `@asm` today) has a period the compiler
  can't see, so it's a trusted declaration (15).
- **Sporadic interrupts** (`stub`, no `every`) are counted at least once in every response window
  (8), even with `background: 0`. Their rate goes under `background`.
- **DOWNRUPT** in yaAGC is one-shot: it's scheduled 20 ms after writes of both channels 034 and
  035, and comes again only if the handler writes them again (agc_engine.c 642-650). The runtime
  never writes them, so here it's a sporadic stub. A telemetry runtime that writes them on each
  DOWNRUPT would give it `every: 2cs`.
- **The counters.** TIME1, TIME3, TIME4 and TIME5 each take one MCT every 1 cs, and TIME1's
  overflow into TIME2 takes one more every 16384 cs. `counters(w)` is
  `4 × ⌈w / 1cs⌉ + ⌈w / 16384cs⌉` MCT.
- **Handlers include their exit.** Each handler's cost runs to its `RESUME`, and includes its
  `exit_to_ownend` where it drops the job.
- **`inhibited` costs** stay equal to path costs (timing 12). That overstates a stretch that
  releases inside a routine, but never understates one.

## 4. WCET over-approximations to fix first

Draft 1 excused large numbers that are the analysis's own. Fix these before any check counts
against a test:

1. **A task's end save tests every task's requests.** `lower.rs apply_requests` reads
   `self.reached().requests` and `named_rows`, which cover the whole interrupt context, so every
   task's save tests (and is charged for) every request bit any task makes. Fix: lowering uses the
   root's own `Roots::requested` entry, so a task tests only the rows it names. This changes code,
   not just cost: each task's save gets smaller.
2. **`TASKNEXT` is charged for 4 steps (250 mct).** Its interface cost becomes
   `cost: a + b * steps`, a parameter like `timers`. `Timing` keeps each task's run as a sum with
   `TASKNEXT`'s `steps` term left open (`Cost::linear`, as `timers` is today), and evaluates it
   with `steps = 4` until `Load` has its fixpoint (8.4). From commit 6, E1002, the report and the
   harness's measured-≤-static check all evaluate it at the task's fixpoint value; the restart
   sweep compares the first run after a restart against `steps = 4` (15).
3. **Each state-entry yield is charged a full switch.** Today that's `CHANG1`'s path plus two
   dispatches, 498 mct with 2 jobs (notes/samples/p66.moon: `dispatch 218 + 6 + CHANG1 56 +
   dispatch 218`). The fix:
   - a yield's edge in a segment costs its no-switch path: `CCS NEWJOB` with NEWJOB at +0, then
     `TC`, a few mct;
   - the switch is a new piece kind, `Switch` (3), charged to the higher job's release (7.1, 8.3);
   - the harness checks a yield that switched against `Switch`, and one that didn't against the
     yield's edge;
   - lower-job blocking (8.3) includes one `switch`: the released job waits for the lower job's
     next yield and its switch.
4. **Wording.** Draft 1's "4.7 ms" was MARK, a one-shot task. A minimal 1 cs periodic task alone
   is 700 mct (8.2 ms), and 1327 mct beside a second one, which is fix 1's cost.

The commit's tests check that each fix lowers the bound and that every program run still has
measured ≤ static.

## 5. The runtime change: a bounded select, and a restart window (N3)

The Rupt Lock (9.1) bounds every inhibited stretch at 29 ms (2474 mct) in a program with no T5
task. Across all 313 programs, three stretches are over it, and all three are a select's save:

| Program | Longest stretch | Of it, the select walk |
|---|---|---|
| select_save.moon | 5192 mct (60.8 ms) | `SELECTP` 2923, 3 × `JOBSTOP` 227, 3 × `JOBSTART` 41, `TASKARM` 579 |
| restart/ex16_5.moon | 3835 mct (44.9 ms) | `SELECTP` and the rows it ends and starts |
| restart/select_once.moon | 3831 mct (44.9 ms) | the same |

The next longest are 2109 mct (abort_in_abort.moon) and 2061-2065 mct (overlay_programs.moon,
select_stops.moon, examples/programs.moon), also selects. `SELECTP` grows as 57 × jobs + 192 ×
tasks + 67 × timers², so larger programs only make this worse. A select today runs its whole walk
inside one save, under `INHINT`, and the save is one stretch. That is a real latent runtime bug:
on yaAGC a select whose stretch covers T5RUPT's due time trips the Rupt Lock, and the tests pass
only because none of them selects in that phase. The fix is in the runtime, not an exemption in
the check. E1009 lands only after it, with these three programs green and unedited (17).

### 5.1 A select in steps

A select's save does only what is per program, and leaves the per-row walk to be done in steps,
each its own short stretch:

1. **In the save (under `INHINT`, as now):** write `SELPROG` and `MODREG`, then write `SELTODO`,
   one bit a row, with a bit set for every job row and task row that some program lists (a
   constant mask from the tables; ⌈(jobs + tasks) / 14⌉ words). These are unconditional writes.
   Then the save does its own row's step (below), so its `OWNWORD` test sees whether the select
   stopped it, as today.
2. **A step** takes one row whose bit is set, does what `SELECTP` does for that row today
   (`ENDROW`, `JOBSTRTA`, `TASKNOW` or `TASKDSRA`, by the row's membership in `SELPROG`), and
   *then* clears its bit. Each row's action leaves what a second one would (`JOBSTRTA` and
   `TASKNOW` do nothing to a running job or an armed task; `ENDROW` and `TASKDSRA` leave 0), so a
   step can be done twice.
3. **Who does the steps:**
   - the selecting job, right after its save returns: `TC SELSTEPS`, a loop of `INHINT`, a step,
     `RELINT`, until `SELTODO` is 0;
   - `CHANJOB`, before it picks a job: the same loop. So no job is dispatched while a walk is
     under way, and a walk is finished even when its selector was a task, stopped itself, or was
     ended by a restart;
   - **catch-up:** every runtime routine that changes a row first does that row's step if its bit
     is set. These are `JOBSTART`, `JOBSTOP`, `ENDROW`, `JOBWAKE` and T3RUPT's wake of a job, and
     `TASKARM`, `TASKAT`, `TASKDSRM`, `TASKNEXT` and T3RUPT's run of a task. The test is `CA
     SELTODO`, `MASK`, `BZF`, about 5 mct, added to each routine's cost.
4. **The abort path.** `SELRET` and ABTFIN's "finish the select under way" go. ABTFIN ends the
   root (catching its row up first) and selects the staged program, and that select rewrites
   `SELPROG` and `SELTODO`. So a dropped save's select is replaced by the one that must win, before
   any step runs.

**Why it's equivalent to today's atomic select.** Each row's step happens before any later action
on that row: a later save or task run catches it up first, and nothing is dispatched until all of
them are done. Rows are independent: a step changes only its own row's words and its own timer
entry, and the timer list orders ties by armed word, not by arm order (kb
scheduler-runtime-runtime-sched-traps, 1). So the result is the one an atomic walk at the save
would give. The selecting job itself may run between its save and its last step. It's the only job
that can, and it runs its own steps before it goes on.

**Restarts (REDOSAVS).** The kb rule (a-save-routine-must-not-test-a-word-it) says a save tests a
word only after an unconditional write of it. The select's save writes `SELTODO` unconditionally
and only then tests its own row's bit, so it keeps the rule, and a redo reaches the same state. A
catch-up in a *later* save tests a bit that the save didn't write first. That is the one exception
to the rule, and it's safe for a reason the rule doesn't cover:
- the bit goes from set to clear only after the step has been applied, and the step can be done
  twice;
- so if a GOJAM comes before the clear, the redo finds the bit still set and applies the step
  again, and nothing else has touched the row in between (the save is under `INHINT`, and the
  restart path's task walk only relinks armed entries);
- if it comes after the clear, the redo finds it clear, and the step's effect is already there.

Either way the redo reaches the state the first pass would have. A step outside any save (in
`SELSTEPS` or `CHANJOB`) isn't a save, so REDOSAVS never reruns it. A GOJAM in one leaves its bit
set, and the next step does it again. The kb entry is updated to state this exception and its
proof (16).

A step runs no program code, only the runtime's row routines, so a restart loop through one would
be a runtime bug. It isn't counted against a root. A new restart program, restart/select_steps.moon,
selects with a task that arms and disarms rows of both programs mid-walk. Under the full sweep a
GOJAM at every instruction of the save, the steps and the catch-ups must leave exactly the rows
the selected program lists.

**What it costs.** A select does the same work as before, plus the mask tests. Its longest stretch
is the save's own work plus one step, where today it's the save plus the whole walk. For
select_save.moon that's about 1150 mct: 488 of the save's own work, about 30 for the new writes, a
step of at most `TASKARM`'s 579, and the 398 of the dispatch after the leave. Commit 4 measures it.
A step costs at most about 200 + 67 × timers mct, as one `TASKNOW` with the mask scan.

### 5.2 A restart window

A GOJAM clears every pending interrupt request (agc_engine.c, the 08/19/17 change), and the
restart path runs under `INHINT` from GOPROG to `CHANJOB`. It re-initialises the counters, empties
the timer list, redoes the pending save and relinks the tasks, which is `O(tasks²)`: about 1440
mct with 7 tasks before any save is redone (kb scheduler-runtime-runtime-sched-traps, 3). So the
path itself is a long interrupt-free stretch, and after a GOJAM cut a long stretch, the two add
up.

So the restart path gets **one window**. Right after `RSTEMPTY`, in every entry (GOPROG, POWERUP,
ENEMA, RSTCHK), it does `RELINT`, waits until the first T3RUPT has been taken, then does `INHINT`
and goes on. At that point no job is current, the timer list is empty and every wake is disarmed,
so T3RUPT finds nothing due and resumes. `RSTHW` sets TIME3 to POSMAX, so that T3RUPT comes at
TIME3's next count, within 1 cs. TIME4 and TIME5 are set to come no sooner than 20 and 30 ms, so
only T3RUPT and a stub can come in the window. The wait spins on TIME3 leaving POSMAX. Its loop
has a TCF and a non-TC instruction, so the TC Trap can't trip there (9.3).

This costs a restart at most 1 cs, which the timing tests across a GOJAM already allow for, since
they're measured from GOPROG to RSTGO (kb, 3). It splits the restart path in two:
- `restart.to_window`: GOJAM through RSTHW and RSTEMPTY. It's short (`O(jobs)`), and costs.rs
  asserts it's under 1 cs.
- `restart.rest`: from the window to `CHANJOB`'s dispatch. That's the root count, ABTFIN, the
  pending save's redo, the job walk, the task walk, V37KLEAN on a whole-program abort, and, on a
  fresh start, the zeroing and PROGINIT. It's a stretch like any other, checked in 9.1, with the
  program's largest save and its PROGINIT in it.

## 6. Activations and how often they come

A **release** starts a root's activation: a task's run, or a job's code from a start or a wake to
its next sleep or end. Another job can't pre-empt an activation except at yields (8.3). A deadline
is counted from the release.

### 6.1 Tasks

Arming an armed task does nothing; only a disarm followed by an arm moves its grid. So:
- **A periodic task** runs at most once every `every` while armed. Each time its requesters can
  disarm it and arm it again, it can also run once off the grid. Its curve is its grid plus the
  disarm-and-arm pairs' curve (6.7).
- **A one-shot task** runs once for each arm (`arm`, `schedule_at`): its requesters' curve.
- **A task that arms itself.** A periodic task arming itself in its end save does nothing: it's
  armed (`TASKNEXT` re-armed it before the save). A disarm and an arm of itself in one save move
  its grid to the arm's offset, so its gap is the least of `every` and that offset. A one-shot
  that re-arms itself takes as its gap the least `in:` offset, by range analysis. An offset under 1
  cs would run it again in the same T3RUPT batch: E1005. An `at:` whose least distance from now the
  compiler can't bound is E1003, whose help names `in:` with a bounded offset (a task has no
  `period:` to declare).

A task's work per run is its run's WCET (with `TASKNEXT` at its steps, 8.4) plus T3RUPT's
`per_due.task`, plus T3RUPT's own `cost` once per run, since in the worst case each run is its own
batch.

### 6.2 Jobs: the activation graph

Each job's code is a graph of its states (in that job's copy). It is built from MIR per job:
- **Nodes.** One node per state instance, with the WCET of its segments from `Timing`: arrived,
  dispatched and woken.
- **Transitions.** An edge `S → T` for each `GotoState` in S, weighted with T's arrived segment,
  or its dispatched one if it has none. A `goto` into a state with exits continues, at that
  state's `exit`, to the arm of *that* site. That holds when the state exits from its own body,
  as both waits do. Otherwise it continues to any of its sites' arms, which over-approximates.
- **Sleeps.** In each wait, the edge from its entry segment to its woken segment is a sleep. Its
  weight is the woken segment, plus T3RUPT's `per_due.wake`, plus 2 × `switch` when the program
  has a lower job than this one (3, N2). Its gap comes from the `goto` that entered it (6.3).
- **Start and ends.** The start node is point 1, with its dispatched segment, plus 2 × `switch`
  as above. The ends (`done`, `goto $program::…`, aborts, `restart`) have no successor.
- **No restart or stop edges.** Draft 2 added an edge from each end (or every node) back to the
  start, and summed its gap with the cycle's sleeps. That's unsound (N1): a start that arrives
  while the job runs is dropped (sched.agc, JOBSTRT3), so a cycle through a restart can take as
  little as the larger of the start gap and the run, not their sum. Starts are counted separately
  (6.6).

### 6.3 A sleep's gap

`goto wait(for: d)` saves `due = now + d` from the clock (TIME2, TIME1). It sleeps until the
T3RUPT that finds `due` reached, and T3 and TIME1 count in the same scaler phase: yaAGC increments
TIME1 and TIME3 on the same tick (agc_engine.c 2112-2131). So a wake happens at a tick, at or
after the tick where the clock reads `due`.
- If the previous release was a wake (and so at a tick), `now ≥` that tick, and the next wake's
  tick is at least `d` later.
- If the previous release was a start, which may be between ticks, the next wake can come as
  little as `d − 1cs` after it.

So the gap between *the ticks that release* two activations is `d`. The time from a release's tick
to the job actually running is release jitter (8). On a cycle, every sleep's gap is `d`. A first
wake after a start has gap `d − 1 cs`, which 6.6 counts once per start.

`d` is the `for:` argument's least value by range analysis, recorded on the `goto` when it lowers.
It's known when that is at least 1 cs. `wait_until(time: t)`, a `for:` that can be under 1 cs, and
a sleep in `@asm` have no gap the compiler knows.

### 6.4 Where a period comes from

A job must declare `period:` when the compiler can't bound how often it's released. That's when
either:
- a cycle of its activation graph passes an untimed sleep (a `wait_until`, an unbounded `for:`, an
  `@asm` sleep); or
- its starts have an `Unknown` curve (6.7), and 6.6's run bound doesn't cover them.

Then the declared `period` is the gap of *each* untimed sleep, even when one cycle has several, and
the least gap between two starts the compiler can't time. The report lists it as trusted. Without
one it's E1003, naming the sleep or the requester. Where everything is timed, `period:` is E1004:
there's nothing for it to declare.

**Checked where it can be.** A `wait_until` whose time has passed wakes at once. So a job that
declares `period:` must also have each activation that follows an untimed sleep finish within
`period` of its release, or the next one can come sooner. Its response is checked against `period`
like a task's against `every` (E1008, 8.2), even without a `deadline`.

### 6.5 A cycle with no sleep

A cycle with no sleep means the job can run forever without sleeping. Its load has no bound, and no
job of lower priority runs. It's E1005, with the cycle, **except in the strictly lowest-priority
job**. Nothing runs below that job, so its sleepless cycle is the job taking the slack:
- **"Strictly lowest"** is per program set: in every set of roots that can run together (7.2),
  no other job has its priority or a lower one. MAIN is in every set, so a Slack job must be below
  MAIN as well as below each program's jobs. Two lowest jobs at the same priority starve each
  other, so that's still E1005.
- Its `slack` is set, and it isn't in the load sum (7).
- It's still blocking for every other job, through its longest run between switch points (8.3).
- It's still under the Night Watchman (9.2).
- **Its requests have no rate.** A start, stop or arm that a Slack job's sleepless cycle can commit
  comes with an `Unknown` curve (6.7). For a job it requests, that's E1003 unless 6.6's run bound
  covers it. For a task it arms, or disarms and arms, it's E1005 on the Slack job's cycle, naming
  the task: a task has no `period:` to declare.

A `period:` doesn't help a sleepless cycle: it says how often releases come, not how long one is.
(Draft 2's "burst with no gap" in E1005 is dropped: 6.7 counts bursts, and none is an error.)

### 6.6 A job's utilisation, with starts (N1)

Let ρ be the **largest cycle ratio** of J's activation graph (6.2): over its cycles, the work on
the cycle over the sum of its gaps. These cycles have no restart edges, so ρ is a standard linear
ratio, and Howard finds it (2). No cycle gives ρ = 0; a sleepless one is 6.5.

Then each start adds at most one **prefix**:
- `W_s` is the most work on a simple path from the start node to a node where a run can end: an end,
  or any node if another root can stop J (`Starts::stoppable`).
- `G_min` is the least sum of sleep gaps on such a path, to an end. It's ∞ if no end is reachable
  and J can't be stopped, and 0 if it can be stopped.

```
U(J) = ρ + (W_s + ρ × 1cs) × S(J)

S(J) = Σ_R burst_R / gap_R                       (the starts' long-run rate, 6.7)
       capped at 1 / (G_min − 1cs) when G_min > 1cs
```

**Why it's sound.** Take any long window. Each run of J (a start to its end or stop) is a walk in
the graph. Remove simple cycles from the walk until a simple path is left. Each removed cycle `c`
has work ≤ ρ × gaps(c). The gaps of the removed cycles fit inside the run's length, short by at
most 1 cs for the first wake after the start (6.3). What's left is a simple path from the start,
so its work is ≤ `W_s`. So a run of length L does at most `W_s + ρ × (L + 1cs)`. The runs don't
overlap, so their lengths add up to at most the window. Starts take effect at most at rate S. A
start that comes while J runs is dropped, and a run that can't be stopped lasts at least `G_min −
1cs`, which gives the cap. Summing gives U.

**Why not the largest ratio over cycles through a restart edge.** That ratio has
`max(start gap, the cycle's own gaps)` in its denominator. That's not linear, and the cycles that
loop an inner sleep before ending can beat both the inner ratio and the start ratio. Example:
starts every 10 cs; the run is a start node of work 1 and an end, with an inner loop of work 1 and
a 10 cs sleep. ρ = 0.1 per cs and `W_s / gap` = 0.1, but a run that loops once and ends does 2 units
every 10 cs: 0.2. U gives exactly 0.2 (`ρ + W_s × S` = 0.1 + 0.1). It's a unit test, as is the
round-2 example: a task every 10 cs starts J, whose run is a 9 cs wait and an end. J's starts come
every 10 cs, not every 19 cs, and U is `W / 10cs`.

**When the starts are `Unknown`** (a request cycle, an untimed requester, a Slack requester): if J
can't be stopped and `G_min > 1cs`, the cap alone bounds S, and that's harmless. That's how a job
in a request cycle with its own sleep needs nothing declared, which fixes draft 2's contradiction
between the request-cycle rule and 5.4 (B6). Otherwise J needs `period:`, which is then its least
start gap (6.4), or it's E1003.

A job that's started a bounded number of times, and has no cycle, has U = 0, and appears in the
responses as a one-off (8.3). A `slack` job is left out.

### 6.7 Arrivals: requests, chains, and jobs started more than once

A root is started (or armed) by the roots whose code commits a request at a save. A start of a
running job is dropped (semantics 17, 12), and a stop then a start makes a new activation:
- **One activation, several saves.** A requester's activation can pass several saves that each
  commit a start of J, one per state. If J ends, or is stopped, between two of them, J starts
  twice with almost no gap. So a requester R has `burst_R = n_R`, the most request-committing saves
  on any path of R's activation that request J.
- **Several requesters.** Their curves add.
- **A requester's curve** is its own release curve times its burst:
  - a task requester takes its `every`;
  - a job requester takes its release curve: the least time between two of its activations that
    request J, from its cycle, or its starts' if the request is in a prefix;
  - a requester that runs once, such as MAIN or an abort program's job, gives `Bounded(n_R)`;
  - a select or abort that starts a program's jobs is a request by the selecting root, with that
    root's curve. An abort path is a request by no root: a failure isn't a rate (15). So an abort
    program's jobs are `Bounded` by the number of aborts.
- **Chains** (A starts B, B starts C) are computed in topological order of the request graph.
- **A cycle in the request graph** (A starts B, B starts A, or a task that arms the job that arms
  it) gives each root on it an `Unknown` curve, which 6.6 resolves: a root on it with its own sleep
  on every path to an end, and no stopper, needs nothing.

The window form, which responses use (8): J's starts in any window of length w are at most
`Σ_R burst_R × ⌈(w + J_R) / gap_R⌉`, where `J_R` is the start's jitter (8.5). Each requester's term
is counted with its own gap and burst. The load (6.6) uses the long-run slope `Σ_R burst_R / gap_R`,
never the least `gap_R / burst_R`, which would undo the sum (B6).

## 7. The load check

### 7.1 Each root's rate

- A task: work per run (6.1) times its runs' long-run rate (its grid's `1 / every` plus its
  disarm-and-arm pairs', or its arms').
- A job: U(J) of 6.6. Each release's 2 × `switch` (N2) is in the graph's weights, and in `W_s`
  through the start node.
- An interrupt with `every`: `cost / every`. The counters: 4 MCT a cs, plus TIME2's.

### 7.2 The sum

For each declared program, the roots that can run while it's selected are its own and every root in
no program (MAIN, and what only it starts): those run on through selects, and an abort doesn't end
them. The roots in no program, alone, are checked as P00, at the defaults.

```
load(P) =  Σ tasks T of P        work(T) × rate(T)
         + Σ jobs J of P         U(J)                   (wakes' T3RUPT cost and switches included)
         + Σ interrupts I with every    cost(I) / every(I)
         + counters
         + background(P) / 100
```

If this is over `load_limit(P) / 100`, E1006 says by how much, and gives the terms (11).

## 8. Response times

### 8.1 Interrupt-level blocking, the busy period, and T3 latency

Nothing pre-empts code that runs with interrupts inhibited. So the **interrupt blocking** `B_int`
is the longest of:
- every inhibited stretch in job code (`Timing.stretches`), including the dispatch after a leave;
- the runtime's own: `dispatch`, `idle`, `switch` and `select_step` (with a catch-up);
- `restart.rest` (5.2), since guaranteed interrupts must come in time after a restart too.

A stretch with no bound (`Stretch.wcet` None: it reaches the exit or a restart) isn't blocking,
since nothing after it is the program's.

**The interrupt-level busy period** `I_busy` is the longest time interrupt-level work runs, or
waits, back to back. It's the least fixpoint of

```
I = B_int + Σ_{tasks T} runs_T(I) × work(T)
          + Σ_{jobs J} wakes_J(I) × per_due.wake
          + Σ_{interrupts K with every} ⌈(I + J_K) / every(K)⌉ × cost(K)
          + Σ_{sporadic K} cost(K) + counters(I)
```

`runs_T(w)` and `wakes_J(w)` are the window forms of 6.1, 6.7 and 8.3. This includes tasks that
come due again while a batch runs: T3RUPT's loop runs them in the same batch. If interrupt-level
utilisation is ≥ 100% it diverges, and the responses that depend on it are `Unbounded`. That is
also a load over 100%, so E1006 reports it. I_busy is used only for responses. The Rupt Lock check
is per handler (9.1).

**T3 latency** is the time from a task's or a wake's due tick to the end of the interrupt-level
busy period that contains it. It's bounded by `I_busy`. A wake's T3RUPT work (`per_due.wake`) is
part of it, so it's in the woken job's release jitter, not in its `C(a)` (8.3). The load counts it
once, on the sleep edge (6.2).

### 8.2 Tasks

Tasks run back to back in T3RUPT, by due time, not by priority. So every other item at interrupt
level can come before a task T:

```
R(T) = B_int + work(T)
     + Σ_{K ≠ T at interrupt level} ⌈(R(T) + J_K) / gap(K)⌉ × work(K)
     + Σ_{sporadic K} cost(K)
     + counters(R(T)) + background × R(T)
```

R(T) is measured from T's due tick. A periodic task's grid has no release jitter, so none is added
for T itself. A one-shot task's due time inherits its arming root's jitter (8.5), as `J_T` in
others' sums. A periodic task must have `R(T) ≤ every(T)`, or E1008 gives the terms and by how
much. That condition is sufficient, not necessary. `TASKNEXT` skips a run only when the run *starts*
more than one period late, but `R ≤ every` also keeps runs from overlapping and gives
`TASKNEXT` one step (8.4). A one-shot task has no deadline. The iteration stops once it passes the
deadline. If the other interrupt-level utilisation is ≥ 100%, the bound is `Unbounded`.

### 8.3 Jobs

Jobs switch only where one yields, sleeps or ends (`CHANG1`, `SLEEPJOB`, `ENDOFJOB`, a leave). At
job level the scheduler is cooperative, and the compiler places the yields. So a released job first
waits for the running lower job to reach its next switch point and take its switch. 5b adds one
measure to `Timing`: per job, its **longest run**. That's the longest path between two switch
points (a segment's start or a yield's return, up to a yield's call, a sleep or a leave), found
like a segment with yields as ends.

For a job J and each of its releases a (its start and each wake), with work `C(a)` (the longest
path from a to its next sleep or end, through yields at their no-switch cost):

```
R(a) = J_a                                                                   (release jitter, 8.5)
     + max_{L ≤ prio J, L ≠ J} (longest_run(L) + switch)                     (one lower job)
     + C(a)
     + Σ_{H > prio J, or = and H ≠ J; not Bounded}  rel_H(R(a)) × (C_max(H) + 2 × switch)
     + Σ_{H > prio J, Bounded(n)} n × total(H)
     + Σ_{K at interrupt level} ⌈(R(a) + J_K) / gap(K)⌉ × work(K)
     + Σ_{sporadic K} cost(K) + counters(R(a)) + background × R(a)
```

- `rel_H(w) = starts_H(w) + wakes_H(w)`. `starts_H(w)` is 6.7's window form. `wakes_H(w)` is
  `starts_H(w) + ⌈(w + J_wake(H)) / d_min(H)⌉`, where `d_min(H)` is the least sleep gap on H's
  cycles (B6). That counts one first wake per start, which may come 1 cs short, and the rest at
  least `d_min` apart. With no sleep on a cycle the second term is 0.
- `C_max(H)` is H's largest activation, and `total(H)` a bounded job's longest path from start to
  end.
- Equal priorities count as higher. The order between them is the job table's, which the program
  doesn't control.
- The lowest job's `slack` cycle counts here as one lower job's `longest_run`, like any other.
- `C(a)` for a wake doesn't include `per_due.wake`: that's in `J_a`, through T3 latency (8.1).

A job with `deadline: D` must have `max_a R(a) ≤ D`, or E1007 names the release, by how much, and
the terms. A job that declares `period:` is checked against it for the releases after untimed
sleeps (6.4), with E1008.

### 8.4 `TASKNEXT`'s steps: a joint fixpoint

`TASKNEXT` (timers.agc 357-394) steps a periodic task's due time by `every` until it isn't before
now, at most 4 times, then falls back to now. A run whose `TASKNEXT` call comes `x` after its due
tick takes `max(1, ⌈x / every⌉)` steps. So with `R_N(T)` the response from T's due tick to its
`TASKNEXT` call, measured like R(T) (8.2) but with only the run's work up to that call:

```
k_T = min(4, max(1, ⌈R_N(T) / every(T)⌉))
```

`R ≤ every` gives `k_T = 1`. There's no jitter term: the due tick is on T's grid, so jitter would be
counted twice.

Every task's cost depends on its own `k`, and its response depends on every other task's cost, so
the `k`s are solved together. Start with every `k_T = 1`. Compute every response with those costs,
take each new `k_T`, never below the old one, and repeat until none changes. Costs grow with `k`,
responses with costs, and `k` with responses, so the iteration is monotone. It stays in
`{1..4}^tasks`, so it ends, at the least fixpoint.

**Why it's sound**, by induction on the order of runs. Suppose every `TASKNEXT` call before time t
took at most its task's `k` steps. Then all interrupt-level work before t cost at most what the
analysis charged, so a run whose `TASKNEXT` call is at t was delayed at most `R_N(T)`, and it takes
at most `k_T` steps. Nothing before the first run took any steps. This holds whatever E1008 says:
`k` comes from the response, not from the check. At 4 the cost is `TASKNEXT`'s full cost, where its
own loop stops.

The exception is a restart. Due times survive one, so the first run after it can be up to 4 periods
late (15). `Load.steps` holds each `k_T`. E1002 on a task's run, the report and the harness evaluate
`Timing`'s open `steps` term with it (4.2). The restart sweep checks the first run after each GOJAM
against `steps = 4`.

### 8.5 Jitter: a joint fixpoint over every root

A start takes effect at the requester's save, so its jitter is the requester's own jitter plus the
requester's response up to that save. A one-shot task's arm is the same. A wake's jitter is T3
latency (8.1), and a first wake after a start adds 1 cs (6.3). Jitters feed every response through
`⌈(w + J) / gap⌉`, and responses feed jitters, across priorities and programs.

So they're solved together, after WCET and the `k`s of 8.4 (which use the jitters of one-shot
tasks, so 8.4 and 8.5 iterate as one loop). Start with every jitter 0. Compute every response, take
each new jitter, never below the old one, and repeat. Each step is monotone, so this climbs to the
least fixpoint if there is one. It stops:
- when nothing changes;
- or when a response or jitter passes 1_296_000 s (the largest `time`), or after
  4 × (roots + 1) rounds. The roots still changing are then `Unbounded`, and so is everything whose
  response depends on them. That's conservative, so it's sound.

`Rates` (6) holds no jitter. It needs only MIR and `Roots`, so E1003-E1005 never wait on WCET.

### 8.6 What the analysis assumes about the scheduler

The compiler provides facilities, not policies, and the runtime owns scheduling. But a response
time is a fact about one scheduler, so the analysis models this runtime's: fixed priorities;
switches only at yields, sleeps and ends; a T3RUPT batch by due time; an absolute-time wake list; a
select done in steps before any dispatch (5.1); and the interface's costs. That model is written
down here and in semantics 12.3. It's where the AGC bends the principle: a different scheduler
would need a different analysis, just as it would need a different `CHANJOB`. Two smaller bends are
the default `load_limit` of 100, and the lowest-job exemption of 6.5. Neither is a choice the
analysis makes for the program: 100% is the CPU, and the slack is what's left. The compiler checks
only what's declared, plus what makes those checks mean something (a bounded activation, a known
period) and what the hardware enforces (9).

## 9. The hardware alarms

Each check comes from yaAGC's model of the alarm (agc_engine.c 1990-2110, 3440, checked against
virtualagc 0cfe36b). The scaler ticks every 0.3125 ms. These are **hardware limits, not
policies**: the computer restarts when one trips, whatever the program wanted. So the checks are
errors everywhere, with no header and no exemption.

### 9.1 Rupt Lock (E1009)

At scaler phase 0400 of every 160 ms, yaAGC sets `RuptLock` and `NoRupt`. Each instruction then
clears one of them: `NoRupt` if it runs inside an interrupt, `RuptLock` if it runs outside one. If
either is still set at phase 0300, 140 ms later, the alarm trips and the computer restarts. A
`RESUME` counts as outside, because yaAGC clears `InIsr` before it updates the flags (line 3440).
So the alarm trips on 140 ms with no interrupt instruction at all, or on one handler running
140 ms without reaching its `RESUME`. A GOJAM doesn't clear either flag.

**The guaranteed gap G.** T5RUPT comes at least every 100 ms with no T5 task (T5IDLE), or every T5
period with one, and T4RUPT every 120 ms. So the longest time between two interrupts that are always
due is

```
G = min(max(100 ms, T5 period), 120 ms)
```

That's 100 ms for every program today. A T5 task (only through `@asm`) has a trusted period (15). A
shorter T5 period isn't credited.

**The checks.** Each uses a margin `m = 1 ms` for the 0.3125 ms phase step and the counter cycles a
140 ms window holds (about 57 MCT, 0.67 ms).
1. **Stretches, and a GOJAM in one.** Suppose the last interrupt instruction ran at t, and the next
   guaranteed interrupt comes due at t + G inside an inhibited stretch S. The interrupt comes when
   S ends, at about t + G + S. If a GOJAM cuts S instead, it clears the pending request. The
   restart then takes interrupts at its window (5.2), which comes within 1 cs of the GOJAM, since
   `restart.to_window` is under 1 cs. Any stretch can be cut, so every stretch S must have

   ```
   G + S + 1cs + m < 140 ms,  that is  S < 29 ms with G = 100 ms:  S ≤ 2474 mct
   ```

   So the test isn't S ≤ 3413 mct (draft 2's 40 ms): it's S ≤ 2474 mct, compared exactly in
   thirds (29 ms is 7424 thirds, and 2474 mct is 7422).
2. **The restart path.** After the window's T3RUPT, the next guaranteed interrupt is T4RUPT, due at
   most 30 ms after RSTHW. `restart.rest` is one stretch (5.2), with the program's largest save
   redone in it. So `30 ms + restart.rest + m < 140 ms`. And if a GOJAM cuts it, the next restart's
   window comes within 1 cs, which check 1's form covers: `restart.rest + 1cs + m < 140 ms`.
3. **Inside interrupts.** Every `RESUME` clears `RuptLock`, so what must stay under 140 ms − m is a
   single handler run, not the busy period: T4RUPT, T5RUPT with its task, a stub, and one T3RUPT
   batch. A batch runs every task and wake due while it runs, so its bound is the least fixpoint of
   `b = cost(T3RUPT) + Σ_T runs_T(b) × work(T) + Σ_J wakes_J(b) × per_due.wake`.

E1009 reports the stretch or the handler, its bound and by how much it's over. It replaces 5a's
rupt-lock warning. Its tests (11) include two yaAGC programs: one whose stretch is just over the
bound, starting just before T5 comes due, which trips; and one just under it, which doesn't.

**What this finds.** Before 5's change: select_save, select_once and ex16_5 (5's table), and
nothing else, as every other program's longest stretch is at most 2109 mct. After it, none of these,
which commit 4 shows before E1009 lands in commit 6.

### 9.2 Night Watchman (E1010)

At phase 04000 of every 1.28 s, yaAGC sets `NightWatchman`. Any access to address 067 (NEWJOB)
clears it (agc_engine.c 675-678). If it's still set 640 ms later, the alarm trips. The runtime
accesses NEWJOB in `CHANJOB` (sched.agc 151), the idle loop `ADVAN` (262, 267), `JOBSTART` and
`JOBWAKE` (413, 442), T3RUPT's wake (timers.agc 483), and at every yield (`CCS NEWJOB`).

A job's code can go 640 ms without one of those only inside a run between switch points. So for
each job, `longest_run(J)` (8.3) plus the interference in that window must be under 640 ms − m.
Higher jobs' runs don't count, because a switch to them accesses NEWJOB. Interrupt-level work does:

```
W = longest_run(J) + Σ_{K at interrupt level} ⌈(W + J_K) / gap(K)⌉ × work(K) + counters(W) + background × W
W < 640 ms − m
```

T3RUPT's wakes would clear the watchman too, but no wake is guaranteed, so they aren't counted.

**The touch (B3).** A one-job program has no yields, and a restartable job's committed actions have
none (W0008). A sleepless state cycle in either can run forever with no NEWJOB access, so no bound
of W holds. So yields.rs gains one rule: at each **state entry on a sleepless state cycle** (6.5)
that gets no yield, lowering emits a bare access, `CA NEWJOB`. It costs 2 mct. It's a read, so it
makes no restart point and has no effect under the once rule (E0412). This needs yields.rs's
`at_entry()`, one global flag today, to become per state. Loop heads get nothing: a loop inside a
segment is bounded by its WCET, so E1010 checks it as part of `longest_run`.

A bare access in W0008's quiet loops was considered, and not taken. Such a loop is bounded, so
E1010 checks it. A touch would hide a 640 ms run with no switch point, which is a response-time
problem for every other job as well as a watchman one. E1010's help names the remedy: split the
work across states, so a state entry comes at least every 640 ms (in a one-job program or a
committed action), or let the job yield (a multi-job program yields at loop heads outside committed
actions).

E1010 names the run and the amount over. Its must-fail test is a one-job program whose one state
runs a bounded loop of about 700 ms. On yaAGC that trips, and statically it fails E1010. Its
passing twin splits the loop across two states and gets the touch. This replaces semantics.md:1063's
account of the watchman.

### 9.3 TC Trap (no new diagnostic)

yaAGC arms the trap at scaler phase (037) 020 and checks it at 000, so each window is 5 ms (426.67
mct). It trips when the window held no instruction that sets yaAGC's `ExecutedTC`, or held only
such instructions. Those are TC, TCF, CS, DXCH, TS and XCH; the instruction after a BZF, unless it's
EXTEND; and an INHINT or RELINT right after a BZF or BZMF. EXTEND, INHINT and RELINT on their own
don't set it.

So two runs must each be shorter than the window less the counter cycles it can hold. That's about
17 MCT, so the limit is 410 mct:
- the longest run with no `ExecutedTC` instruction;
- the longest run with only `ExecutedTC` instructions. Lowered code has short ones: a loop of `CS`,
  `TS` and `TCF` is all of them.

A new LIR verifier checks both on every program, from the op costs, through loops (a cycle in the
control flow made only of `ExecutedTC` instructions fails at any length). costs.rs checks the
runtime, the restart window's spin (5.2) among it, the same way. A violation is a compiler or
runtime bug, not a diagnostic. In `@asm` the verifier's finding is E0307's family (timing 12): the
block is refused.

## 10. The report

`moonshot report` gains a `Load:` section after `Timing:`, for each checked program. `--json` emits
the same as `Load` (2). A sketch from notes/samples/p66.moon, with today's segment WCETs (4's fixes
lower them) and placeholder interrupt costs:

```
Load (worst case, of the CPU):
  P66: 40.2% of its load_limit 85%, 44.8% to spare
    READ_RADAR      task    790 mct every 10 cs                          9.3%
    ROD_GUIDANCE    job    2558 mct a cycle of 20 cs                    15.0%
                           (hold → wait → wait.woken → hold.then.elapsed)
    T4RUPT, T5RUPT, counters                                             0.9%
    background      declared                                            15.0%
    responses: READ_RADAR 1.1 cs of 10 cs (every) · ROD_GUIDANCE 6.3 cs of 15 cs (deadline)
    rupt lock: longest stretch 17.9 ms of 29 ms (in MAIN's select) · T3RUPT batch 9.3 ms of 139 ms
    night watchman: longest run 8.7 ms of 639 ms (ROD_GUIDANCE)
    TASKNEXT steps: READ_RADAR 1
  trusted: none
```

(9.3 + 15.0 + 0.9 + 15.0 = 40.2.) The responses and the interrupts' share are illustrative until
commit 2 measures the interrupts; the stretch (1527 mct) and the segments are today's. The cycle's 2558 mct is 738 + 826 + 357 + 637 from today's
report. 5c extends this with per-segment margins and the tight pieces.

## 11. Diagnostics, and the tests that prove each check

| Code | Rule | Must fail (expect-error with the numbers) | Must pass |
|---|---|---|---|
| E1001 | `@budget` is on a sub or state, once, a positive constant duration; no other annotation | `err_budget_place` (on a job, twice, of a var, `0mct`, `@deadline(…)`) | `budget_fits` |
| E1002 | each segment, run or sub fits its `@budget` | `err_budget`: "WCET 188 mct, over its budget of 150 mct by 38 mct" | `budget_fits` (1's sample) |
| E1003 | an untimed sleep on a cycle, or starts with no rate a run can't bound, need `period:`; a task's `at:` self-arm needs a bounded `in:` | `err_period_needed` (a `wait_until` loop in a job; a stoppable job in a request cycle; a task re-arming `at:` an unbounded time); `err_main_wait_until` (with the "move it into a job" note) | ex16_4 with `period:`; `request_cycle_sleeps` (6.6) |
| E1004 | `period:` where every gap is known | `err_period_unneeded` | |
| E1005 | no sleepless cycle except in the strictly lowest job; no task re-armed under 1 cs; no task armed from a Slack cycle | `err_never_sleeps` (`a → b → a` above another job; two lowest at equal priority; a Slack job at MAIN's priority; a task re-arming `in: 0cs`; a Slack job arming a task) | `slack_job` (the lowest job loops) and every job test |
| E1006 | each program's load ≤ its `load_limit`; `background < load_limit` | `err_overload` (13); `err_background_over_limit` | `load_fits`, examples/load.moon |
| E1007 | a job's response ≤ its `deadline` | `err_deadline` (blocked by a lower job's long run) "by N ms" | `deadline_met` |
| E1008 | a periodic task's response ≤ its `every`; a declared-period job's ≤ its `period` | `err_task_overrun` "by N mct"; `err_period_overrun` | the task tests at their rates (12) |
| E1009 | every stretch ≤ 140 ms − G − 1 cs − m; the restart path; each handler run < 140 ms − m | `err_rupt_lock` "by N ms"; `runtime/rupt-lock-over.agc` trips on yaAGC | `rupt_lock_margin`; `runtime/rupt-lock-under.agc` doesn't trip |
| E1010 | each job's run between NEWJOB accesses, with interference, < 640 ms − m | `err_night_watchman` (one job, a 700 ms loop in one state) "by N ms", and its yaAGC twin that trips | `watchman_split` (the loop across two states); `slack_job` (gets its touch) |

Every message gives the overrun as "over its X by N", with N in the unit the declaration used. A
change to the analysis that moves a bound shows in the test. Each number in an expected message is
checked by hand from `moonshot report` and the `--dump=lir` counts that 5a already tests.

**Unit tests**, in `analysis/load/tests.rs`:
- Howard against cycle enumeration on random small graphs, and a self-loop with no gap;
- U(J) (6.6): the 10 cs task starting a 9 cs wait (U = W / 10cs, not W / 19cs); the inner-loop
  example (U = 0.2); a stoppable job; the `G_min` cap with `Unknown` starts;
- arrivals: a task requester, a job requester with bursts of 2, two requesters summed, a run-once
  requester, a stop-and-start pair by a 1 cs task (U = W per 1 cs, the analysis's value), a
  request chain and a request cycle;
- RTA: a textbook three-task set with known responses; one with jitter; one that diverges; a job
  H with two sleeps of 3 cs and 7 cs, whose wakes count at 3 cs;
- the `TASKNEXT` fixpoint: two tasks whose `k`s rise together to 2, and one capped at 4;
- the jitter fixpoint: a chain A → B → C, and a loop that hits the round limit and is `Unbounded`;
- `Thirds` and `Ratio` at the cs/MCT boundary, and overflow refusal.

## 12. The tests and examples (N4)

In this order, and each step is its own commit (17), green on the default suite and the full
sweep:
1. **WCET fixes first** (4). Then measure what's left.
2. **The bounded select** (5). select_save, select_once and ex16_5 come under 2474 mct, unedited.
3. **The checks run, as report findings only.** Nothing fails a build yet. `moonshot report`
   prints each finding the checks would make ("would fail: E1008 …"). The harness gains the
   `expect-timing` header, which reads those findings:
   ```
   // expect-timing: E1006 E1008
   ```
   It asserts that each named code occurs, and fails on a stale header (a named code that
   doesn't) or on any other timing code. Only E1006-E1008 may be named. E1001-E1005, E1009 and
   E1010 are errors everywhere: they're declarations, unbounded rates or hardware alarms. A test
   built to stress the runtime (a task every 1 cs, a 1 cs poll) may name E1006-E1008, because the
   worst case really is too much. A 1 cs task can lose runs, so failing those tests is partly
   right. The harness also asserts that no example has any finding.
   - The lowest-job exemption (6.5) clears semantics 8.1's ROD, abort.moon, requires.moon,
     restart_safety.moon and phases.moon. Each is checked, and any still failing gets fixed or
     reported.
   - Every example passes with no header. Where a check still fails, the example changes, for
     example a slower `every` or a lighter DISPLAY in jobs.moon and BRAKING in programs.moon. The
     timing it shows has to be one that works.
   - MAIN's `wait_until` loops move into jobs (1).
4. **The flip.** Findings become errors, except the codes a test's header names, which the
   harness compiles as notes (`Options::timing_notes`, not a CLI flag; if it's ever added to the
   CLI, the build prints "timing unchecked"). The `err_*` tests and examples/load.moon land with
   it.

Commit 6 lists each test that takes the header, with its codes.

## 13. Checkpoint F, item 3: what overload means

The plan says "an overload program fails to compile, and says by how much". There are two readings,
and the choice is Ryan's (the coordinator is putting it to him):
- **(a) Visible overload fails.** A program whose work the compiler can see is too much fails:
  `err_overload`'s second case, a 1 cs task with a heavy run, says "program P's load is 112.x% of
  the CPU, over its load_limit of 100% by 12.x%". `background` stays a trusted declaration with
  default 0, which means "nothing unseen". This meets item 3 as 5b stands, and keeps to
  facilities, not policies: the compiler checks what's declared.
- **(b) Real overload fails.** A program that is overloaded on the real machine fails, which needs
  its unseen load declared. Either `background:` becomes required when a program uses the radar or
  the downlink (`$lr`, `$rr` reads, telemetry), or its default becomes non-zero. Both are policy:
  the compiler would choose a number it can't know, or demand one.

I recommend (a). With (a), the detail is:
- Work the compiler can see (tasks, jobs, interrupts) comes to about 80%, under `load_limit: 90`.
  So with `background: 0`, the default, it compiles.
- Declaring the background it really has, `background: 15` (the radar's counters), puts it at
  95%. It then fails: "program P's load is 95.x% of the CPU, over its load_limit of 90% by 5.x%".

So that test fails *because* of an honest declaration, and undeclared background compiles. That's
inherent in a check that sees only what's declared. `err_overload.moon` carries a comment saying so,
and its passing twin, with background left out, is a program test too. Under (b), the twin would be
an error instead, and commit 1 would add the rule.

## 14. Capacity

The runtime's tables are fixed per root, so most of Luminary's capacity checks hold by
construction. Each item of jobs-and-scheduler.md 8 maps to the code that covers it:

| Luminary's | Here | Check |
|---|---|---|
| restart groups and phases | a resume table per job, one point per restart point | at most 511 a job (E0817) |
| core sets (7 for jobs) | a row and a slot per job, whether it's running or not | by construction: a start never finds none free. A program change ends jobs in its steps (5.1) before it starts others, and the rows are the jobs', so ending ones take nothing from starting ones |
| VAC areas (5) | none until the interpreter | phase 6: FINDVAC per job that needs one, and the push-down depth |
| Waitlist slots (9) | a timer entry per task and one wake entry per job | by construction: an arm finds its own entry |
| erasable, fixed memory, fixed-fixed tables | | E0818, E0819, E0914 |
| 1201/1202 (no core set or VAC area free) | | the load and response checks (7, 8), and the rupt lock (9.1) |

`SELECTP`'s 67 × timers² was where this runtime's own 1201/1202 showed up: as programs grew, the
select's stretch dominated blocking. After 5.1 a select's longest stretch is one step.

## 15. What is trusted

The report lists each of these, and nothing checks them:
- a job's declared `period`, beyond the response check of 6.4;
- a program's `background`;
- the interface's interrupt costs and `every`s (measured by costs.rs, as calls are), and a T5
  task's period;
- **a failure is not a rate**: an abort program's jobs run a bounded number of times, one per
  abort;
- **restart catch-up**: after a restart, `TASKNEXT` catches a task up to at most 4 periods. The
  burst that follows a restart isn't in the load, which is over long windows, and the responses
  don't cover the restart path. The restart sweep measures the first run after a restart against 4
  steps, and 9.1 checks the restart path's stretches;
- **the scheduler model** of 8.6, which is this runtime's.

5a checks every piece and segment on yaAGC, and 5b's results are arithmetic on those bounds, so
they're as sound as WCET and these assumptions. 5b doesn't add a run-time check of response times,
because that would need each release's time in the mark log. 5c may add one.

## 16. Docs to change

- semantics.md: line 86 (annotations), 12.2 (the table, and the per-state deadline note), 12.3
  (the model of 8.6, the alarms of 9, with line 1063's watchman), 12.4 (14's table), 16.2, 16.4
  (SERVICER as a job with `period:`, its `wait_until` loop out of `main`), 16.5 (header
  arguments, `@budget` on `run` with a figure that passes).
- docs/diagnostics.md: E1001-E1010.
- docs/runtime.md: the select in steps, `SELTODO`, the catch-ups and the restart window.
- docs/implementation-plan.md: line 332, the Phase 5 capacity bullet, and Checkpoint F's item 3
  (13).
- jobs-and-scheduler.md: dated amendments for the 1 ms default and for the select in steps. Other
  historical proposals stay as records and aren't rewritten.
- the comments in tests/programs/restart/ex16_4.moon and ex16_5.moon; examples/README.md.
- #moonshot's kb: a-save-routine-must-not-test-a-word-it gains 5.1's exception and its proof.

### 16.1 `deadline` → `due`

Every use, by grep (`rg -w -i deadline`, outside docs/proposals and the harness's unrelated
`Instant` field):
- stdlib/waits.moon 6-8 (the parameter, and `DCA (deadline)`);
- hir.rs 354 and 557; resolve.rs 3402, 3418, and 4717-4720 (`fn deadline` becomes `fn due`);
- docs/ir.md 452; semantics.md 560, 728, 982-990, 1649, 1850-1858, 2074;
- examples/states.moon 14, restart_safety.moon 19, phases.moon 69;
- the comments in tests/programs/restart/jobs_waiting.moon, wait_rearmed.moon and
  stop_waiting.moon;
- runtime/sched/sched.agc 28 (`DCA DEADLINE` in a comment) and crates/agc/src/runtime.rs 50.

semantics.md 86, 1527, 1898, 1970 and 2024 and the two ex16 comments are the annotation's uses, and
change with 12.2 instead.

## 17. Commits (N4)

Each commit passes the default suite and `MOONSHOT_SWEEP=full`, with fmt and clippy clean. A check
fails a build only from commit 6, which carries everything it needs.

| Step | Commit | Why it's green |
|---|---|---|
| 1 | annotations in the grammar; `@budget` (E1001, E1002, with `TASKNEXT` at 4 steps); the header fields, stored; E1006's header half; `wait`'s `due` (16.1); semantics 1 and 12.2; diagnostics.md E1001, E1002 | budgets are opt-in, and no test has one yet |
| 2 | the interface's interrupts, `idle`, `switch`, `restart`, `select_step` and counters, measured in costs.rs; the TC-trap verifier; the yaAGC probes of 9.1 and 9.2 (`rupt-lock-over/under.agc`, the watchman twin in `@asm`) | measurements and probes only; the verifier passes today's code |
| 3 | the WCET fixes of 4 (own-root requests, `TASKNEXT`'s open `steps`, `Switch` pieces); `Timing` gains each job's longest run and the `for:` gap a `goto` records | bounds only fall; measured ≤ static holds |
| 4 | the bounded select and the restart window (5); restart/select_steps.moon; docs/runtime.md; the jobs-proposal amendment | the three select programs green, unedited; full sweep over the new steps |
| 5 | `analysis::load`, all of it, as report findings; the `Load:` section and `--json`; the `expect-timing` header, and the tests that need it; the watchman touch in yields.rs; MAIN's `wait_until` programs moved into jobs; the examples made to pass | nothing fails a build; the harness checks headers and that examples have no findings |
| 6 | the flip: E1003-E1010 as errors (E1009 replacing 5a's warning); the `err_*` tests and their twins; examples/load.moon and README; semantics 12.3-12.4, 16.x, the plan, diagnostics.md E1003-E1010; the kb update | commit 5 left no finding outside a header |

The analysis is arithmetic on small graphs, so it shouldn't show in test time.
