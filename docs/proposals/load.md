# Proposal: budgets, periods, deadlines, the load check and response times

Status: **draft 4, 30 Dec 2026** (t:5b-budget-period-deadline-load). Drafts 1-3 (`5a0a2f1`,
`b5d0f81`, `0acf66b`) were reviewed. Round 3 approved the structure. This draft answers its two
reviews: the select review's B1-B4, should-fix 1-10 and nits, and the load review's B-1 to B-4, S-1
to S-15 and nits. The table below says where each one is answered.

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

| Round 3 item | Where |
|---|---|
| select B1: a select at interrupt level leaves the interrupted job running | 5.1 (the select steps CURJOB's row) |
| select B2: a select from a task while idle | 5.1 (NEWJOB, IDLELOOP) |
| select B3: a second select mid-walk | 5.1 (`SELSTOP`), 5.3 |
| select B4: escalation under an abort program loses the walk | 5.1 (ABTFIN always writes the mask) |
| select should-fix 1: RUNROOT during steps | 5.1 (steps clear RUNROOT and CURJOB) |
| select should-fix 2, 3: stretch and catch-up costs | 3 (`select_step`, `catch_up`), 5.4, 8.1, 9.1 |
| select should-fix 4: starvation | 5.5, E1005 |
| select should-fix 5: a pending walk in responses | 8.3 (`walk` term) |
| select should-fix 6: the exception's premise | 5.3, 16 (kb text) |
| select should-fix 7, 8: `SELTODO`'s lifecycle, T3RUPT's catch-up | 5.1 |
| select should-fix 9: semantics | 16 |
| select should-fix 10: tests | 5.6, 11 |
| select nits | 5.2, 5.4, 9.1 |
| load B-1: check 3 and the 1 cs stress tests | 6.1 (self-disarming tasks), 9.1 (check 3 needs < 100%), 12 |
| load B-2: wakes in a prefix | 8.3 (`rel_H`) |
| load B-3: stretches into a restart | 9.1 (check 4) |
| load B-4: selects stop jobs | 6.6, 15 |
| S-1 equal priority, S-2 bounded cyclic jobs, S-13 prefix requesters | 6.2, 8.3, 6.7 |
| S-3 `W_s`, S-4 0.21, S-11 `Rates` | 6.6, 11, 2 |
| S-5 `restart.rest`, S-6 restarts and `TASKNEXT`, S-7 fixpoints | 8.1, 8.4, 8.7 |
| S-8 T5, S-9 margins, S-15 BZF | 9.1, 9.3 |
| S-10 watchman | 9.2 |
| S-12 commits | 12, 17 |
| S-14 Checkpoint F | 13 |
| load nits | 1, 3, 4, 10, 11, 16.1 |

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
type Rate = int in -500 .. 500;
var altitude_rate: Rate = 0;      // READ_RADAR's
var commanded: Rate = 0;          // ROD_GUIDANCE's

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
(notes/samples/p66.moon in this proposal's task, t:5b-budget-period-deadline-load): `READ_RADAR`'s run is 790 mct (9.26 ms), under its 10 ms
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
  minimal periodic task's run is 677 mct (7.9 ms) today, armed by MAIN and alone in its
  program, and 767 mct beside a second such task (the round-3 review's one_task.moon and
  two_tasks.moon); READ_RADAR above is 790. It pays `TASKNEXT` and its end save. 4's fixes shrink that, but not to 85 mct. A default would also be policy. The load check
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
- **Rates** (6) hold structure and gaps only: the state graphs (6.2), which sleeps are on a
  cycle, the `for:` gaps the `goto`s record, and the request curves from `Roots` (who
  requests, stops or selects whom). They need only MIR and `Roots`. E1003-E1005 come from this
  half, and it runs even when WCET fails.
- **Load, responses and alarms** (7, 8, 9) need `Timing`: `C_start` and `C_wake` (6.2) are work, so
  they're used here, with everything else. This half runs only if WCET succeeded.

```rust
/// Time in thirds of an MCT: 1 mct = 3, 1 ms = 256, 1 cs = 2560. Every duration the language
/// writes is a whole number of these, so nothing is rounded.
pub struct Thirds(u64);

pub struct Load {
    pub rates: Rates,                  // 6: MIR and Roots only, no work, no jitter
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
    pub gap: Option<Thirds>,           // 6.2-6.4: the least gap of a sleep on a cycle, or the period
    pub sites: u32,                    // 6.6: its sleeps off every cycle
    pub slack: bool,                   // the strictly lowest job's sleepless cycle (6.5)
    pub d_min: Option<Thirds>,         // the least gap of any sleep in the graph (8.3)
    pub starts: Starts,                // 6.7
}
pub struct Starts { pub sources: Vec<(Writer, Curve)>, pub stoppers: Vec<Writer> } // 6.6: stops and selects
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
    pub busy: Bound,                   // the interrupt-level busy period (8.1), in 8.7's loop
    pub walk: Bound,                   // a select's walk, with interference (5.5, 8.3)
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
extern path select_step { cost: … + … * timers + … * words }  // 5.1: one row, with the scan
extern path catch_up    { test: …, step: select_step }        // 5.1: the bit test, and a step if set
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
- **`select_step`** is one row's step: finding the next set bit (`O(words + 14)`), the row's
  stop if its `SELSTOP` bit is set, its action, and clearing both bits. Its worst case is a task
  row's `TASKDSRA` then `TASKNOW`, about 177 + 67 × timers for the arm. Commit 2 measures one formula
  and 5.4 uses only it. **`catch_up`** is the 10-15 mct bit test (an `INDEX` into a row-to-word
  table and a bit table) on every routine that changes a row, plus a whole `select_step` when the
  bit is set. Both are charged only in programs with a select or an abort program (14).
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
   with `steps = 4` until `Load` has its fixpoint (8.4). From commit 5, E1002, the report and the
   harness's measured-≤-static check all evaluate it at the task's fixpoint value, except in runs
   that restart (8.4).
3. **Each state-entry yield is charged a full switch.** Today that's `CHANG1`'s path plus two
   dispatches, 498 mct with 2 jobs (notes/samples/p66.moon: `dispatch 218 + 6 + CHANG1 56 +
   dispatch 218`). The fix:
   - a yield's edge in a segment costs its no-switch path: `CCS NEWJOB` with NEWJOB at +0, which
     skips the `TC CHANG1`, a few mct;
   - the switch is a new piece kind, `Switch` (3), charged to the higher job's release (7.1, 8.3);
   - the harness checks a yield that switched against `Switch`, and one that didn't against the
     yield's edge;
   - lower-job blocking (8.3) includes one `switch`: the released job waits for the lower job's
     next yield and its switch.
4. **Wording.** Draft 1's "4.7 ms" was MARK, a one-shot task. A minimal 1 cs periodic task armed
   by MAIN is 677 mct, and 767 beside a second minimal one (the round-3 review's one_task.moon and
   two_tasks.moon). Draft 2's 1327 was a task beside a second task that makes requests: fix 1's
   cost.

The commit's tests check that each fix lowers the bound and that every program run still has
measured ≤ static.

## 5. The runtime change: a bounded select, and a restart window (N3)

The Rupt Lock (9.1) bounds every inhibited stretch at about 29 ms (2464 mct) in a program with no T5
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
the check. E1009 lands only after it, with these three programs green (17); select_once's TOCK is
the subject of 6.1's self-disarm rule, and stays unedited.

### 5.1 A select in steps

A select's save does only what is per program, and leaves the per-row walk to be done in steps,
each its own short stretch. Three words, in unswitched erasable that restarts keep, as `SELPROG`
is: `SELTODO` and `SELSTOP`, each one bit a row (⌈(jobs + tasks) / 14⌉ words), and `LISTED`, a
fixed table of each program's row mask. `SELRET` and `SELCNT` go (erasable.agc 267-268). FRESH2 and
V37KLEAN zero `SELTODO` and `SELSTOP` where they zero `SELRET` today (restart.agc 283, 495).

1. **The select**, in a save or in ABTFIN, under `INHINT`, in this order:
   1. `SELSTOP |= SELTODO & ~LISTED[SELPROG]`, word by word. This keeps the stops a pending walk
      still owes (B3): `SELPROG` is still the pending select's program here.
   2. write `SELPROG` and `MODREG`;
   3. write `SELTODO`: a bit for every job row and task row that some program lists, a constant
      mask;
   4. write `NEWJOB` = 1, so an idle loop or the next yield goes to `CHANJOB`, which steps (B2);
   5. step its own row, and **CURJOB's** row if CURJOB is another job (B1). In a job's save, CURJOB
      is the job itself. In a task's end save, or in ABTFIN reached from a task, CURJOB is the job
      the interrupt came in on, and the select stops it here or leaves it listed, as `SELECTP`'s
      `ENDROW` does today. So RESUME's `RSMJOB` test (timers.agc 533-546) sends a stopped job to
      `OWNEND`, never back into old-program code: semantics 15's "a select stops the jobs the new
      program doesn't list in its save" (2216) and 9's "abort programs run while nothing else
      runs" (1286) hold, and with them one writer per output.
2. **A step** takes one row whose `SELTODO` bit is set. If its `SELSTOP` bit is set, it first does
   the stop (`ENDROW` or `TASKDSRA`). Then it does the row's action under `SELPROG` (`ENDROW`,
   `JOBSTRTA`, `TASKNOW` or `TASKDSRA`, by the row's membership), then clears its `SELSTOP` bit,
   then its `SELTODO` bit, each clear one `TS` of a word computed under `INHINT`. Each action leaves
   what a second one would (`JOBSTRTA` and `TASKNOW` do nothing to a running job or an armed task;
   `ENDROW` and `TASKDSRA` leave 0), so a step can be done twice.
3. **Who does the steps:**
   - **`SELSTEPS`**, called right after a job's select save returns. It writes RUNROOT = 0, then
     loops `RELINT`, `INHINT`, a step, until `SELTODO` is 0, then `RELINT` and restores RUNROOT. A
     GOJAM in it isn't counted against the selector (should-fix 1). The restart resumes the job at
     its point after the save, so it calls `SELSTEPS` again, which finds what's left.
   - **`CHANJOB`**, before it picks a job, with CURJOB and RUNROOT cleared first: the same loop,
     starting with `RELINT`, so its first step never joins the stretch that brought it there
     (`OWNEND` after a stopped selector's save, should-fix 2). So no job is dispatched while a walk
     is under way, and a walk is finished even when its selector was a task, stopped itself, or was
     ended by a restart.
   - **The idle loop.** `IDLELOOP` treats `SELTODO` ≠ 0 as "not ended", so a program whose last job
     ended under a task's select doesn't `EXIT` with the select's jobs unstarted (B2). With NEWJOB
     at 1, `ADVAN` goes to `IDLEGO` and `CHANJOB`, which steps.
   - **Catch-up:** every runtime routine that changes another row first does that row's step if
     its bit is set: `JOBSTART`, `JOBSTOP`, `ENDROW`, `JOBWAKE` and T3RUPT's wake of a job,
     `TASKARM`, `TASKDSRM` and T3RUPT's run of a task. T3RUPT's catch-up for a task's run comes
     before `CCS 2` (timers.agc 473), so a row the step disarms isn't entered, and before RUNROOT
     is set to the task, so a GOJAM there isn't counted against it. `TASKNEXT` and `TASKAT` only
     touch the running task's own row, which T3RUPT caught up, so they need none.
4. **The abort path.** ABTFIN no longer finishes a walk through `SELRET`. It ends the root (catching
   its row up first), then *always* selects: the staged `ABTSEL`, or, when that is +0 (an abort
   under an abort program, abort.agc 56-58), `SELPROG` again. Either way it does 1.1-1.5, so the
   mask is always rewritten in full (B4): a GOJAM that dropped a select save between `TS SELPROG`
   and the last `SELTODO` word, then escalated, still leaves the select's walk to do. Re-selecting
   `SELPROG` replaces `SELRET`'s finish at about the same cost.

### 5.2 A restart window

A GOJAM clears every pending interrupt request (agc_engine.c, the 08/19/17 change), and the
restart path runs under `INHINT` from GOPROG to `CHANJOB`. It re-initialises the counters, empties
the timer list, redoes the pending save and relinks the tasks, which is `O(tasks²)`: about 1440
mct with 7 tasks before any save is redone (kb scheduler-runtime-runtime-sched-traps, 3). So the
path itself is a long interrupt-free stretch, and after a GOJAM cut a long stretch, the two add
up.

So the restart path gets **one window**, right after `RSTEMPTY`. It sets `T3SEEN` to 0, does
`RELINT`, spins until `T3SEEN` is nonzero, then does `INHINT` and goes on. T3RUPT's exit writes
`T3SEEN` (one `TS`, 2 mct, on every T3RUPT), which is more direct than watching TIME3 leave POSMAX.
At that point no job is current, the timer list is empty and every wake is disarmed, so T3RUPT
finds nothing due and resumes. `RSTHW`'s `TS TIME3` sets TIME3 to POSMAX, so T3RUPT comes at
TIME3's next count, within 1 cs of that `TS`. TIME4 comes 20-30 ms after RSTHW and TIME5 30-40 ms
(POSMAX − 2 and − 3), so only T3RUPT and a stub can come in the window. The spin has a TCF and a
non-TC instruction, so the TC Trap can't trip there (9.3).

Every entry gets it: GOPROG, POWERUP (after `RSTOFF`, so the engine isn't left on for up to 1 cs
longer, restart.agc 70-75), ENEMA and RSTCHK. ENEMA and RSTCHK are reached only outside an
interrupt: a task can't use `Restart` (semantics 1094), so the window's T3RUPT can always be
taken. t5disp.agc 13's "within 30 ms" is fixed to 30-40 ms with it.

This costs a restart at most 1 cs, which the timing tests across a GOJAM already allow for, since
they're measured from GOPROG to RSTGO (kb, 3). It splits the restart path in two:
- `restart.to_window`: GOJAM through RSTHW and RSTEMPTY to the `RELINT`. It's `O(jobs)`, and
  costs.rs asserts it's under 1 cs. It includes GOPROG to `TS TIME3`, about 10 mct, which 9.1 adds
  to the window's 1 cs.
- `restart.rest`: from the window to `CHANJOB`'s dispatch. That's the root count, ABTFIN, the
  pending save's redo, the job walk, the task walk, V37KLEAN on a whole-program abort, and, on a
  fresh start, the zeroing and PROGINIT. It has its own bound in 9.1's check 2 (about 109 ms), not
  check 1's 2464 mct, and it's in no response (8.1).

### 5.3 Why it's equivalent to today's atomic select

**One select.** Each row's step happens before any later action on that row: a later save or task
run catches it up first, the select itself steps the one job that may be mid-run (1.5), and
nothing is dispatched until all of them are done. Rows are independent: a step changes only its
own row's words and its own timer entry, and the timer list orders ties by armed word, not by arm
order (kb scheduler-runtime-runtime-sched-traps, 1). So the result is the one an atomic walk at
the save would give. The selecting job itself may run between its save and its last step if the
new program lists it; it's the only job that can, and it's running new-program code.

**A select mid-walk** (B3). An atomic select(P1) then select(P2) leaves each row as P2's action
after P1's. P2's action alone differs from that only for a row P1 doesn't list: P1 would have
stopped it (a running job ended and restarted from `start`, an armed one-shot left disarmed, a
periodic grid restarted at now). 1.1 records exactly those rows in `SELSTOP` before `SELPROG`
changes, and a step does the stop before P2's action. A row P1 lists needs nothing more: P1's
start or arm is undone or kept by P2's action exactly as it would be after an atomic P1. So any
sequence of selects, each one landing mid-walk or not, ends with each row as the atomic sequence
leaves it. ABTFIN's select is a select like any other, so an abort with a walk pending is covered
the same way.

**Restarts (REDOSAVS).** The kb rule (a-save-routine-must-not-test-a-word-it) says a save tests a
word only after an unconditional write of it. The select breaks it in two places, each safe for a
reason the rule doesn't cover:
- **1.1 reads `SELTODO` and `SELPROG` before writing them.** A redo finds `SELPROG` = P2 and
  `SELTODO` full, and adds bits for rows P2 doesn't list. P2's own step stops those rows anyway,
  and doing `ENDROW` or `TASKDSRA` twice is the same as once. OR never removes a bit the first
  pass set. So the redo's `SELSTOP` is the first pass's plus rows whose stop is a no-op.
- **A catch-up in a later save tests a bit the save didn't write.** The bit goes from set to clear
  only after the step has been applied, and the step can be done twice. If a GOJAM comes before the
  clear, the redo finds the bit set and applies the step again. Between the two, the only other
  things that touch the row are the restart path's: RSTEMPTY disarms every job's wake (restart.agc
  358-392), the task walk relinks armed entries, and ABTFIN may end a root and select. Each
  commutes with the step (`ENDROW` and `JOBWAKE` are idempotent, and an escalation drops the
  pending save, so nothing redoes it). If the GOJAM comes after the clear, the redo finds it clear,
  and the step's effect is already there.

Either way the redo reaches the state the first pass would have. A step outside any save (in
`SELSTEPS` or `CHANJOB`) isn't a save, so REDOSAVS never reruns it. A GOJAM in one leaves its bits
set, and the next step does it again. The kb entry is updated to state both exceptions and these
proofs (16).

### 5.4 What it costs

A select does the same work as before, plus the mask writes, the `SELSTOP` merge and the tests.
Its stretches:
- **The save:** its own work, the select's writes (about 30 + 5 × words mct), and up to two steps
  (its own row and CURJOB's). For select_save.moon that's about 488 + 30 + 579 (a stopped job's
  row is cheaper than a task's arm, so one `TASKARM` bounds both) ≈ 1100 mct, then the 398 of the
  dispatch after the leave if the selector was stopped: about 1500 mct, under 2464. The draft-3
  figure of 1150 left out the second step; the review's 1700, for a first `CHANJOB` step joining the
  stretch is gone, since `CHANJOB`'s loop starts with `RELINT`. Commit 4 measures it.
- **A step:** one `select_step`, at most 177 + 67 × timers for its arm, plus its stop and the scan.
- **A catch-up** is a whole step for each row a save names with its bit set, so a save that names n
  rows can add n steps to its stretch. `catch_up` is in each routine's interface cost, so the
  save's segment and its stretch carry it. In T3RUPT, each task run and each wake in a batch can
  add one step: that's in `work(T)`, in check 3's batch and in `B_int` (8.1, 9.1).

### 5.5 A walk's length, and selects that come too often

A walk is at most `rows` steps, each its own stretch. Between them, interrupts run. So a walk
lasts at most `walk`, the least fixpoint of

```
walk = rows × select_step + Σ_{K at interrupt level} ⌈(walk + J_K) / gap(K)⌉ × work(K) + counters(walk)
```

computed in 8.7's loop. `CHANJOB` dispatches nothing during it, so `walk` is blocking for every
job release (8.3). A select that lands mid-walk refills `SELTODO`, so a root that can select more
often than once a `walk` can keep `CHANJOB` from ever dispatching. For each root with a select
(its least gap between two selecting saves, from 6.7's curve), `walk` must be under that gap, or
it's E1005, like any other activation with no bound. An abort's select is a failure, bounded (15).
`walk` diverging is E1006 at interrupt level (9.1).

### 5.6 Tests

The full sweep GOJAMs only along the one traced schedule, so the interleavings above need
programs built to reach them:
- **restart/select_steps.moon:** a select with enough rows that the walk spans over 1 cs (at
  least 3 steps of about 300 mct), and a task that arms and disarms rows of both programs; the
  program checks, in its own code, that the task ran mid-walk;
- **restart/select_task_abort.moon** (B1): a task's check aborts while a P1 job runs; the job
  must not run again;
- **select_idle.moon** (B2): a one-shot task selects while MAIN is done and nothing else is armed;
  the selected program's job must run;
- **restart/select_twice.moon** (B3): a task selects P2 mid-walk, with a running job R and an armed
  one-shot U that P0 and P2 list and P1 doesn't; R must restart from `start` and U must not fire;
- **tests/runtime/select-escalate.agc** (B4, should-fix 1): hand-written, with several GOJAMs:
  one between `TS SELPROG` and `SELTODO` that escalates under an abort program, and one in a step
  that must not count against a root;
- **restart/select_save.moon**, a restart twin of select_save.moon (which no sweep runs), so the
  sweep reaches the save's own steps;
- the `SELSTEPS`, step and catch-up labels go in `harness::sweep::NEAR` (crates/harness/src/sweep.rs
  32), so the default sample hits them; `restart-at` takes only state names.

9.1 lists the yaAGC rupt-lock probes, including the GOJAM-cut pair.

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
- **A task that disarms itself on every path** (round 3, B-1). A periodic task whose run commits
  `$core::disarm` of itself at the end save on every path through its run graph is credited as a
  one-shot: `TASKNEXT` re-armed it before that save, and the save's `TASKDSRM` removes the arm, so
  it runs again only when something arms it. Paths that abort or restart don't reach the save, and
  are failures, counted as bounded (15). So its runs are at most its arms, and its curve is its
  requesters'. `select_once`'s TOCK (armed by the select, disarmed in its first run) is this case,
  and needs no edit. A task that disarms itself on only some paths is periodic.

A task's work per run is its run's WCET (with `TASKNEXT` at its steps, 8.4) plus T3RUPT's
`per_due.task`, plus T3RUPT's own `cost` once per run, since in the worst case each run is its own
batch.

### 6.2 Jobs: activations and the state graph

A job's work comes in **activations**, each from a release to its next sleep or end. WCET bounds the
longest of each kind (`Timing::activations`, from the same graph it times runs on):
- `C_start`, from the dispatch of its first state;
- `C_wake`, from any place a sleep in its code wakes.

An activation goes on into the next state, and through a yield. One with a way round and no sleep
has no bound: that's 6.5.

Which sleeps repeat comes from a **graph of the job's states** (its copy, `roots.reached`), built
from MIR:
- An edge `S → T` for each `GotoState` in S whose target isn't an arm.
- A `goto` into a state with exits goes on to the arms of *that* site: the arms of T whose caller
  is S's function. `wait_until`'s `exit` dispatches to every caller's arms, so taking its
  `GotoState`s as edges would join unrelated callers into false cycles.
- A sleep is **on a cycle** when its `goto` leads (through the target's arms, or the target if it
  has none) back to the state that made it.

No restart or stop edges: a start that arrives while the job runs is dropped (sched.agc,
JOBSTRT3), so starts are counted on their own (6.6), not as a way round.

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

`d` is the `for:` argument's least value by range analysis: MIR records each `goto wait(for: d)`'s
`d` (`Body::waits`), and range analysis what it can be there (`Facts::waits`).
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

```
wakes(J) = sites(J) × S(J) + 1 / gap(J)
U(J)     = (C_start + 2 × switch) × S(J)
         + (C_wake  + 2 × switch) × wakes(J)
         + walk × selects(J) × (S(J) + wakes(J))
         + (T3RUPT + per_due.wake) × wakes(J)          (at interrupt level)
```

- `S(J)` is J's starts a cs: each requester's releases a cs times its burst (6.7), summed. A
  requester that runs once (MAIN, an abort program's job) adds nothing to the rate.
- `gap(J)` is the least gap of a sleep on a cycle of the state graph (6.3), or the declared
  `period` where a cycle passes an untimed sleep (6.4). No sleep on a cycle: no `1 / gap` term.
- `sites(J)` counts the sleeps off every cycle: each wakes at most once a start.
- `switch` is without the select walk; `walk` is charged once a select, for each release that can
  pass one of J's `selects(J)` (its most select-committing saves on a path).

**Why it's sound.** Each release is a start or a wake, and costs at most its activation's
longest, plus the two switches. Wakes off every cycle happen at most once each a start. Wakes on a
cycle are at most one a `gap` (6.3): a cycle's wakes are each at least `gap` apart, whichever
cycle they're on, since the job runs one activation at a time.

It's coarser than a cycle ratio: every wake is charged `C_wake`, the longest, and comes at the
least gap of any cycle. **Tighter later:** the largest cycle ratio over the state graph (Howard),
with a prefix per start, when a real program needs it.

**When `S(J)` has no bound** (a request cycle, a requester with no rate, a Slack requester): J
needs `period:`, which is then its least start gap (6.4), or it's E1003.

**Stoppers.** A stop only ends a run early, so it lowers J's work; the load leaves stops out.

### 6.7 Arrivals: requests, chains, and jobs started more than once

A root is started (or armed) by the roots whose code commits a request at a save. A start of a
running job is dropped (semantics 17, 12), and a stop then a start makes a new activation:
- **One activation, several saves.** A requester's activation can pass several saves that each
  commit a start of J, one per state. If J ends, or is stopped, between two of them, J starts
  twice with almost no gap. So a requester R has `burst_R = n_R`, the most request-committing saves
  on any path of R's activation that request J.
- **Several requesters.** Their curves add.
- **A requester's curve** is its own release curve times its burst. A requester whose request
  is in a prefix that has `k` request-committing saves counts `k` per start of its own, plus the
  cycle's per release (round 3, S-13):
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
- A job: U(J) of 6.6. Each release's 2 × `switch` (N2) is in it.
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

If this is over `load_limit(P) / 100`, E1006 says by how much, and gives the terms (11). E1006
also reports an interrupt-level load (tasks, wakes' T3RUPT work, interrupts, counters) of 100% or
more, whatever the limit, since then 8.7's busy period has no bound; its help names the roots
(round 3, B-1). A test can expect it with the `expect-timing:` header (16.1).

## 8. Response times

### 8.1 Interrupt-level blocking, the busy period, and T3 latency

Nothing pre-empts code that runs with interrupts inhibited. So the **interrupt blocking** `B_int`
is the longest of:
- every inhibited stretch in job code (`Timing.stretches`), including the dispatch after a leave;
- every stretch of the runtime's own: `dispatch`, `idle`, `switch`, `select_step` and each
  catch-up (5.1), whatever root they run for.

`restart.rest` isn't in `B_int` (round 3, S-5): a restart's walk runs once per restart, which is a
failure (15), and has its own check-2 bound (5.2, 9.1). A stretch that runs into a restart (a
`restart`, a check's restart) is bounded up to the restart's entry and checked by 9.1's check 4,
not here (round 3, B-3): nothing after it is the program's. An abort isn't a restart: `ABTGO` ends
the root and leaves for the scheduler (a job's) or T3RUPT's next entry (a task's), and its stretch
ends there with `ABTGO`'s cost, its walk of the timer list and its select counted (N-1), and is
blocking like any other. A stretch that reaches the exit has no bound and isn't blocking either.

**The interrupt-level busy period** `I_busy` is the longest time interrupt-level work runs, or
waits, back to back. It's the least fixpoint of

```
I = B_int + Σ_{tasks T} runs_T(I) × work(T)
          + Σ_{jobs J} wakes_J(I) × per_due.wake
          + Σ_{interrupts K with every} ⌈(I + J_K) / every(K)⌉ × cost(K)
          + Σ_{sporadic K} cost(K) + counters(I)
```

`runs_T(w)` and `wakes_J(w)` are the window forms of 6.1, 6.7 and 8.3. This includes tasks that
come due again while a batch runs: T3RUPT's loop runs them in the same batch. The jitters `J_K` are
8.5's, so `I_busy` is solved inside the joint loop of 8.7. If interrupt-level utilisation is
≥ 100% it diverges, the responses that depend on it are `Unbounded`, and E1006 reports it (7.2).
I_busy is used only for responses. The Rupt Lock check is per handler (9.1).

**T3 latency** is the time from a task's or a wake's due tick to the end of the interrupt-level
busy period that contains it. It's bounded by `I_busy`. A wake's T3RUPT work (`per_due.wake`) is
part of it, so it's in the woken job's release jitter, not in its `C(a)` (8.3). The load counts it
once a wake (6.6).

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
points (a segment's start or past a yield, up to a yield's call, a sleep or a leave), found
like a segment with yields as ends. A run goes on through a `goto` into the next state, and counts
the dispatch before it, which a released job may find under way. A run WCET
can't bound is `None` there, and makes the responses it blocks `Unbounded`.

For a job J and each of its releases a (its start and each wake), with work `C(a)` (the longest
path from a to its next sleep or end, through yields at their no-switch cost):

```
R(a) = J_a                                                                   (release jitter, 8.5)
     + max_{L ≤ prio J, L ≠ J} (longest_run(L) + switch)                     (one lower job)
     + C(a)
     + Σ_{H > prio J, or = and H ≠ J; not Bounded}  rel_H(R(a)) × (C_max(H) + 2 × switch)
     + Σ_{H > prio J, Bounded(n), acyclic} n × total(H)
     + Σ_{selecting roots X} sel_X(R(a)) × walk                              (5.5)
     + Σ_{K at interrupt level} ⌈(R(a) + J_K) / gap(K)⌉ × work(K)
     + Σ_{sporadic K} cost(K) + counters(R(a)) + background × R(a)
```

- `rel_H(w) = starts_H(w) + wakes_H(w)`. `starts_H(w)` is 6.7's window form, and
  `wakes_H(w) = starts_H(w) + ⌈(w + J_wake(H)) / d_min(H)⌉`, where `d_min(H)` is the least gap of
  **every** sleep in H's graph, the prefix's included (round 3, B-2; draft 3 took only the
  cycles'). Why: H's runs don't overlap, and in one run successive wakes are at least `d_min` apart
  (6.3: wake to wake is the sleep's gap). Only the first wake after a start can come up to 1 cs
  short, and that's at most one extra wake per start, which the `starts_H(w)` term counts. The
  review's example, a prefix of three 5 cs waits and an end, started every 5 cs, gives 4 or more
  wakes in a 15 cs window, as it must; draft 3 gave 3. With no sleep at all the second term is 0.
- **Bounded jobs** (6.6, round 3, S-2): a `Bounded(n)` job that's acyclic costs `n × total(H)`. A
  `Bounded(n)` job with a cycle is in the `rel_H` sum, with `starts_H(w) = min(n, …)`.
- `C_max(H)` is H's largest activation, and `total(H)` a bounded job's longest path from start to
  end.
- Equal priorities count as higher. The order between them is the job table's, which the program
  doesn't control.
- The lowest job's `slack` cycle counts here as one lower job's `longest_run`, like any other.
- `C(a)` for a wake doesn't include `per_due.wake`: that's in `J_a`, through T3 latency (8.1).
- **The walk** (5.5). While a select's steps run, no job is dispatched, so each select in the
  window blocks J by up to `walk`. `sel_X(w)` is X's select-committing releases in `w`, X's
  `rel_X(w)` (or its runs, for a task) times its select saves per activation, as 6.7 counts
  requests. `walk` is solved in 8.7.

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

The exception is a restart. Due times survive one, so runs after it can be up to 4 periods late
(15). `Load.steps` holds each `k_T`. E1002 on a task's run, the report and the harness evaluate
`Timing`'s open `steps` term with it (4.2). In any run that restarts, by GOJAM or in software
(`goto restart` reaches the default suite too), the harness compares every `TASKNEXT` against
`steps = 4` from the restart until the first T3RUPT batch that ends with nothing due (round 3,
S-6). Draft 3 checked only the first run, but a late batch can leave a second task late too.

### 8.5 Jitter: a joint fixpoint over every root

A start takes effect at the requester's save, so its jitter is the requester's own jitter plus the
requester's response up to that save. A one-shot task's arm is the same. A wake's jitter is T3
latency (8.1), and a first wake after a start adds 1 cs (6.3). Jitters feed every response through
`⌈(w + J) / gap⌉`, and responses feed jitters, across priorities and programs.

So they're solved together, with the `k`s of 8.4 (which use the jitters of one-shot tasks) and
the other recursive terms, in the one loop of 8.7. Start with every jitter 0. Compute every response, take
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

### 8.7 One joint loop (round 3, S-7)

Draft 3 had several recursive terms, each with its own loop and some without a stated order. Draft
4 solves them all in one monotone loop:
- `I_busy` (8.1), whose interrupt terms use the jitters;
- every response `R(T)`, `R_N(T)`, `R(a)` (8.2, 8.3), and every jitter (8.5);
- the `k_T`s (8.4);
- check 3's busy window `b` (9.1);
- `walk` (5.5): `rows × select_step + the interrupt-level work in walk + counters(walk)`;
- the watchman's window `W` (9.2), for each watched run.

Each starts from its non-recursive terms (its own work, the blockings, every jitter 0, every
`k_T = 1`). A round recomputes them all from the last round's values and keeps each new value only
if it's larger. Every term is monotone in the others, so the loop climbs to the least fixpoint. It
stops:
- when a round changes nothing;
- or when a term passes its limit: a response its deadline or period, `b` its 9.1 bound, `walk`
  1 s, `W` 640 ms, any of them 1_296_000 s, or after `4 × (roots + 4)` rounds. A term that's still
  growing is then `Unbounded`, and so is every term that depends on it.

An `Unbounded` term fails its own check: a response gives E1007 or E1008, `walk` gives E1006 (its
divergence is a load over 100% for the time a select's walk lasts, 5.5), `b` gives E1009 and `W`
E1010. When the cause is an interrupt-level load of 100% or more, the error is E1006 instead,
naming that load (7.2), and the checks that depend on it say so in a note rather than reporting
again. Stopping early is sound: a term is only ever under-approximated by a value that is then
called `Unbounded`, never accepted.

`k_T` stays sound when a response is `Unbounded`: it's `min(4, …)`, so an unbounded response gives
`k_T = 4`, `TASKNEXT`'s full cost, which holds whatever the lateness.

### 8.8 What's built

`analysis/load/rta.rs` solves 8.1-8.5 in 8.7's loop, with these choices:
- **Rounds.** A round solves each response to its own fixpoint from the last round's values,
  starting from its last bound. The cap of `4 × (roots + 4)` counts these outer rounds. A loop that
  hasn't settled by then makes every response `Unbounded`, and every `k_T` 4.
- **Over and Unbounded.** A response that passes its limit stops there and is `Over`, even where
  a later round loses its bound: the ones that depend on it, through its jitter or its requests,
  become `Unbounded`, which can reach the busy period and so every response, and those aren't
  reported beside it. It's reported as "over by N mct", with N the cut that makes it fit: the
  rounds run again with each response past its limit counted at it, as it will be once cut to
  fit, so the rest keep a bound, and N is the least `f(w) - w` over its iterates and a grid of
  windows up to the limit. Those rounds give only these cuts. Where they don't settle, N is
  "at least" the most seen past the limit in a round. A response with no bound and no deadline, period or `every` to
  check is listed in the report as `no bound` and fails nothing. After an E1006 or E1003, a
  response with no bound isn't reported again (8.7).
- **Blocking.** `B_int` is the longest of the job code's stretches, `dispatch`, `idle` and one
  select step: a walk's rows are each their own stretch, so a walk counts as blocking only one
  step at a time. The walk as a whole counts once for each select in the window (8.3).
- **Busy periods.** Each program set has its own `I_busy`, of the interrupt-level work its roots
  bring. A root takes the longest of the sets it's in, and the report shows each program's.
- **Starts.** A job's starts in a window are its requesters' requests (8.3), or one if nothing
  requests it: MAIN's fresh start, or an abort's, which is a failure (15).
- **Background.** `background × R` is rounded up to whole thirds of an MCT. A root takes the
  largest `background` of the programs it's in.
- **`R_N(T)`** is taken as the whole `R(T)`, which is no smaller.
- **A wake's jitter.** `J_a` isn't added: the wake's own T3RUPT work and every other interrupt's
  are already in the window's interrupt-level sum, counted from the due tick, so adding
  `I_busy` counted them twice. What's left of it is `B_int`, which a lower job's run may hold.
- **The walk's rows.** A walk steps only the rows some program lists (`SELALL`): a row in no
  program has no bits. `walk` counts those rows, and blocks as one of their steps.
- **A select before the first start.** A job that runs once (nothing requests it and it never
  sleeps, as MAIN), selects once off every cycle, and is the only way the job starts, selects
  before the job's first start: its walk is in the start's window and not in any wake's.
- **A job's wakes, one entry.** A job has one wake entry, armed only by a sleep after it last
  fired. Where every sleep it has is a `wait(for:)` of at least 2 cs, its wakes are due at least
  that less 1 cs apart, so a window and the busy period before it hold at most
  `1 + (R + I_busy) / spacing` of them, however many starts the requests count.
- **The T5 task.** T5RUPT is above every interrupt the runtime takes but T6RUPT's stub, and
  handlers don't nest: `R(T5) = max(B_int, T4RUPT, a T3RUPT batch) + stub + work(T5) +
  counters(R) + background × R`, the batch as the Rupt Lock check bounds it (9.1).

## 9. The hardware alarms

Each check comes from yaAGC's model of the alarm (agc_engine.c 1990-2110, 3440, checked against
virtualagc 0cfe36b). The scaler ticks every 0.3125 ms. These are **hardware limits, not
policies**: the computer restarts when one trips, whatever the program wanted. So the checks are
errors everywhere, with no exemption (but a test's E1009 note, 9.4).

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
shorter T5 period isn't credited. If any `@asm` names `T5START`, the compiler can't see the T5
task's period or its cost, so it takes `G = 120 ms` (check 1's bound becomes S ≤ 768 mct), and
check 3 can't bound T5RUPT's run: that's E1009, naming the `@asm` (round 3, S-8). No program does
this today.

**The checks.** Each uses a margin `m = 1 ms` for the 0.3125 ms phase step and the counter cycles a
140 ms window holds (about 57 MCT, 0.67 ms). A stretch's time is its WCET divided by
`1 − background / 100`, since the unseen counters steal cycles from it too (round 3, S-9); with the
default `background: 0` that's the WCET. "Every stretch" means the runtime's too: `dispatch`,
`idle`, `switch`, `select_step` and the catch-ups (8.1).
1. **Stretches, and a GOJAM in one.** Suppose the last interrupt instruction ran at t, and the next
   guaranteed interrupt comes due at t + G inside an inhibited stretch S. The interrupt comes when
   S ends, at about t + G + S. If a GOJAM cuts S instead, it clears the pending request. The
   restart then takes interrupts at its window (5.2). `restart.to_window` runs from GOPROG to
   RSTHW's `TS TIME3` (about 10 mct), and the window's T3RUPT comes within 1 cs of that `TS`
   (TIME3 is POSMAX, so the next tick overflows it). Any stretch can be cut, so every stretch S
   must have

   ```
   G + S + restart.to_window + 1cs + m < 140 ms
   that is, with G = 100 ms:  S ≤ 2464 mct
   ```

   compared exactly in thirds, with `to_window` as commit 2 measures it. (Draft 3's 2474 left out
   `to_window`; the 10 mct is the difference. Draft 2 had 40 ms.)
2. **The restart path.** After the window's T3RUPT, the next guaranteed interrupt is T4RUPT, due at
   most 30 ms after RSTHW. `restart.rest` is one stretch (5.2), with the program's largest save
   redone in it. So `30 ms + restart.rest + m < 140 ms`, about 109 ms for `restart.rest`. And if a
   GOJAM cuts it, the next restart's window comes as in check 1:
   `restart.rest + restart.to_window + 1cs + m < 140 ms`, which the first form implies.
3. **Inside interrupts.** Every `RESUME` clears `RuptLock`, so what must stay under 140 ms − m is a
   single handler run, not the busy period: T4RUPT, T5RUPT with its task, a stub, and one T3RUPT
   batch. A batch runs every task and wake due while it runs, so its bound is the least fixpoint of
   `b = cost(T3RUPT) + Σ_T runs_T(b) × work(T) + Σ_J wakes_J(b) × per_due.wake`, solved in 8.7.
   That has a bound only if interrupt-level load is under 100%. At 100% or more it's E1006 (7.2),
   not E1009, and check 3 isn't run (round 3, B-1): a task every 1 cs that runs longer than 1 cs
   is an overload, which is what the stress tests (`task_staged`'s WATCH and PAIR) are, and they
   take `expect-timing: E1006` (12).
4. **A stretch into a restart** (round 3, B-3). A stretch that ends in a restart (`restart`, a
   check's alarm) is bounded up to the restart's entry, `RSTHW`, with `BAILOUT`'s cost to it.
   Interrupts come next at the restart's window, so it has
   `G + S + restart.to_window + 1cs + m < 140 ms`, the same form as check 1. It isn't in `B_int`
   (8.1).

E1009 reports the stretch or the handler, its bound and by how much it's over. It replaces 5a's
rupt-lock warning. Its yaAGC probe, `tests/runtime/rupt-lock.agc` (commit 2c), syncs to the scaler
so a stretch starts at the alarm's set, and the test ends it at an exact MCT
(`runtime::the_rupt_lock_trips_on_140_ms_without_an_interrupt` and
`a_gojam_in_a_stretch_leaves_the_rupt_lock_to_the_restart_window`). Released at 140 ms − m it
doesn't trip, and at 140 ms it does. Cut by a GOJAM at check 1's bound, G + 2464 mct from the set
(128.9 ms), it doesn't trip; cut at 136 ms, it does, as the restart window's T3RUPT comes after the
check. The probe flips between 134.5 and 135 ms, so at this phase check 1's 1 cs for that T3RUPT
holds about 6 ms of slack, and at the worst phase none (select nit; round 3).

**What this finds.** Before 5's change: select_save, select_once and ex16_5 (5's table), and
nothing else, as every other program's longest stretch is at most 2109 mct, under 2464. After it,
none of these, which commit 4 shows before E1009 lands in commit 6.

### 9.2 Night Watchman (E1010)

At phase 04000 of every 1.28 s, yaAGC sets `NightWatchman`. Any access to address 067 (NEWJOB)
clears it (agc_engine.c 675-678). If it's still set 640 ms later, the alarm trips. The runtime
accesses NEWJOB in `CHANJOB` (sched.agc 151), the idle loop `ADVAN` (262, 267), `JOBSTART` and
`JOBWAKE` (413, 442), T3RUPT's wake (timers.agc 483), and at every yield (`CCS NEWJOB`).

A job's code can go 640 ms without one of those only between two of its own NEWJOB accesses. That
isn't `longest_run` (8.3), whose ends are switch points: a touch (below) accesses NEWJOB without
being one. So `Timing` gets a second measure per job, its **`watch_run`**: the longest path
between NEWJOB accesses (a yield, a touch, a sleep, a leave), found like `longest_run` with those
as ends (round 3, S-10). Its window, with interference, must be under 640 ms − m. Higher jobs'
runs don't count, because a switch to them accesses NEWJOB. Interrupt-level work does:

```
W = watch_run(J) + Σ_{K at interrupt level} ⌈(W + J_K) / gap(K)⌉ × work(K) + counters(W) + background × W
W < 640 ms − m
```

solved in 8.7. T3RUPT's wakes would clear the watchman too, but no wake is guaranteed, so they
aren't counted.

**The touch (B3, S-10).** A one-job program has no yields, and a restartable job's committed
actions have none (W0008). So yields.rs gains one rule, decided before WCET so `Timing` sees it:
in a one-job program, **every state entry** gets a bare access, `CA NEWJOB`, and so does every
state entry in a committed action that gets no yield. A multi-job program's state entries already
yield outside committed actions (yields.rs 50-52). A touch costs 2 mct. It's a read, so it makes
no restart point and has no effect under the once rule (E0412). This needs yields.rs's
`at_entry()`, one global flag today, to become per state. Loop heads get nothing: a loop inside a
segment is bounded by its WCET, so E1010 checks it as part of `watch_run`. Draft 3 touched only
entries on sleepless cycles, and that left `a → b → done` (the watchman twin) one 1.4 s run: its
states are on no cycle. With every entry touched, `watchman_split` passes, and so does
`slack_job`, whose loop passes its touch each time round.

A bare access in W0008's quiet loops was considered, and not taken. Such a loop is bounded, so
E1010 checks it. A touch would hide a 640 ms run with no switch point, which is a response-time
problem for every other job as well as a watchman one. E1010's help names the remedy: split the
work across states, so a state entry comes at least every 640 ms (in a one-job program or a
committed action), or let the job yield (a multi-job program yields at loop heads outside committed
actions).

E1010 names the run and the amount over. Its window is probed on yaAGC by
`tests/runtime/watchman.agc` (`runtime::the_night_watchman_trips_on_640_ms_without_newjob`, commit
2c): synced to the set at phase 04000, a run with interrupts on and no access to NEWJOB trips at
640 ms and not at 640 ms − m. Its must-fail test is a one-job program whose one state
runs a bounded loop of about 700 ms. On yaAGC that trips, and statically it fails E1010. Its
passing twin, `watchman_split`, splits the loop across two states (`a → b → done`), and each entry
gets the touch. This replaces semantics.md:1063's
account of the watchman.

### 9.3 TC Trap (no new diagnostic)

yaAGC arms the trap at scaler phase (037) 020 and checks it at 000, so each window is 5 ms (426.67
mct). It trips when the window held no instruction that sets yaAGC's `ExecutedTC`, or held only
such instructions. Those are TC, TCF, CS, DXCH, TS and XCH; the instruction after a BZF, unless it's
EXTEND; and an INHINT or RELINT right after a BZF or BZMF. EXTEND, INHINT and RELINT on their own
don't set it.

So two runs must each be shorter than the window, less what else it can hold. The limit is
**410 mct**: 426 less 5 (at most 4 clock increments and a TIME2 overflow in 5 ms), less about 11 of
slack for the longest instruction that straddles the window's ends and rounding (round 3, S-9).
Each run is divided by `1 − background / 100`, as in 9.1.
- the longest run with no `ExecutedTC` instruction;
- the longest run with only `ExecutedTC` instructions. Lowered code has short ones: a loop of `CS`,
  `TS` and `TCF` is all of them.

yaAGC sets `ExecutedTC` on the transient after a *taken* BZF or BZMF. The instruction graph marks
a branch's two ways, so the verifier reads each instruction by how it was reached: past a taken
BZF, anything but an extended instruction is TC-family; past a taken BZMF, only INHINT and RELINT
(round 3, S-15, made exact in the commit).

The verifier (`verify::tc_trap`) checks both on every program, from the op costs, through loops (a
cycle in the control flow made only of one kind fails at any length). A call into the runtime ends
a run of either kind. The runtime's own runs, the restart window's spin (5.2) among them, are
checked by running: the harness runs yaAGC with the alarms on, so a trip is a restart that fails
the test. A violation in the compiler's code is a compiler bug, not a diagnostic. In `@asm` it is
E0308, beside E0306 and E0307: the block is refused.

### 9.4 What's built

`analysis/load/alarms.rs` runs after 8.7's loop, with these choices:
- **Rupt Lock checks 1, 3 and 4** are built: each stretch, the runtime's dispatch, idle and one
  select step among them, against 2464 mct; each handler run against 139 ms; a stretch into a
  restart ends with the restart's cost, so check 4 is check 1. Check 2, the restart path's own
  stretch, is left to the running tests. Stretches are divided by `1 − background / 100`, with
  the largest `background` of any program.
- **The T3RUPT batch** runs each task due in it once, and once more every `every` after (a task
  has one timer entry, so an arm made before the batch moves only its first run), plus once for
  each run in the batch of a task that arms it; it wakes each job at most once, since a job has
  one sleep at a time. The counters count; T4RUPT, T5RUPT and the stub don't come in it. With
  an interrupt-level load of 100% or more the batch has no bound, and that is E1006's.
- **E1009 as a test's note.** `restart/select_twice` needs a save that outlasts a centisecond,
  four arms and a select, which is over the Rupt Lock's bound in the worst case and far under
  it on the run. It takes `expect-timing: E1006 E1009`: E1009 is the one alarm a test may name.
- **Night Watchman:** `watch_run` is `Timing::runs`, each job's longest run between switch
  points, since every switch point accesses NEWJOB. The touch is not built: every program has the
  DSKY job, so state entries yield outside committed actions, and `night_watchman_loop` and
  `err_night_watchman` test the one place a run goes long, a loop after an action (W0008).
- **TC Trap:** the verifier's 410 mct limit isn't yet shortened by `background`. That is a later
  step, with the restart path's check 2.
- **The select storm (5.5)** is checked only for tasks, since no job runs during a walk: a job's
  next select needs a dispatch, which comes after the walk. A task's runs in a walk count its grid
  and the arms of tasks, not of jobs: a job's arm made before the walk adds one select, and the
  walk it starts ends. `walk` is the fixpoint of 5.5 over the roots of the task's programs. In
  practice it fires near E1006: a task that selects every `g` cs makes a load of about the walk's
  steps over `g`, so a walk over `g` is close to 100%. `err_select_storm` is the case between.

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
    rupt lock: longest stretch 17.9 ms of 28.9 ms (in MAIN's select) · T3RUPT batch 9.3 ms of 139 ms
    night watchman: longest watch run 8.7 ms of 639 ms (ROD_GUIDANCE)
    TASKNEXT steps: READ_RADAR 1
  trusted: none
```

(9.3 + 15.0 + 0.9 + 15.0 = 40.2.) The responses and the interrupts' share are illustrative until
commit 2 measures the interrupts; the stretch (1527 mct) and the segments are today's. The task's
line is illustrative too: its 790 mct is the run alone, and the real line adds T3RUPT's
`per_due.task` and its `cost` per run (6.1), which commit 2 measures. The cycle's 2558 mct is
738 + 826 + 357 + 637 from today's report. 5c extends this with per-segment margins and the tight
pieces.

## 11. Diagnostics, and the tests that prove each check

| Code | Rule | Must fail (expect-error with the numbers) | Must pass |
|---|---|---|---|
| E1001 | `@budget` is on a sub or state, once, a positive constant duration; no other annotation | `err_budget_place` (on a job, twice, of a var, `0mct`, `@deadline(…)`) | `budget_fits` |
| E1002 | each segment, run or sub fits its `@budget` | `err_budget`: "WCET 188 mct, over its budget of 150 mct by 38 mct" | `budget_fits` (1's sample) |
| E1003 | an untimed sleep on a cycle, or starts with no rate a run can't bound, need `period:`; a task's `at:` self-arm needs a bounded `in:` | `err_period_needed` (a `wait_until` loop in a job; a stoppable job in a request cycle; a task re-arming `at:` an unbounded time); `err_main_wait_until` (with the "move it into a job" note) | ex16_4 with `period:`; `request_cycle_sleeps` (6.6) |
| E1004 | `period:` where every gap is known | `err_period_unneeded` | |
| E1005 | no sleepless cycle except in the strictly lowest job; no task re-armed under 1 cs; no task armed from a Slack cycle; no root selecting more often than once a `walk` (5.5) | `err_never_sleeps` (`a → b → a` above another job; two lowest at equal priority; a Slack job at MAIN's priority; a task re-arming `in: 0cs`; a Slack job arming a task); `err_select_storm` (a 1 cs task that selects) | `slack_job` (the lowest job loops) and every job test |
| E1006 | each program's load ≤ its `load_limit`; `background < load_limit`; interrupt-level load < 100%; a select's `walk` bounded (5.5) | `err_overload` (13); `err_background_over_limit`; `err_interrupt_overload` (a 1 cs task whose run is over 1 cs) | `load_fits`, examples/load.moon; `select_once` (TOCK disarms itself, 6.1) |
| E1007 | a job's response ≤ its `deadline` | `err_deadline` (blocked by a lower job's long run) "by N ms" | `deadline_met` |
| E1008 | a periodic task's response ≤ its `every`; a declared-period job's ≤ its `period` | `err_task_overrun` "by N mct"; `err_period_overrun` | the task tests at their rates (12) |
| E1009 | every stretch, the runtime's included, `G + S + to_window + 1cs + m < 140 ms`; the restart path; each handler run `< 140 ms − m`; a stretch into a restart (check 4); no `T5START` in `@asm` | `err_rupt_lock` "by N ms"; `err_rupt_lock_restart` (a long stretch ending in `restart`); `runtime/rupt-lock.agc` released at 140 ms, or cut by a GOJAM at 136 ms, trips on yaAGC | `rupt_lock_margin`; `runtime/rupt-lock.agc` released at 140 ms − m, or cut at check 1's bound, doesn't trip |
| E1010 | each job's `watch_run`, with interference, `< 640 ms − m` | `err_night_watchman` (one job, a 700 ms loop in one state) "by N ms"; `runtime/watchman.agc` trips at 640 ms on yaAGC | `watchman_split` (the loop across two states); `slack_job` (gets its touch) |

Every bound is strict: a check passes when its value is `<` the limit, and the limits above
already take the margin. Every message gives the overrun as "over its X by N", with N in the unit
the declaration used. A
change to the analysis that moves a bound shows in the test. Each number in an expected message is
checked by hand from `moonshot report` and the `--dump=lir` counts that 5a already tests.

**Unit tests**, in `analysis/load/tests.rs`:
- U(J) (6.6): a job started by a task, a sleep off every cycle that wakes once a start, two
  such sleeps, an untimed sleep off every cycle that needs no period, and a select that starts
  only the jobs its programs list;
- tasks (6.1): a task that disarms itself on every path (one-shot), and one on only some (periodic);
- arrivals: a task requester, a job requester with bursts of 2, two requesters summed, a run-once
  requester, a stop-and-start pair by a 1 cs task (U = W per 1 cs, the analysis's value), a
  request chain and a request cycle;
- RTA: a textbook three-task set with known responses; one with jitter; one that diverges; a job
  H with two sleeps of 3 cs and 7 cs, whose wakes count at 3 cs; a prefix of three 5 cs waits
  started every 5 cs, with 4 or more wakes in 15 cs (B-2); a `Bounded` job with a cycle, charged
  through `rel_H`; an equal-priority pair charged 2 × `switch` (S-1);
- the joint loop (8.7): `walk` with a task that arms itself every step, and one that diverges;
- the `TASKNEXT` fixpoint: two tasks whose `k`s rise together to 2, and one capped at 4;
- the jitter fixpoint: a chain A → B → C, and a loop that hits the round limit and is `Unbounded`;
- `Thirds` and `Ratio` at the cs/MCT boundary, and overflow refusal.

## 12. The tests and examples (N4)

The tests land in §17's six commits, and this section says what each one does to the existing
programs (round 3, S-12: one list, §17's). Each commit is green on the default suite and the full
sweep. Every program a commit finds failing is **fixed** in that commit: there's no "or reported".
A load check fails a build only from commit 6.

- **Commits 1-3.** No program changes, except the 16.1 renames (`err_goto_deadline.moon` becomes
  `err_wait_time.moon`, since it tests wait units, E0118 and E0115).
- **Commit 4, the bounded select** (5). select_save, select_once and ex16_5 come under 2464 mct,
  unedited, and 5.6's tests land.
- **Commit 5, the checks as report findings.** Nothing fails a build yet. `moonshot report` prints
  each finding the checks would make ("would fail: E1008 …"). The harness gains the
  `expect-timing` header, which reads those findings:
  ```
  // expect-timing: E1006 E1008
  ```
  It asserts that each named code occurs, and fails on a stale header (a named code that doesn't)
  or on any other timing code. Only E1006-E1009 may be named. E1001-E1005 and E1010 are errors
  everywhere: they're declarations, unbounded rates or the Night Watchman. A test built to stress
  the runtime (a task every 1 cs, a 1 cs poll, a save made long on purpose) may name E1006-E1009,
  because the worst case really is too much: select_twice's four arms and select in one save
  take E1009. `task_staged` (WATCH and PAIR every 1-2 cs) takes `expect-timing: E1006`:
  its interrupt-level load is over 100%, so 8.7 diverges (B-1). Its periods stay as they are, and
  so do `select_once`'s, whose TOCK is one-shot by 6.1. Commit 5 lists every test that takes the
  header, with its codes, and every program whose fixpoint diverges. The harness also asserts that
  no example has any finding. The same commit:
  - checks the programs the lowest-job exemption (6.5) clears: semantics 8.1's ROD, abort.moon,
    requires.moon, restart_safety.moon and phases.moon. Any still failing is fixed;
  - makes every example pass with no header. Where a check still fails, the example changes, for
    example a slower `every` or a lighter DISPLAY in jobs.moon and BRAKING in programs.moon. The
    timing it shows has to be one that works;
  - moves MAIN's `wait_until` loops into jobs (1), and gives ex16_4's job its `period:` (6.4);
  - updates the report output quoted in examples' comments (tasks.moon 27-42 and the others that
    quote `moonshot report`).
- **Commit 6, the flip.** Findings become errors, except the codes a test's header names, which the
  harness compiles as notes (`Options::timing_notes`, not a CLI flag; if it's ever added to the
  CLI, the build prints "timing unchecked"). The `err_*` tests, their twins and examples/load.moon
  land with it.

## 13. Checkpoint F, item 3: what overload means

The plan says "an overload program fails to compile, and says by how much". There are two readings:
- **(a) Visible overload fails.** A program whose work the compiler can see is too much fails:
  `err_overload`'s second case, a 1 cs task with a heavy run, says "program P's load is 112.x% of
  the CPU, over its load_limit of 100% by 12.x%". `background` is a trusted declaration with
  default 0, which means "nothing unseen".
- **(b) Real overload fails.** A program that is overloaded on the real machine fails, which needs
  its unseen load declared. There are two ways to get it (round 3, S-14):
  - **`background:` required** when a program uses a device with unseen load (the radar's or the
    downlink's counters). That's a facility, not a policy, in the same way E1003 requires
    `period:`: the compiler doesn't pick a number, it asks for one where it can't see the load.
  - **A non-zero default.** That is policy: the compiler would choose a number it can't know.

I recommend (a) for 5b. The language has no radar or downlink bindings yet (`$lr` and the others
"come with their hardware models", implementation plan 282; landing radar input is phase 9), so
(b)'s rule would have nothing to name: there's no read the compiler could point to as unseen
load. When those devices land, the task that adds them adds the
required `background:` rule beside them, as E1003 does for `period:`. With (a), the detail is:
- Work the compiler can see (tasks, jobs, interrupts) comes to about 80%, under `load_limit: 90`.
  So with `background: 0`, the default, it compiles.
- Declaring the background it really has, `background: 15` (the radar's counters), puts it at
  95%. It then fails: "program P's load is 95.x% of the CPU, over its load_limit of 90% by 5.x%".

So that test fails *because* of an honest declaration, and undeclared background compiles. That's
inherent in a check that sees only what's declared, until a rule requires the declaration.
`err_overload.moon` carries a comment saying so, and its passing twin, with background left out, is
a program test too. Ryan decides at Checkpoint F whether (a) meets item 3.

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
- an entry's `gap` and `items` in the interface. `JOBSLEEP`'s `gap: 20cs` is the crew's least gap
  between two keys, which bounds how often a flash's answer wakes a job. `PINJKEY`'s `items` are
  how often the DSKY job's work comes at most: keys from the key bucket, the lights test's end each
  5 s, the display slot each 96 cs (PINT4), and a V37 that selects once each 30 s. The bucket
  (KEYDEBT) takes a key only under 64 and each key adds 9, one paid off a 12 cs tick: 8 keys at the
  crew's 20 cs gap, then one each 108 cs. The check charges the sustained rate, one each 100 cs
  (`refill`), and the burst of 8 once, as a one-off of the job's response; a key past the bucket
  waits in the 16-deep ring, and a seventeenth lights OPR ERR. Every select (`SELECTP`) and the
  fresh start set V37's gap (SELCNT) to 30 s, and a V37 keyed inside it waits, its verb and noun
  held on the DSKY, so the check charges one each 3000 cs (`select`) in the programs whose states
  can select from the change_program hook. A select's PROG is one more item, and each
  `dsky_round` call (`PINDISP`, `PINFLASH`) a job makes is one more round, at the rate of the job
  that makes it. A job's select that stops that job is once a start, not a rate: the job can't
  select again until something starts it. MAIN's one select at the start and the DSKY's V37s are
  at least 30 s apart, so where both fit in a response window under 30 s the check charges only
  the larger count (rta.rs `apart`).
  An item costs the job's pass through `start`; a round costs its longest chain through the
  states after it, where `show` (a `dsky_show` call) comes in any round and
  `answer` only in the slot. (Until 7f the job declared one round a second and was listed as
  trusted.)
- **a failure is not a rate**: an abort program's jobs run a bounded number of times, one per
  abort. In the same way, an abort or a restart that ends a job early isn't one of its stoppers
  (6.6, round 3, B-4): the runs it cuts short are a bounded count, not a rate, so `S(J)` leaves
  them out;
- **restart catch-up**: after a restart, `TASKNEXT` catches a task up to at most 4 periods. The
  burst that follows a restart isn't in the load, which is over long windows, and the responses
  don't cover the restart path. The harness checks every `TASKNEXT` against 4 steps from a restart
  until T3RUPT next ends a batch with nothing due (8.4), and 9.1 checks the restart path's
  stretches;
- **the scheduler model** of 8.6, which is this runtime's.

5a checks every piece and segment on yaAGC, and 5b's results are arithmetic on those bounds, so
they're as sound as WCET and these assumptions. 5b doesn't add a run-time check of response times,
because that would need each release's time in the mark log. 5c may add one.

## 16. Docs to change

- semantics.md: line 86 (annotations), 12.2 (the table, and the per-state deadline note), 12.3
  (the model of 8.6, the alarms of 9, with line 1063's watchman), 12.4 (14's table), 16.2, 16.4
  (SERVICER as a job with `period:`, its `wait_until` loop out of `main`), 16.5 (header
  arguments, `@budget` on `run` with a figure that passes).
- semantics.md, the select in steps (select should-fix 9): 9.1 (1264-1273) loses "Stops come
  before starts", which now holds per row; 15 (2216) and the tables at 543, 1655 and 1658 say a
  select takes effect in steps. The changes a program can observe are written down there:
  - a periodic task's grid can shift by up to the walk's length, since its row is stepped then;
  - a new program's tasks can run before every old row has stopped, but no old row runs once the
    select is committed (5.1's `SELSTOP` comes first);
  - an `Option` that a stop makes `None` becomes `None` in that row's step, not at the select's
    save.
- docs/diagnostics.md: E1001-E1010.
- docs/runtime.md: the select in steps, `SELTODO`, the catch-ups and the restart window.
- docs/implementation-plan.md: line 332, the Phase 5 capacity bullet, and Checkpoint F's item 3
  (13).
- jobs-and-scheduler.md: dated amendments for the 1 ms default and for the select in steps. Other
  historical proposals stay as records and aren't rewritten.
- the comments in tests/programs/restart/ex16_4.moon and ex16_5.moon; examples/README.md.
- #moonshot's kb: a-save-routine-must-not-test-a-word-it gains both of 5.3's exceptions and the
  rule that each clear is one `TS`; a-select-starts-listed-jobs-that-have is rewritten for the
  select in steps.

### 16.1 `deadline` → `due`

Every use, by grep (`rg -w -i deadline`, outside docs/proposals and the harness's unrelated
`Instant` field):
- stdlib/waits.moon 6-8 (the parameter, and `DCA (deadline)`);
- hir.rs 354 and 557; resolve.rs 3402, 3418, and 4717-4720 (`fn deadline` becomes `fn due`);
- docs/ir.md 452; semantics.md 560, 728, 982-990, 1649, 1850-1858, 2074;
- examples/states.moon 14, restart_safety.moon 19, phases.moon 69;
- the comments in tests/programs/restart/jobs_waiting.moon, wait_rearmed.moon and
  stop_waiting.moon;
- runtime/sched/sched.agc 28 (`DCA DEADLINE` in a comment) and crates/agc/src/runtime.rs 50;
- tests/programs/err_goto_deadline.moon, which tests wait units (E0118, E0115), not deadlines: it
  becomes `err_wait_time.moon`, with its `.stderr`.

semantics.md 86, 1527, 1898, 1970 and 2024 and the two ex16 comments are the annotation's uses, and
change with 12.2 instead.

## 17. Commits (N4)

Each commit passes the default suite and `MOONSHOT_SWEEP=full`, with fmt and clippy clean, and fixes
every program it finds failing (12). A load check fails a build only from commit 6, which carries
everything it needs.

| Step | Commit | Why it's green |
|---|---|---|
| 1 | annotations in the grammar; `@budget` (E1001, E1002, with `TASKNEXT` at 4 steps); the header fields, stored; E1006's header half; `wait`'s `due` (16.1); semantics 1 and 12.2; diagnostics.md E1001, E1002 | budgets are opt-in, and no test has one yet |
| 2 | the interface's interrupts, `idle`, `switch`, `restart`, `select_step` and counters, measured in costs.rs; the TC-trap verifier; the yaAGC probes of 9.1 and 9.2 (`tests/runtime/rupt-lock.agc`, released or cut by a GOJAM, and `watchman.agc`) | measurements and probes only; the verifier passes today's code |
| 3 | the WCET fixes of 4 (own-root requests, `TASKNEXT`'s open `steps`, `Switch` pieces); `Timing` gains each job's longest run and the `for:` gap a `goto` records | bounds only fall; measured ≤ static holds |
| 4 | the bounded select and the restart window (5); 5.6's tests (restart/select_steps, select_task_abort, select_twice, select_save's twin; select_idle; runtime/select-escalate.agc) and their `NEAR` labels; semantics 9.1 and 15's select text (16); docs/runtime.md; the jobs-proposal amendment; the two kb rewrites | the three select programs green, unedited; full sweep over the new steps |
| 5 | `analysis::load`, all of it, as report findings, with 8.7's loop; the `Load:` section and `--json`; `watch_run` and the touch in yields.rs; the `expect-timing` header and the list of tests that take it (`task_staged`: E1006) and of programs whose fixpoint diverges; MAIN's `wait_until` programs moved into jobs; ex16_4's `period:`; the examples made to pass, and their quoted report output updated | nothing fails a build; the harness checks headers and that examples have no findings |
| 6 | the flip: E1003-E1010 as errors (E1009 replacing 5a's warning); the `err_*` tests and their twins; examples/load.moon and README; semantics 12.3-12.4, 16.x, the plan, diagnostics.md E1003-E1010; the kb update | commit 5 left no finding outside a header |

The analysis is arithmetic on small graphs, so it shouldn't show in test time.
