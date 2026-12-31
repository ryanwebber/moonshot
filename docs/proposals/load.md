# Proposal: budgets, periods, deadlines, the load check and response times

Status: **draft 2, 30 Dec 2026** (t:5b-budget-period-deadline-load). Draft 1 (`5a0a2f1`) had a
two-part review: language and tests, and soundness against runtime/sched. This draft answers it;
the review's items are cited as B1-B8 (blocking) and S1-S16 (should-fix).

Scope: Phase 5, step 5b (docs/implementation-plan.md): `@budget`, a job's `period` and
`deadline`, a program's `load_limit` and `background`; the load check; response times, with
interrupts-off stretches as blocking; the hardware alarms (Rupt Lock, Night Watchman, TC Trap);
the capacity checks. It builds on 5a's WCET (docs/proposals/timing.md, `analysis::wcet`,
`Timing`). 5c does the full timing report; 5b adds only the lines its checks need.

Contents: 1 what is declared · 2 data model · 3 the runtime's interrupts and costs · 4 WCET fixes
first · 5 activations and rates · 6 the load check · 7 response times · 8 hardware alarms · 9 the
report · 10 diagnostics and their tests · 11 the tests and examples · 12 Checkpoint F · 13
capacity · 14 what is trusted · 15 docs to change · 16 commits.

## 1. What is declared, and where

The jobs proposal (jobs-and-scheduler.md 2.2 and 8, approved and built) settled the spelling.
What configures a job, task or program is a **named header argument**, and the one annotation is
`@budget`, a claim about code. Header arguments are the existing `Comma<Arg>` in the item's
parentheses, as `priority:` and `every:` are, so only annotations change the grammar.

| Declaration | Where | Type | Default | Means |
|---|---|---|---|---|
| `@budget(t)` | before a `sub` or a `state`, a task's `sub run()` among them | a constant duration (`mct`, `ms`, `cs`, `s`) | none | each segment of the state, each run of the sub, or the task's run, has WCET ≤ t |
| `period: t` | job header | `time in 1cs .. 1_296_000s` | worked out | the least time between two of the job's activations where the compiler can't time them (5.4) |
| `deadline: t` | job header | `time in 1cs .. 1_296_000s` | none | each activation finishes within t of its release, pre-emption included (7.3) |
| `every: t` | task header (exists) | | one-shot | a periodic task's period, and its deadline (7.2) |
| `load_limit: p` | program header | `int in 1 .. 100` | 100 | the program's load, in percent of the CPU, is ≤ p (6) |
| `background: p` | program header | `int in 0 .. 99` | 0 | load the compiler can't see, in percent: counter cycle stealing beyond the clocks, downlink, DSKY, radar (6) |

```moonshot
task READ_RADAR(every: 10cs) {
    @budget(8ms)
    sub run() { altitude_rate = $lr::velocity_z(); }
}

job ROD_GUIDANCE(priority: 22, on_error: OnError::Restart, deadline: 150ms) { … }
job SERVICER(priority: 20, period: 2s, deadline: 1500ms) { … }   // wakes by wait_until (5.4)

program P66(number: 66, abort: P66_SAFE, load_limit: 85, background: 15) { ROD_GUIDANCE, READ_RADAR }
```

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
  instance, from entry to return. A task run's goes from T3RUPT's call to `TASKOVER`.
- **A budget includes per-program runtime terms**: `dispatch` costs 98 + 60 × jobs, `TASKAT` 128 +
  90 × timers, and so on. So adding an unrelated job or task can break a budget that held. E1002's
  message lists the runtime calls in the segment with their costs, so this shows.
- **A `run` without `@budget` has no budget.** The jobs proposal gave it a 1 ms default. Even a
  minimal periodic task's run is far more than that: a 1 cs task alone is 700 mct, 8.2 ms. It
  pays `TASKNEXT` and its end save, and this draft's WCET fixes (4) shrink that, but not to 85 mct.
  A default would also be policy. The load check and the task's response time bound every run,
  budget or not. This is recorded as a dated amendment to jobs-and-scheduler.md 2.2 (S14).

**Header arguments** go through resolve.rs `header` and `hir::Field`, so an unknown, repeated,
mistyped or out-of-range one gets its existing error. `hir::Job` gains `period` and `deadline`;
`hir::Program` gains `load_limit` and `background`. `background ≥ load_limit` is E1006 at the
header: nothing would fit.

**`deadline`.** The word now means a job's response bound. The stdlib's `wait` keeps its saved
wake time in a parameter that draft 1 also called `deadline`; it becomes `due`
(`state wait (due: time)`), so the word means one thing. Semantics 12.2's per-*state* deadline is
gone: a deadline is per job, from each release (7.3). A response bound on one state is that
state's job's `deadline` when the state is an activation's start. Semantics says so.

**MAIN.** It comes from the prelude, so it can't declare `period:` or `deadline:`. A program whose
`state main` loops on `wait_until` gets E1003 with a note: move the loop into a declared job, and
have MAIN start it (B1). examples/testing.moon, restart/ex16_2.moon, restart/wake_kept.moon and
the 16.4 sample change this way. No gap is derived from `due + d` arithmetic, and E1003 is never
a report-mode code.

## 2. The data model

A new pass, `analysis::load`, runs on each `Compilation`. It works over MIR (the state graph),
`Roots` (who requests whom) and `Timing` (the costs). It has two halves.
- **Rates** (5) need only MIR and `Roots`. E1003-E1005 come from this half and don't wait on WCET.
- **Load and responses** (6, 7, 8) need `Timing`, and run only if WCET succeeded.

```rust
/// Time in thirds of an MCT: 1 mct = 3, 1 ms = 256, 1 cs = 2560. Every duration the language
/// writes is a whole number of these, so nothing is rounded.
pub struct Thirds(u64);

pub struct Load {
    pub rates: Rates,                        // 5: no Timing needed
    pub programs: IndexVec<ProgramIdx, ProgramLoad>, // in Roots::programs order, P00 first
    pub blocking: Blocking,                  // 7.1
}
pub struct Rates {
    pub jobs: Vec<JobRate>,                  // in Roots::jobs order (MAIN first)
    pub tasks: Vec<TaskRate>,                // in Roots::tasks order
}
pub struct JobRate {
    pub graph: ActivationGraph,              // 5.2
    pub kind: RateKind,                      // Cyclic { period: PeriodSource }, Bounded { count },
                                             //  Slack (the lowest job's sleepless cycle, 5.5)
    pub arrivals: Arrivals,                  // 5.6: releases in any window
}
pub struct Arrivals { pub sources: Vec<(Writer, ArrivalCurve)> }
pub enum ArrivalCurve {                      // how many releases in a window of length w
    Periodic { gap: Thirds, jitter: Thirds, burst: u32 },   // burst × ⌈(w + jitter) / gap⌉
    Bounded(u32),                            // at most n, ever
}
pub struct ProgramLoad {
    pub program: ProgramId,                  // P00 is the set of roots in no program
    pub roots: Vec<Writer>,
    pub terms: Vec<LoadTerm>,                // each task, job, interrupt, the counters, background
    pub responses: Vec<Response>,
}
pub struct LoadTerm { pub of: LoadSource, pub work: Thirds, pub per: Thirds, pub note: Option<Cycle> }
pub struct Response { pub of: Writer, pub release: At, pub bound: Bound, pub terms: Vec<RtaTerm> }
pub enum Bound { Met(Thirds), Over(Thirds), Unbounded }
pub struct Ratio { num: u128, den: u128 } // checked arithmetic, compared by cross-multiplying
```

A program's total, its limit, a response's deadline and the margins are worked out from these
when needed (`ProgramLoad::total()`, `Response::deadline(&Hir)`), never stored twice.
`Writer` is roots.rs's root type (`Job(usize)`, `Task(usize)`). `At` and `SegmentId` are wcet.rs's.
Percentages are rounded only when printed, and a margin is printed rounded towards failing.

The **largest cycle ratio** (6.1) uses Howard's policy iteration on exact `Ratio`s. It ends at the
exact optimum in finitely many steps, and on these graphs (tens of nodes) in a few. A unit test
checks it against brute-force cycle enumeration on random small graphs.

`Load` goes in `Compilation` beside `Timing`. `moonshot report` renders it, and `--json` emits it
(9).

## 3. The runtime's interrupts, and the costs 5b adds

5a declared the calls and the `dispatch` path. 5b adds what it needs from timing 3.2 to
interface.moon; costs.rs measures each item the way it measures calls, and an undercount fails
there.

```moonshot
extern interrupt T3RUPT {
    cost: …,                                        // way in, T3DONE, SETT3, RESUME
    per_due: { wake: …, disarmed: …, task: … + … * timers },
}
extern interrupt T4RUPT { cost: …, every: 12cs }   // cut to its clock: 120 ms
extern interrupt T5RUPT { cost: …, every: 10cs }   // T5IDLE: 100 ms with no T5 task, guaranteed
extern interrupt stub   { cost: … }                // T6RUPT, KEYRUPT1/2, MARKRUPT, UPRUPT, DOWNRUPT, RADARUPT
extern path idle        { cost: … + … * jobs }      // CHANJOB → DUMMYJOB: inhibited
extern path switch      { cost: … }                 // CHANG1's switching path, to CHANJOB (4)
extern counters         { cost: 4mct, every: 1cs }  // TIME1, TIME3, TIME4, TIME5: a cycle each
```

The values are placeholders until commit 2 measures them. Notes:
- **`every`** is the least time between two of the interrupt. T5RUPT always comes at least every
  100 ms: T5DISP sets TIME5 on every run, to the T5 task's period or to T5IDLE's 100 ms, and
  every restart sets it to come within 30 ms (t5disp.agc). A program's own T5 task (only through
  `@asm` today) comes more often, so its rate is a trusted declaration (14).
- **Sporadic interrupts** (`stub`, no `every`) are counted at least once in every response window
  (7), even with `background: 0`. Their rate goes under `background`.
- **DOWNRUPT** is periodic, every 20 ms after a write of channels 034 and 035, in yaAGC
  (agc_engine.c 642-650, 1870). The runtime never writes them, so here it's a sporadic stub. A
  telemetry runtime would give it `every: 2cs`.
- **Handlers include their exit.** Each handler's cost runs to its `RESUME`, and includes its
  `exit_to_ownend` where it drops the job.
- **`inhibited` costs** stay equal to path costs (timing 12). That overstates a stretch that
  releases inside a routine, but never understates one.

## 4. WCET over-approximations to fix first (S1, B8a)

Draft 1 excused large numbers that are the analysis's own. Fix these before any check counts
against a test:

1. **A task's end save tests every task's requests.** `lower.rs apply_requests` reads
   `self.reached().requests` and `named_rows`, which cover the whole interrupt context. Every
   task's save then tests (and is charged for) every request bit any task makes. Fix: lowering
   uses the root's own `Roots::requested` entry, so a task tests only the rows it names. This
   changes code, not just cost: each task's save gets smaller.
2. **`TASKNEXT` is charged for 4 periods (250 mct).** Its cost becomes
   `cost: a + b * steps` in the interface, with `steps` in 1..=4. The analysis charges
   `steps = min(4, 1 + ⌈(J + R) / every⌉)`, where `R + J` is the task's response bound with its
   jitter (7.2). It starts at `steps = 2` and iterates; the iteration is monotone and capped at 4,
   so it ends. This is sound because a run that starts within k periods of its due time steps at
   most k + 1 times, and the response check is what bounds the start. If the check fails, its
   bound is still sound, because at 4 steps the cost is the full one.
3. **Each state-entry yield is charged a full switch.** Today that's `CHANG1`'s path plus two
   dispatches, about 394 mct with 4 jobs. The fix:
   - A yield's edge in a segment costs its no-switch path: `CCS NEWJOB` with NEWJOB at +0, then
     `TC`, a few mct.
   - The switch is a new piece kind, `Switch`: `CHANG1` to `CHANJOB`, a dispatch to the higher
     job, and later a dispatch back. It's charged to the higher job's activation. Each activation
     of a job that pre-empts at a yield pays two (in and out), in its `C` (7.3).
   - The harness checks a yield that switched against `Switch`, and one that didn't against the
     yield's edge.
   - Lower-job blocking (7.3) includes one `switch`, since the woken job waits for the lower job's
     next yield and then that yield's switch.
4. **Wording.** Draft 1's "4.7 ms" was MARK, a one-shot task. A minimal 1 cs periodic task alone
   is 700 mct (8.2 ms), and 1327 mct beside a second one, which is fix 1's cost.

The commit's tests check that each fix lowers the bound and that every program run still has
measured ≤ static.

## 5. Activations and how often they come

An **activation** is what a root does from a release to its next sleep or end: a task's run, or a
job's code from a start or a wake. Another job can't pre-empt it except at yields (7.3). A
deadline is counted from its release.

### 5.1 Tasks

Arming an armed task does nothing; only a disarm followed by an arm moves its grid (S7). So:
- **A periodic task** runs at most once every `every` while armed. Each time its requesters can
  disarm it and arm it again, it can also run once off the grid. Its arrival curve is its grid
  plus the disarm-and-arm pairs' curve (5.6).
- **A one-shot task** runs once for each arm (`arm`, `schedule_at`): its requesters' curve.
- **A task that arms itself** (a one-shot that re-arms in its run) takes as its gap the least
  `in:` offset, by range analysis, or the least `at:` minus now where that's known. With an offset
  under 1 cs, or an `at:` that may be now, it would run again inside the same T3RUPT batch, so it's
  E1005 (B6).

A task's work per run is its run's WCET (4.2's `TASKNEXT` included) plus T3RUPT's `per_due.task`,
plus T3RUPT's own `cost` once per run, since in the worst case each run is its own batch.

### 5.2 Jobs: the activation graph

Each job's code is a graph of its states (in that job's copy). It is built from MIR per job:
- **Nodes.** One node per state instance, with the WCET of its segments from `Timing`: arrived,
  dispatched and woken.
- **Transitions.** An edge `S → T` for each `GotoState` in S, weighted with T's arrived segment,
  or its dispatched one if it has none. A `goto` into a state with exits continues, at that
  state's `exit`, to the arm of *that* site. That holds when the state exits from its own body,
  as both waits do. Otherwise it continues to any of its sites' arms, which over-approximates.
- **Sleeps.** In each wait, the edge from its entry segment to its woken segment is a sleep. Its
  weight is the woken segment plus T3RUPT's `per_due.wake` (B7). Its gap comes from the `goto`
  that entered it (5.3).
- **Start and ends.** The start node is point 1, with its dispatched segment. The ends (`done`,
  `goto $program::…`, aborts, `restart`) have no successor.
- **Restarts from the own job's start (5.6).** If the job can be started again after an end, there
  is an edge from each end to the start node. If another root can stop it, there is an edge from
  *every* node to the start node (B5). Either edge's gap is the job's start arrivals' least gap.

### 5.3 A sleep's gap

`goto wait(for: d)` saves `due = now + d` from the clock (TIME2, TIME1). It sleeps until the
T3RUPT that finds `due` reached, and T3 and TIME1 count in the same scaler phase: yaAGC
increments TIME1 and TIME3 on the same tick (agc_engine.c 2112-2131). So a wake happens at a tick,
at or after the tick where the clock reads `due`.
- If the previous release was a wake (and so at a tick), `now ≥` that tick, and the next wake's
  tick is at least `d` later.
- If the previous release was a start, which may be between ticks, the next wake can come as
  little as `d − 1cs` after it.

So the gap between *the ticks that release* two activations is `d`, and the time from a release
to the job actually running is release jitter (7). On a cycle, every sleep's gap is `d`. A first
wake after a start has gap `d − 1 cs`, and that difference is one activation's worth of jitter,
which 5.6 counts.

`d` is the `for:` argument's least value by range analysis, recorded on the `goto` when it lowers.
It's known when that is at least 1 cs. `wait_until(time: t)`, a `for:` that can be under 1 cs, and
a sleep in `@asm` have no gap the compiler knows. The gap is measured between release ticks (S9).

### 5.4 Where a period comes from

For each job, after 5.5's exemption, every cycle of its activation graph must pass at least one
gap edge (a sleep or a restart edge), and every gap edge on a cycle must have a known gap, or the
job must declare `period:`.

- **Worked out.** Every gap edge on every cycle, the start edges among them, has a known gap.
  `period:` is then E1004: there's nothing for it to declare (S3).
- **Declared.** Some gap edge on a cycle has no known gap: a `wait_until`, an unbounded `for:`, or
  a start whose requesters' rate is unknown. *Each* such edge's gap is the declared `period`, even
  when one cycle has several (S9). The report lists it as trusted. Without one it's E1003, naming
  the edge.
- **Checked where it can be.** A `wait_until` whose time has passed wakes at once. So a job that
  declares `period:` must also have each activation that follows an untimed edge finish within
  `period` of its release, or the next one can come sooner. Its response is checked against
  `period` like a task's against `every` (E1008, 7.2), even without a `deadline` (S4).
- **No cycle** (it runs to its end): the job runs once for each start, and its arrivals are its
  start requests' (5.6).

### 5.5 A cycle with no sleep

A cycle with no gap edge means the job can run forever without sleeping. Its load has no bound,
and no job of lower priority runs. It's E1005, with the cycle, **except in the strictly
lowest-priority job** of the program (B8b). Nothing runs below that job, so its sleepless cycle is
the job taking the slack:
- its `RateKind` is `Slack`, and it isn't in the load sum (6);
- it's still blocking for every other job, through its longest run between switch points (7.3);
- it's still under the Night Watchman (8.2), so it must yield.

"Strictly" means no other root in the program shares its priority. Two lowest jobs at the same
priority starve each other, so that's still E1005. A `period:` doesn't help: it says how often
activations come, not how long one is.

### 5.6 Arrivals: requests, chains, and jobs started more than once

A root is started (or armed) by the roots whose code commits a request at a save. A start of a
running job is dropped (semantics 17, 12), and a stop then a start makes a new activation. Draft 1
undercounted this (B5, B6):

- **One activation, several saves.** A requester's activation can pass several saves that each
  commit a start of J, one per state. Each state's save commits its own requests. If J ends, or is
  stopped, between two of them, J starts twice with almost no gap. So a requester R contributes
  `burst = n_R`, the most request-committing saves on any path of R's activation that request J,
  in each of R's activations.
- **Several requesters.** Their curves add: J's arrivals are the sum over requesters, not the
  least gap.
- **A requester's curve** is its own activation curve times its burst.
  - A task requester takes its `every` with its jitter.
  - A job requester takes its arrival curve: its cycle's least time between two requesting
    activations.
  - A requester that runs once, such as MAIN or an abort program's job, gives `Bounded(n_R)`.
  - A select or abort that starts a program's jobs is a request by the selecting root, with that
    root's curve. An abort path is a request by no root: a failure isn't a rate (14). So an abort
    program's jobs are `Bounded` by the number of aborts.
- **Chains** (A starts B, B starts C) are computed in topological order of the request graph.
- **A cycle in the request graph** (A starts B, B starts A, or a task that arms the job that
  arms it) has no rate the compiler can work out. Each root on it whose own activation graph is
  acyclic needs a declared `period:` (E1003). A root on it that already has a worked-out cycle
  takes that cycle's rate, and the request cycle is satisfied.
- **Jitter.** A start inherits its requester's release jitter plus the requester's response time
  to the committing save, since the request takes effect at that save. A wake's jitter is the T3
  latency (7.1) plus 1 cs of quantisation. A start's first wake adds 1 cs, from 5.3.

J's start node is then released at most `Σ_R burst_R × ⌈(w + J_R) / gap_R⌉` times in any window of
length w. The restart edges of 5.2 carry the least `gap_R / burst_R` for the load's cycle ratio,
which is sound because bursts are spread no closer than that on average.

## 6. The load check

### 6.1 A job's utilisation

A job's utilisation is the **largest cycle ratio** of its graph: over the cycles, the work on the
cycle divided by the sum of its gaps. A cycle can't take less than the sum of its gaps between
release ticks (5.3), and does at most the sum of its work, so the ratio bounds the job's share of
the CPU over any long window. A job that's `Bounded` has utilisation 0 and appears in the
responses as a one-off (7.3). A `Slack` job is left out.

### 6.2 The sum

For each declared program, the roots that can run while it's selected are its own and every root
in no program (MAIN, and what only it starts): those run on through selects, and an abort doesn't
end them. P00 is the set of roots in no program, at the defaults.

```
load(P) =  Σ tasks T of P        work(T) × rate(T)                  (5.1, burst and arms included)
         + Σ jobs J of P         utilisation(J)                     (wakes' T3RUPT cost included)
         + Σ interrupts I with every    cost(I) / every(I)
         + counters.cost / counters.every
         + background(P) / 100
```

If this is over `load_limit(P) / 100`, E1006 says by how much, and gives the terms (10).

## 7. Response times

### 7.1 Interrupt-level blocking and latency

Nothing pre-empts code that runs with interrupts inhibited. So the **interrupt blocking** `B_int`
is the longest of:
- every inhibited stretch in job code (`Timing.stretches`), including the dispatch after a leave;
- the runtime's own: `dispatch`, `idle` and `switch`;
- the restart path, from GOJAM to its first `RELINT`, because the guaranteed interrupts must also
  come in time after a restart (8.1).

A stretch with no bound (`Stretch.wcet` None: it reaches the exit or a restart) isn't blocking,
since nothing after it is the program's.

**The interrupt-level busy period** `I_busy` (S5) is the longest time interrupts run back to back:
T3RUPT batches, T4, T5 and a sporadic one. It's the least fixpoint of

```
I = B_int + Σ_{tasks T} ⌈(I + J_T) / gap(T)⌉ × work(T)
          + Σ_{interrupts K with every} ⌈(I + J_K) / every(K)⌉ × cost(K)
          + Σ_{sporadic K} cost(K) + counters(I)
```

This includes tasks that come due again while a batch runs: T3RUPT's loop runs them in the same
batch. It diverges when interrupt-level utilisation is ≥ 100%, and that is E1009 (8.1).

### 7.2 Tasks

Tasks run back to back in T3RUPT, by due time, not by priority. So every other item at interrupt
level can come before a task T:

```
R(T) = B_int + work(T)
     + Σ_{K ≠ T at interrupt level} ⌈(R(T) + J_K) / gap(K)⌉ × work(K)
     + Σ_{sporadic K} cost(K)
     + counters(R(T)) + background × R(T)
```

R(T) is measured from T's due tick, and T's own release jitter is in `B_int`. A periodic task
must have `R(T) ≤ every(T)`, or E1008 gives the terms and by how much. That condition is
sufficient, not necessary. `TASKNEXT` skips a run only when the run *starts* more than one period
late (S7), but `R ≤ every` also keeps runs from overlapping and is what bounds `TASKNEXT`'s steps
(4.2). A one-shot task has no deadline. The iteration stops once it passes the deadline. If the
other interrupt-level utilisation is ≥ 100%, the bound is `Unbounded`.

### 7.3 Jobs

Jobs switch only where one yields, sleeps or ends (`CHANG1`, `SLEEPJOB`, `ENDOFJOB`, a leave).
At job level the scheduler is cooperative, and the compiler places the yields. So a released job
first waits for the running lower job to reach its next switch point and take its switch. 5b adds
one measure to `Timing`: per job, its **longest run**. That's the longest path between two switch
points (a segment's start or a yield's return, up to a yield's call, a sleep or a leave), found
like a segment with yields as ends.

For a job J and each of its releases a (its start and each wake), with work `C(a)` (the longest
path from a to its next sleep or end, through yields at their no-switch cost):

```
R(a) = J_a                                                                   (its release jitter)
     + max_{L ≤ prio J, L ≠ J} (longest_run(L) + switch)                     (one lower job)
     + C(a)
     + Σ_{H > prio J, or = and H ≠ J; H with arrivals}
           arrivals_H(R(a)) × (C_max(H) + 2 × switch)
     + Σ_{H > prio J, Bounded(n)} n × total(H)
     + Σ_{K at interrupt level} ⌈(R(a) + J_K) / gap(K)⌉ × work(K)
     + Σ_{sporadic K} cost(K) + counters(R(a)) + background × R(a)
```

- `arrivals_H(w)` is H's arrival curve (5.6): how many releases of H a window of w can hold.
- `C_max(H)` is H's largest activation, and `total(H)` a bounded job's longest path from start to
  end.
- Equal priorities count as higher. The order between them is the job table's, which the program
  doesn't control.
- The lowest job's `Slack` cycle counts here as one lower job's `longest_run`, like any other.

A job with `deadline: D` must have `max_a R(a) ≤ D`, or E1007 names the release, by how much, and
the terms. A job that declares `period:` is checked against it for the releases after untimed
edges (5.4), with E1008.

### 7.4 What the analysis assumes about the scheduler

The compiler provides facilities, not policies, and the runtime owns scheduling. But a response
time is a fact about one scheduler, so the analysis models this runtime's: fixed priorities;
switches only at yields, sleeps and ends; a T3RUPT batch by due time; an absolute-time wake list;
and the interface's costs. That model is written down here and in semantics 12.3. It's where the
AGC bends the principle: a different scheduler would need a different analysis, just as it would
need a different `CHANJOB`. Two smaller bends are the default `load_limit` of 100, and the
lowest-job exemption of 5.5. Neither is a choice the analysis makes for the program: 100% is the
CPU, and the slack is what's left. The compiler checks only what's declared, plus what makes those
checks mean something (a bounded activation, a known period) and what the hardware enforces (8).

## 8. The hardware alarms

Each check comes from yaAGC's model of the alarm (agc_engine.c 1990-2110, checked against
virtualagc 0cfe36b). The scaler ticks every 0.3125 ms.

### 8.1 Rupt Lock (E1009)

At scaler phase 0400 of every 160 ms, yaAGC sets `RuptLock` and `NoRupt`. Any instruction outside
an interrupt clears `RuptLock`, and any instruction inside one clears `NoRupt`. If either is still
set 140 ms later (phase 0300), the alarm trips and the computer restarts. So the lock trips on
140 ms with no interrupt at all, or 140 ms inside interrupts (B2). It does *not* trip on a 140 ms
stretch, as draft 1 had it.

Inhibited job code is outside an interrupt, so a stretch clears `RuptLock` but holds `NoRupt`. The
only interrupt every program is guaranteed is T5RUPT, at most 100 ms apart (T5IDLE, 3), with T4 at
120 ms. Suppose the last interrupt instruction ran at t and T5 comes due just before t + 100 ms.
If a stretch S starts at that moment, the next interrupt instruction comes at about
t + 100 ms + S. So the checks are:
- **Stretches:** `G + S < 140 ms` for every inhibited stretch S of `B_int` (restart path included),
  with `G = 100 ms` the guaranteed gap. That is, S < 40 ms (3413 mct).
- **Inside interrupts:** `I_busy < 140 ms` (7.1).

E1009 reports the stretch, its bound and by how much it's over. This replaces 5a's rupt-lock
warning. The test that proves it (10) is a runtime program whose stretch starts just before T5
is due and trips the alarm on yaAGC, with its static twin failing E1009.

**What this already finds.** select_once's `$program::select` save has a 3831 mct (44.9 ms) static
stretch, and ex16_5's 4245 mct (49.7 ms), both over 40 ms. SELECTP's cost grows with
67 × timers². If the yaAGC probe shows a real select can hold interrupts off that long, the
select is a runtime bug that tests miss through luck of phase. I'll post it to #moonshot as a
finding, and fix it in the runtime (SELECTP releasing between rows, as Luminary's long routines
do), not by excusing it in the check.

### 8.2 Night Watchman (E1010)

At phase 04000 of every 1.28 s, yaAGC sets `NightWatchman`. Any access to address 067 (NEWJOB)
clears it. If it's still set 640 ms later, the alarm trips (B3). The runtime reads NEWJOB:
- at every yield (`CCS NEWJOB`);
- in the idle loop, each time round (`ADVAN`);
- where `CHANJOB` and the wake in T3RUPT write it (sched.agc, timers.agc).

A job's code can go 640 ms without one of those only inside a run between switch points. So, for
each job, `longest_run(J)` plus the interference in that window (higher jobs' runs don't count,
because a switch to them accesses NEWJOB; interrupt-level work does) must be under 640 ms:

```
W = longest_run(J) + Σ_{K at interrupt level} ⌈(W + J_K) / gap(K)⌉ × work(K) + counters(W) + background × W < 640 ms
```

T3RUPT's wakes would clear the watchman too, but no wake is guaranteed, so they aren't counted.
E1010 names the run and the amount over. Today a program with one job has no yields, and a
restartable job's committed actions have none (W0008), so these are where E1010 can fire.
yields.rs gains one rule: a sleepless cycle (5.5) with no NEWJOB access gets a loop-head yield
even in a one-job program. That yield costs a few mct and is there only for the watchman. The
must-fail test is a one-job program whose W0008 loop runs about 700 ms, which trips on yaAGC, and
its static twin fails E1010.

### 8.3 TC Trap (no new code)

The trap trips on 5 ms (427 mct) in which every instruction was a TC or TCF, or in which none set
yaAGC's `ExecutedTC`. The instructions that set it are TC, TCF, CS and DXCH, and transients of
INHINT, RELINT, EXTEND and BZF. Compiled and runtime code can't trip it:
- Every loop lowering emits tests and stores, so there are no TC-only loops.
- No block runs 427 mct without a TC-family instruction. A new LIR verifier asserts this, and
  costs.rs asserts it for the runtime: the longest straight run between TC-family instructions,
  from the op costs.
- A violation is a compiler bug, not a diagnostic. In `@asm` the verifier's finding is E0307's
  family (timing 12): the block is refused.

## 9. The report

`moonshot report` gains a `Load:` section after `Timing:`, for each checked program. `--json`
emits the same as `Load` (2). An illustrative sketch (the numbers add up; the real ones come from
commit 4):

```
Load (worst case, of the CPU):
  P66: 46.9% of its load_limit 85%, 38.1% to spare
    READ_RADAR      task   1133 mct every 10 cs                         13.3%
    ROD_GUIDANCE    job    3021 mct a cycle of 200 ms                   17.7%
                           (rod_hold → wait → rod_hold.then.elapsed)
    T4RUPT, T5RUPT, counters                                             0.9%
    background      declared                                            15.0%
    responses: READ_RADAR 18.4 ms of 100 ms (every) · ROD_GUIDANCE 63.0 ms of 150 ms (deadline)
    rupt lock: longest stretch 31.0 ms of 40 ms (in ROD_GUIDANCE's save) · busy 12.1 ms of 140 ms
    night watchman: longest run 41.0 ms of 640 ms (ROD_GUIDANCE)
  trusted: SERVICER's period 2 s (wait_until)
```

(13.3 + 17.7 + 0.9 + 15.0 = 46.9.) 5c extends this with per-segment margins and the tight pieces.

## 10. Diagnostics, and the tests that prove each check

| Code | Rule | Must fail (expect-error with the numbers) | Must pass |
|---|---|---|---|
| E1001 | `@budget` is on a sub or state, once, a positive constant duration; no other annotation | `err_budget_place` (on a job, twice, of a var, `0mct`, `@deadline(…)`) | `budget_fits` |
| E1002 | each segment, run or sub fits its `@budget` | `err_budget`: "WCET 188 mct, over its budget of 150 mct by 38 mct" | `budget_fits` |
| E1003 | an untimed gap on a cycle, or a request cycle, needs `period:` | `err_period_needed` (`wait_until` loop in a job; a requests cycle); `err_main_wait_until` (with the "move it into a job" note) | ex16_4 with `period:` |
| E1004 | `period:` where every gap is known | `err_period_unneeded` | |
| E1005 | no sleepless cycle except in the strictly lowest job; no self-arm or burst with no gap | `err_never_sleeps` (`a → b → a` above another job; two lowest at equal priority; a task re-arming `in: 0cs`) | `slack_job` (the lowest job loops) and every job test |
| E1006 | each program's load ≤ its `load_limit`; `background < load_limit` | `err_overload` (12); `err_background_over_limit` | `load_fits`, examples/load.moon |
| E1007 | a job's response ≤ its `deadline` | `err_deadline` (blocked by a lower job's long run) "by N ms" | `deadline_met` |
| E1008 | a periodic task's response ≤ its `every`; a declared-period job's ≤ its `period` | `err_task_overrun` "by N mct"; `err_period_overrun` | the task tests at their rates (11) |
| E1009 | stretches + 100 ms, and the interrupt busy period, < 140 ms | `err_rupt_lock` "by N ms"; `runtime/rupt-lock-*.agc` trips on yaAGC | `rupt_lock_margin` |
| E1010 | each job's run between NEWJOB reads, with interference, < 640 ms | `err_night_watchman` "by N ms", and its yaAGC twin that trips | `slack_job` (gets its watchman yield) |

Every message gives the overrun as "over its X by N", with N in the unit the declaration used. A
change to the analysis that moves a bound shows in the test. Each number in an expected message is
checked by hand from `moonshot report` and the `--dump=lir` counts that 5a already tests.

**Unit tests**, in `analysis/load/tests.rs`:
- Howard against cycle enumeration on random small graphs, and a self-loop with no gap;
- arrivals: a task requester, a job requester with bursts of 2, two requesters summed, a run-once
  requester, a stop-and-start pair (B5's 1 cs example, which gives W/2 cs), a request chain and a
  request cycle;
- RTA: a textbook three-task set with known responses; one with jitter; one that diverges;
- `TASKNEXT`'s steps fixpoint;
- `Thirds` and `Ratio` at the cs/MCT boundary, and overflow refusal.

## 11. The tests and examples (B8, S2)

In this order:
1. **WCET fixes first** (4). Then measure what's left.
2. **The lowest-job exemption** (5.5) clears semantics 8.1's ROD, abort.moon, requires.moon,
   restart_safety.moon and phases.moon. Each of these is checked, and any still failing gets
   fixed or reported.
3. **Every example passes with no header.** Where a check still fails, the example changes, for
   example a slower `every` or a lighter DISPLAY in jobs.moon and BRAKING in programs.moon. The
   timing it shows has to be one that works.
4. **Only then are the tests counted.** A test built to stress the runtime (a task every 1 cs, a
   1 cs poll) may fail E1006-E1008 because the worst case really is too much. A 1 cs task can lose
   runs (S7), so failing those tests is partly right. Each such test says so in a header:
   ```
   // expect-timing: E1006 E1008
   ```
   The harness compiles it with those codes as notes, asserts that each named code occurs, and
   fails if one doesn't (a stale header) or if any other timing code does. Only E1006-E1008 may be
   named. E1001-E1005, E1009 and E1010 are errors everywhere: they're declarations, unbounded
   rates or hardware alarms. A run still checks measured ≤ static for every piece.

`--timing=report` is a harness option (`Options::timing_notes`), not a CLI flag. If it's ever
added to the CLI, the build prints "timing unchecked". Commit 6 lists each test that takes the
header, with its codes.

## 12. Checkpoint F, item 3: what overload means (S16)

The plan says "an overload program fails to compile, and says by how much". The check can see
only what's declared, so the program that fails is one whose **declared** load is too much:
- Work the compiler can see (tasks, jobs, interrupts) comes to about 80%, under `load_limit: 90`,
  so with `background: 0`, the default, it compiles.
- Declaring the background it really has, `background: 15` (the radar's counters), puts it at
  95%. It then fails: "program P's load is 95.x% of the CPU, over its load_limit of 90% by 5.x%".

So the test fails *because* of an honest declaration, and undeclared background compiles. That is
inherent in a check that sees only what's declared. `err_overload.moon` carries a comment saying
so, and its passing twin, with background left out, is a program test too. The coordinator is
putting this to Ryan as the meaning of Checkpoint F's item 3. A program that overloads on visible
work alone, such as a 1 cs task with a heavy run, also fails E1006, and that's `err_overload`'s
second case.

## 13. Capacity

The runtime's tables are fixed per root, so most of Luminary's capacity checks hold by
construction. Each item of jobs-and-scheduler.md 8 maps to the code that covers it:

| Luminary's | Here | Check |
|---|---|---|
| restart groups and phases | a resume table per job, one point per restart point | at most 511 a job (E0817) |
| core sets (7 for jobs) | a row and a slot per job, whether it's running or not | by construction: a start never finds none free. A program change ends jobs in its save before it starts others, and the rows are the jobs', so ending ones take nothing from starting ones |
| VAC areas (5) | none until the interpreter | phase 6: FINDVAC per job that needs one, and the push-down depth |
| Waitlist slots (9) | a timer entry per task and one wake entry per job | by construction: an arm finds its own entry |
| erasable, fixed memory, fixed-fixed tables | | E0818, E0819, E0914 |
| 1201/1202 (no core set or VAC area free) | | the load and response checks (6, 7), and the rupt lock (8.1) |

SELECTP's 67 × timers² is where this runtime's own 1201/1202 shows up: as programs grow, the
select's stretch dominates blocking and is the first thing E1009 catches.

## 14. What is trusted

The report lists each of these, and nothing checks them:
- a job's declared `period`, beyond the response check of 5.4;
- a program's `background`;
- the interface's interrupt costs and `every`s (measured by costs.rs, as calls are), and a T5
  task's period;
- **a failure is not a rate**: an abort program's jobs run a bounded number of times, one per
  abort;
- **restart catch-up**: after a restart, `TASKNEXT` catches a task up to at most 4 periods. The
  burst that follows a restart isn't in the load, which is over long windows. The responses don't
  cover the restart path either; that's the restart sweep's job;
- **the scheduler model** of 7.4, which is this runtime's.

5a checks every piece and segment on yaAGC, and 5b's results are arithmetic on those bounds, so
they're as sound as WCET and these assumptions. 5b doesn't add a run-time check of response
times, because that would need each release's time in the mark log. 5c may add one.

## 15. Docs to change (S13)

- semantics.md: line 86 (annotations), 12.2 (the table, and the per-state deadline note), 12.3
  (the model of 7.4, the alarms of 8), 12.4 (13's table), 16.2, 16.4 (SERVICER as a job with
  `period:`, its `wait_until` loop out of `main`), 16.5 (header arguments, `@budget` on `run`
  with a figure that passes).
- docs/diagnostics.md: E1001-E1010.
- docs/implementation-plan.md: line 332, the Phase 5 capacity bullet, and Checkpoint F's item 3
  (12).
- jobs-and-scheduler.md: a dated amendment for the 1 ms default (S14). Other historical proposals
  stay as records and aren't rewritten.
- the comments in tests/programs/restart/ex16_4.moon and ex16_5.moon; examples/README.md.

## 16. Commits

| Step | Commit |
|---|---|
| 1 | annotations in the grammar; `@budget` (E1001, E1002); the header fields; `wait`'s `due`; semantics 1 and 12.2, diagnostics.md |
| 2 | the interface's interrupts, `idle`, `switch` and counters, all measured in costs.rs; the TC-trap verifier |
| 3 | the WCET fixes of 4 (own-root requests, `TASKNEXT` steps, `Switch` pieces); `Timing` gains each job's longest run and the `for:` gap a `goto` records |
| 4 | `analysis::load`: activation graphs, gaps, arrivals, E1003-E1006, the `Load:` section and `--json`; MAIN's `wait_until` programs moved into jobs; the watchman yield in yields.rs |
| 5 | responses, the busy period, E1007-E1010 (E1009 replacing 5a's warning), with the yaAGC rupt-lock and watchman probes; the select finding if it's real |
| 6 | the examples made to pass; `expect-timing` in the harness and in the tests that need it; `err_overload` and the other tests; examples/load.moon and README; semantics 12.3-12.4, 16.x, the plan, the amendment |

Each step runs the default suite and the full sweep. The analysis is arithmetic on small graphs,
so it shouldn't show in test time.
