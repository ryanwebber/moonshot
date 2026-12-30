# Proposal: budgets, periods, deadlines, the load check and response times

Status: **draft 1, 30 Dec 2026** (t:5b-budget-period-deadline-load).

Scope: Phase 5, step 5b (docs/implementation-plan.md): `@budget`, a job's `period` and
`deadline`, a program's `load_limit` and `background`; the load check; response-time analysis
with interrupts-off stretches as blocking; the capacity checks. It builds on 5a's WCET
(docs/proposals/timing.md, `analysis::wcet`, `Timing`). The full timing report is 5c; 5b adds
only the lines its checks need. Semantics 12.2-12.4 say what it's for.

## 1. What is declared, and where

The jobs proposal (docs/proposals/jobs-and-scheduler.md 2.2 and 8, approved and built) settled the
spelling: what configures a job, task or program is a header argument, and the one annotation is
`@budget`, a claim about code. Semantics 12.2 and the 16.4/16.5 samples still show the older
annotations (`@period`, `@deadline` on a state, `@load_limit`, `@background`); this step makes them
match the proposal, and nothing keeps the old form.

| Declaration | Where | Type | Default | Means |
|---|---|---|---|---|
| `@budget(t)` | before a `sub` or a `state`, a task's `sub run()` among them | a constant `time`, or `n mct` | none | each segment of the state, the sub's run from entry to return, or the task's run, has WCET ≤ t |
| `period: t` | job header | `time in 1cs .. 1_296_000s` | worked out | the least time between two of the job's wakes or starts, where the compiler can't time them (4.3) |
| `deadline: t` | job header | `time in 1cs .. 1_296_000s` | none | each of the job's activations finishes within t of its wake or start, pre-emption included (6.2) |
| `every: t` | task header (exists) | | one-shot | a periodic task's period, and its deadline (6.1) |
| `load_limit: p` | program header | `int in 1 .. 100` | 100 | the program's load, in percent of the CPU, is ≤ p (5) |
| `background: p` | program header | `int in 0 .. 99` | 0 | load the compiler can't see, in percent: cycle stealing by PIPA, CDU and radar counters, downlink, the DSKY (5) |

```moonshot
task READ_RADAR(every: 10cs) {
    @budget(150mct)
    sub run() { altitude_rate = $lr::velocity_z(); }
}

job ROD_GUIDANCE(priority: 22, on_error: OnError::Restart, deadline: 150ms) { … }
job SERVICER(priority: 20, period: 2s, deadline: 1500ms) { … }   // wakes by wait_until (4.3)

program P66(number: 66, abort: P66_SAFE, load_limit: 85, background: 15) { ROD_GUIDANCE, READ_RADAR }
```

**`@budget`.** The grammar gains annotations: `Annotation* Item`, an annotation `@name(args)`.
`@budget` is the only one, and it takes one constant expression: a `time` (`2ms`, `1cs`) or a count
of MCT (`150mct`; `mct` is already a time unit, semantics 2.2). The bound in MCT is the duration
divided by 1 MCT (12 / 1.024 MHz, exactly 11.71875 µs), rounded down, so the check is never looser
than written. It's an error (E1001) on anything but a `sub` or `state`, twice on one item, with a
value that isn't a positive constant time, or on a state of `<stdlib>`.

- **A state's budget** applies to each of its segments in every job's copy: arrived, dispatched
  and woken (timing 2.5), each with the dispatch it starts with. A sub's applies to each instance.
- **A `run` without `@budget` has no budget.** The jobs proposal gave it a default of 1 ms; that
  default can't stand: the cheapest task run in the tests today is 64 MCT (0.75 ms) and a periodic
  one that commits a request is ~700-1300 MCT, since `TASKNEXT` (250) and the end save's requests
  are in it (examples/tasks.moon: `MARK` 401, `SAMPLE` 952). A default is policy anyway. The load
  check and the task's response time (6.1) bound every run, budget or not.
- `@asm` blocks with loops, which would need a trusted budget (semantics 13), don't exist yet.
  Verbs come in phase 7.

**Header arguments** go through the existing header code (resolve.rs `header`, `hir::Field`), so
an unknown, repeated, mistyped or out-of-range one is its existing error. `hir::Job` gains `period`
and `deadline`, `hir::Program` gains `load_limit` and `background`, each an
`Option<HeaderValue>`.

## 2. The data model

A new pass, `analysis::load`, runs after WCET on each `Compilation` whose WCET succeeded, over
MIR (the state graph), `Roots` (who requests whom) and `Timing` (the costs):

```rust
pub struct Load {
    pub programs: Vec<ProgramLoad>,          // each declared program; or one for "no program"
    pub jobs: IndexVec<JobIdx, JobRate>,     // per root job, in Roots::jobs order
    pub tasks: IndexVec<TaskIdx, TaskRate>,
    pub interrupts: Vec<InterruptLoad>,      // the runtime's, from the interface (3)
    pub blocking: Blocking,                  // the longest inhibited stretch, and where (6)
}
pub struct JobRate {
    pub activations: Vec<Activation>,        // each place an activation starts: start, wakes
    pub utilisation: Ratio,                  // 4.4: the largest cycle ratio, or 0 if it runs once
    pub longest_run: Mct,                    // 6.2: the longest code between two switch points
    pub period: PeriodSource,                // Worked, Declared(span), Once
}
pub struct Activation { pub at: StateInstance, pub work: Mct, pub min_gap: Option<Cs> }
pub struct ProgramLoad {
    pub program: Option<ProgramId>, pub roots: Vec<Root>,
    pub terms: Vec<(LoadTerm, Ratio)>,       // each task, job, interrupt, counters, background
    pub total: Ratio, pub limit: Ratio,
    pub responses: Vec<Response>,            // 6: each periodic task, each job with a deadline
}
pub struct Response { pub of: Root, pub bound: Option<Mct>, pub deadline: Mct, pub terms: Vec<RtaTerm> }
pub struct Ratio { num: u64, den: u64 }      // exact: MCT over MCT, compared without rounding
```

Times are kept in MCT throughout, as exact integers: a centisecond is 853⅓ MCT, so a period in
cs is compared as `cs × 2560 / 3` with the inequality multiplied out, never rounded. Percentages
are rounded only for printing, and a margin is printed rounded towards the failing side.

`Load` goes in `Compilation` beside `Timing`, and the report renders it (7). The checks report
through the `Diagnostics` sink with the codes in section 8.

## 3. The runtime's interrupts and the costs 5b adds

5a declared calls and the `dispatch` path; 5b needs the rest of timing 3.2, which 5a left out
because nothing read it:

```moonshot
extern interrupt T3RUPT {        // the batch: way in, T3DONE, RESUME; + each due entry by kind
    cost: 30mct, per_due: { wake: 14mct, disarmed: 10mct, task: 22mct + 11mct * timers },
}
extern interrupt T4RUPT { cost: 41mct, every: 12cs }        // cut to its clock, every 120 ms
extern interrupt T5RUPT { cost: 37mct }                     // only while a T5 task is set
extern interrupt T6RUPT { cost: 12mct }                     // the stub: never set by the runtime
extern interrupt stub   { cost: 12mct }                     // KEYRUPT1, UPRUPT, MARKRUPT, DOWNRUPT, RADARUPT
extern path idle        { cost: 9mct + 20mct * jobs }       // CHANJOB → DUMMYJOB's RELINT: inhibited
extern counters         { every: 1cs, cost: 4mct }          // TIME1, TIME3, TIME4, TIME5 steal a cycle each
```

(Numbers illustrative; commit 2 measures them.) `every` is the least time between two of the
interrupt; one without `every` comes when something outside the computer says, and its load is
the program's `background`. Each handler's cost includes `RESUME`, and its `exit_to_ownend`
where it drops the job. crates/harness/tests/costs.rs measures each the way it measures calls
(timing 12: worst inputs, equality at the worst case), so an undercount fails there. `inhibited`
costs stay equal to path costs (timing 12 kept them one), which overstates a stretch that releases
inside a routine, never understates it.

Every interrupt handler runs with interrupts held off, so each is blocking time for the others
(6.1).

## 4. Activations and how often they come

### 4.1 Tasks

A periodic task runs on its grid: at most once every `every`, plus at most one run for each `arm`
of it while it's armed (an arm moves the grid: the run at the new time can come sooner than
`every` after the last). A one-shot task runs once for each arm or `schedule_at`. So a task's
rate is `1/every` (periodic) plus its *request rate* (4.3): how often the roots that arm it can.
A task's work per run is its run's WCET plus T3RUPT's `per_due.task`; T3RUPT's own `cost` is
added once per run too, since in the worst case each run is its own batch.

### 4.2 Jobs: the activation graph

A job's code is a graph of its states (in that job's copy). An **activation** is what the job
does from a start or a wake to its next sleep or its end: it can't be pre-empted by other jobs
except where it yields (6.2), and a deadline is counted from its beginning.

The graph, built from MIR per job:
- a node per state instance of the job, with the WCET of its segments from `Timing`: arrived,
  dispatched, woken;
- an edge `S → T` for each `GotoState` in S, weighted with T's arrived segment (its dispatched one
  if it has none). A `goto` into a state with exits goes on, at that state's `exit`, to the arm of
  *that* site when the state exits from its own body (both waits do); otherwise to any of its
  sites' arms, which over-approximates;
- a **sleep** in each wait: the edge out of a wait's entry segment to its woken segment carries the
  wait's **gap**: the least time it can sleep, from the `goto` that entered it (4.3);
- the job's start node, point 1, with its dispatched segment; its ends (`done`, `goto
  $program::…`, aborts, `restart`) have no successor.

**Gaps.** `goto wait(for: d)` saves `now + d` and wakes no sooner, so the gap is d. The `goto`
records the `for:` argument when it lowers; range analysis gives its least value, and that is the
gap when it's at least 1 cs. `wait_until(time: t)`, a `for:` that can be under 1 cs, and a sleep
in `@asm`, have no gap the compiler knows.

### 4.3 Where a period comes from

For each job, every cycle of its activation graph must pass at least one sleep, and every sleep on
a cycle must have a known gap, or `period:`:
- **Worked out.** Every sleep on a cycle has a gap. `period:` is then an error (E1004): there's
  nothing for it to declare, and two answers to one question could disagree.
- **Declared.** Some sleep on a cycle has no gap (`wait_until`, an unbounded `for:`). Each such
  sleep's gap is the declared `period`, which the report lists as trusted: nothing checks it.
  Without one it's an error (E1003), naming the sleep.
- **A cycle with no sleep** is an error (E1005), with the cycle: the job can run forever without
  sleeping, so its load has no bound and every job it outranks may never run. `period:` doesn't
  help: it says how often activations come, not how long one is.
- **No cycle** (it runs to its end): the job runs once each time it's started. Its rate is its
  request rate (below); started only at power-up or by a select or an abort, it runs a bounded
  number of times and adds nothing to the load, only to response times (6.2).

**Request rates.** A job is started (and a task armed) by roots whose code commits the request
at a save. A start of a running job is dropped (semantics 17, 12), so a job's starts add
activations only after it has ended. The start edges join the graph: from each of the job's ends
to its start node, with the gap of the least time between two starts by its requesters:
- a task requester: its `every` (one end save a run), or its own request rate if one-shot;
- a job requester: the least sum of gaps between two of its states that request it, on its own
  activation graph (requests in one activation are one, as one save commits them);
- a requester that runs once, or MAIN at power-up: no edge; the requested root runs a bounded
  number of times;
- a select or an abort starting a program's jobs is a request by the selecting root; the abort
  path is a request by no root (a failure is not a rate), so an abort program's jobs run once.

A requester whose requests have no gap (a request on a sleepless cycle) is that requester's
E1005. A job with `period:` takes it for its start edges too.

### 4.4 A job's utilisation

The job's utilisation is the **largest cycle ratio** of its graph: over the cycles, the sum of the
work on the cycle over the sum of its gaps. In a cycle that passes several waits, the time between
two wakes is at least the gap of the second, so a cycle takes at least the sum of its gaps, and
does at most the sum of its work: the ratio bounds the job's share of the CPU over any long time.
It's computed exactly, by Lawler's binary search over rationals with the Bellman-Ford test for a
positive cycle (the graphs have tens of nodes). A job that runs once has utilisation 0.

Examples: 16.5's `rod_hold` is one cycle, `rod_hold → wait(200ms) → rod_hold.then.elapsed →
rod_hold`, so its utilisation is that work over 200 ms. A job with `A: wait(for: 1s) then B` and
`B: wait(for: 2cs) then A` has one cycle through both, (A + B + 2 waits' work) / 1.02 s, not B's
alone over 2 cs.

## 5. The load check

For each declared program, the roots that can run while it's selected are its own and every root
in no program (MAIN, and what only it starts: they run on through selects, and an abort doesn't end
them). A module with no program is checked as one set, "no program", at the defaults.

```
load(P) =  Σ tasks T of P      (WCET(run T) + T3RUPT.cost + T3RUPT.per_due.task) × rate(T)
         + Σ jobs J of P       utilisation(J)
         + Σ interrupts I with every    cost(I) / every(I)
         + counters.cost / counters.every
         + background(P) / 100
```

It must be ≤ `load_limit(P) / 100`, or E1006 says by how much, and what the terms are:

```
error[E1006]: program P66's load is 103.4% of the CPU, over its load_limit of 85% by 18.4%
  = READ_RADAR: 1133 mct every 10 cs, 13.3%
  = ROD_GUIDANCE: 3021 mct a cycle of 200 ms, 17.7% (rod_hold → wait → rod_hold.then.elapsed)
  = interrupts and counters: 0.9%
  = background: 15% (declared)
  …
```

The undeclared background is 0, so Checkpoint F's overload program is one whose declared work
fits and whose undeclared background would not: the check can't see what isn't declared, and the
test shows that declaring it is what fails the build (8).

## 6. Response times

### 6.1 Interrupts and tasks

Nothing pre-empts code that runs with interrupts inhibited, so the **blocking** time `B` is the
longest of:
- every inhibited stretch in job code (`Timing.stretches`, including the dispatch after a leave);
- the runtime's: `dispatch`, `idle`, every interrupt handler, and a T3RUPT batch (below);
- not the restart or an abort's run (exceptional; listed, as in 5a).

A stretch with no bound (`Stretch.wcet` None: it reaches the exit or a restart) is not blocking:
nothing after it is the program's.

**An interrupt's latency** is `B` (less its own handler if that's the longest): the report shows
it. A latency or stretch over the rupt lock, 140 ms, restarts the computer, so it's an error now
(E1009), not 5a's warning.

**A task's response time.** Tasks run back to back in T3RUPT, by due time, not by priority, so
every other interrupt-level item can come before it:

```
R(T) = B + C(T) + Σ_{K ≠ T} ⌈R(T) / gap(K)⌉ × C(K) + background × R(T)
```

over the other tasks K (their rates from 4.1) and the interrupts with `every`, `C` being the work
per run of 4.1, solved by the usual iteration from `R = B + C(T)`. A periodic task's deadline is
its `every`: a run that isn't over by the next one makes `TASKNEXT` skip it. `R(T) > every` is
E1008, with the terms. A one-shot task has no deadline. Iteration that passes the deadline stops
there; one whose other-task load is ≥ 100% has no bound (E1008 says so).

`B` counts the T3RUPT batch itself for the other interrupts, but not for a task in it: the
batch is the tasks, counted in the sum.

### 6.2 Jobs with a deadline

Jobs switch only where one yields, sleeps or ends (`CHANG1`, `SLEEPJOB`, `ENDOFJOB`, a leave):
the scheduler is cooperative at job level, with yields placed by the compiler. So a woken job
waits for the running lower job to reach its next switch point: that is its job-level blocking.
5b adds one measure to `Timing`: per job, its **longest run**, the longest path between two
switch points (a segment's start or a yield's return, to a yield's call, a sleep or a leave),
found like a segment with yields as ends.

For job J with `deadline: D`, for each of its activations a (its start and each wake) with work
`C(a)` (the longest path from a to the next sleep or end, through yields):

```
R(a) = max_{L ≤ prio J, L ≠ J} longest_run(L)
     + C(a)
     + Σ_{H > prio J, or = and H ≠ J} ⌈R(a) / gap(H)⌉ × C_max(H)        (H with a rate)
     + Σ_{H > prio J, runs once} total(H)                                   (its whole run, once)
     + Σ_{K interrupt-level} ⌈R(a) / gap(K)⌉ × C(K)
     + B_int + background × R(a)
```

where `gap(H)` is H's least gap and `C_max(H)` its largest activation (sound: two activations of H
are at least its least gap apart), `total(H)` a run-once job's longest path from start to end, and
`B_int` the longest inhibited stretch, which holds off the interrupts that would wake J.
`max R(a) > D` is E1007, naming the activation, by how much, and the terms. Equal priorities count
as higher: the scheduler's order between them is the table's, which the program doesn't control.

### 6.3 What the analysis assumes about the scheduler

The compiler provides facilities, not policies, and the runtime owns scheduling. But a response
time is a fact about one scheduler, so the analysis models this runtime's: fixed priorities,
switches only at yields, sleeps and ends, a T3RUPT batch by due time, and a dispatch that costs
what the interface says. Its costs come from the interface; its shape is the AGC runtime's, and is
written down in this section and in semantics 12.3. That's where the AGC bends the principle: a
different scheduler would need a different analysis, as it would need a different `CHANJOB`. The
compiler checks only what's declared (`every`, `deadline`, `load_limit`, `background`, `@budget`)
and what makes those checks mean something (a bounded activation, a known period).

## 7. The report

`moonshot report` gains a `Load:` section after `Timing`, per checked program:

```
Load (worst case, of the CPU):
  P66: 71.2% of 85%, 13.8% to spare
    READ_RADAR          1133 mct every 10 cs                  13.3%
    ROD_GUIDANCE        3021 mct a cycle of 200 ms            17.7%
    interrupts          T4RUPT 41 every 12 cs · counters       0.9%
    background          declared                              15.0%
    responses: READ_RADAR 18.4 ms of 100 ms · ROD_GUIDANCE 63.0 ms of 150 ms
    blocking 44.9 ms (in $program::select's save), interrupt latency 44.9 ms
  trusted: SERVICER's period 2 s (wait_until)
```

5c extends it (per-segment margins, tight pieces).

## 8. Diagnostics, and the tests that prove each check

| Code | Rule | Must fail | Must pass |
|---|---|---|---|
| E1001 | `@budget` is on a sub or state, once, with a positive constant time | `err_budget_place` (on a job, twice, `@budget(x)` of a var, `0mct`, an unknown annotation) | `budget_fits` |
| E1002 | each segment, run or sub fits its `@budget` | `err_budget`: a task's run 38 mct over, "WCET 188 mct (2.20 ms), over its budget of 150 mct by 38 mct" | `budget_fits` |
| E1003 | a sleep on a job's cycle with no known gap needs the job's `period` | `err_period_needed` (`wait_until` in a loop) | 16.4 (`restart/ex16_4`) with `period: …` |
| E1004 | `period:` on a job whose sleeps are all timed | `err_period_unneeded` | |
| E1005 | every cycle of a job's states passes a sleep | `err_never_sleeps` (`a → b → a`, and a requester whose arms come with no gap) | every job test |
| E1006 | each program's load ≤ its `load_limit` | `err_overload`: Checkpoint F's, below | `load_fits`, examples/load.moon |
| E1007 | a job's response time ≤ its `deadline` | `err_deadline`, by a lower job's long run | `deadline_met` |
| E1008 | a periodic task's response time ≤ its `every` | `err_task_overrun` (blocked by a long save) | `task_grid` and the task tests at their rates (9) |
| E1009 | no inhibited stretch, handler or batch passes the rupt lock | `err_rupt_lock` (a save of many requests) | |

Each `err_` program's `expect-error` lines carry the numbers ("by 38 mct", "by 18.4%"), so a
change to the analysis that moves a bound shows in the test. Every number in the expected messages
is hand-checked from `moonshot report` and the `--dump=lir` counts 5a already tests.

**Checkpoint F's overload program**, `err_overload.moon`: two jobs and a periodic task whose work,
which the compiler can see, comes to about 80%, under `load_limit: 90`, and `background: 15`
declared, the radar's counters it can't see: "program P's load is 95.x%, over its load_limit of
90% by 5.x%". The test's header says the same program with the background left undeclared
compiles: what's undeclared is invisible, which is why it must be declared.

**The analysis's own tests**, unit tests in `analysis/load/tests.rs`:
- the cycle ratio against a hand-made graph with three cycles, and a self-loop with no sleep;
- the request gaps: a task requester, a job requester with two request states, a run-once one;
- RTA: a textbook three-task set with known response times, and one whose iteration diverges;
- `Ratio` arithmetic at the cs/MCT conversion (853⅓) with no rounding.

**What is trusted**: the declared `period`s and `background`, and the interface's interrupt costs
and `every`s (measured by costs.rs, as the calls are). The report lists them.

**What isn't measured.** 5a checks every piece and segment on yaAGC; 5b's results are arithmetic
on those bounds, so they're as sound as WCET. A run-time check of response times (wake to sleep,
measured) would need the wake's time in the mark log; it's not in 5b, and 5c may add it.

## 9. What changes in the tests

The checks are sound, so they're pessimistic: WCET is worst-case, and the test programs run their
tasks every 1-4 cs and their waits for 1-2 cs to keep the sweep short (kb: restart programs). At
those rates the static numbers don't fit: `select_once`'s `TOCK` (every 1 cs) has a run of
1238 mct, 14.5 ms, and `task_interleave`'s `TICK` (every 1 cs) 694 mct with 11 ms of blocking. The
runs pass on yaAGC because the worst case doesn't happen there, not because the analysis is wrong.

**Proposal:** such a test says so in its header, `// timing: report (why)`, and the harness builds
it with `Options::timing_checks = false`: E1005-E1009 become notes in the report, and the run
still checks measured ≤ static for every piece, as now. E1001-E1004 (declarations) stay errors
everywhere. `moonshot build --timing=report` is the same switch, for exploration. Commit 6 lists
each test that takes it; I expect the task and polling tests (about 15-25), and no example.

The alternative, checking only what a program declares (no load check without an explicit
`load_limit`, no task check without a `deadline`), would leave the language's default unchecked,
against the jobs proposal's `load_limit: 100` default; I recommend against it.

## 10. Capacity

The runtime's tables are fixed per root, so most of Luminary's capacity checks are true by
construction, and 5b adds no check for them; it writes down why, in semantics 12.4:

| Luminary's | Here | Check |
|---|---|---|
| restart groups and phases | a resume table per job, one point a restart point | at most 511 a job (E0817) |
| core sets (7 for jobs) | a row and a slot per job, whether running or not | none: a start never finds none free. A program change ends jobs in its save before it starts others, and the rows are the jobs', so ending ones take nothing from starting ones |
| VAC areas (5) | none until the interpreter | phase 6: FINDVAC per job that needs one, and the push-down depth |
| Waitlist slots (9) | a timer entry per task and one wake entry per job | none: an arm finds its own entry |
| erasable, fixed memory, fixed-fixed tables | | E0818, E0819 |

So the capacity check that matters, 1201 and 1202's, is the load and response-time check above.

## 11. Commits

| Step | Commit |
|---|---|
| 1 | annotations in the grammar; `@budget` (E1001, E1002); the header fields `period`, `deadline`, `load_limit`, `background`; semantics 12.2, 16.4, 16.5 and diagnostics.md follow |
| 2 | the interface's interrupts, `idle` and counters, measured in costs.rs |
| 3 | `Timing` gains each job's longest run (6.2), and the gap a `goto` into a wait records |
| 4 | `analysis::load`: activation graphs, gaps and request rates, E1003-E1005, the load check E1006, the `Load:` report section |
| 5 | response times, E1007-E1009 (E1009 replacing 5a's rupt-lock warning) |
| 6 | `// timing: report` in the tests that need it; `err_overload` and the other tests; examples/load.moon and README; semantics 12.3-12.4 |

Each is measured against the default run and the full sweep; the analysis is arithmetic on small
graphs, so it shouldn't show.

## 12. Questions for review

1. The header opt-out for stress tests (9), or the alternative.
2. A cycle with no sleep (E1005) is an error even for the lowest-priority job, which would only
   starve nobody. I'd keep it: a job that never sleeps also never lets the idle loop run, and
   phase 7's DSKY job sits under 25.
3. `period:` on a job whose waits are all timed (E1004) as an error rather than a lower bound that
   overrides: one answer to one question.
