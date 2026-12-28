# Proposal: jobs, tasks and programs as built-in types, on a scheduler of our own

Status: **proposal, for Ryan's review.** Nothing here is built. It settles semantics 8 (jobs, tasks,
shared data) and 9 (programs, nouns, verbs, crew dialogue), which are marked unsettled, before
phase 4 starts. It replaces docs/proposals/programs-and-jobs.md, which assumed Luminary's
Executive, Waitlist and restart groups would stay. It builds on restart-model.md (a state is its
parameters) and state-exits.md (exits, arms, waits as states).

**Headline: `Job`, `Task` and `Program` are built-in types, like `Option`; what they do is
library code.** A program declares its jobs, tasks and programs as constants of the three types
and drives them with ordinary `<stdlib>` calls:

```moonshot
const ROD: Job = Job { entry: rod_start, priority: 22, on_error: OnError::Restart };
const RADAR: Task = Task { run: read_radar, every: 100ms };
const P66: Program = Program { number: 66, jobs: [SERVICER, ROD], tasks: [RADAR], safe: engine_safe };

$job::start(job: ROD);
goto $program::select(program: P66);
```

The compiler knows each type's shape and what it means for contexts: a `Job` is a root that can
suspend (states, `goto`, waits, resumed after a restart), a `Task` is a root that runs to completion
in an interrupt, and a `Program` is a set of roots that run only while it's selected. From that it
allocates memory per root, emits resume tables, and checks the contexts against each other. It
doesn't know what starting, stopping, a program change, dispatch, timers or a restart do: those are
`<stdlib>` and runtime/ code, on nine small `$core::` intrinsics that act inside a save (section 3).
No annotations: `@context`, `@mode`, `@in_save`, annotated parameter types and effect-typed
references are gone. The scheduler is our own and static (section 4): every job has a slot, a job
is its resume word, timers are a sorted list of static entries, and a restart resumes each job
where its word says. For the descent sample, erasable for scheduling falls from 381 words to about
190.

**Two grammars, one compiler.** Option 4 (a job block contains its states, a task block is its
code) writes the same thing as blocks, and its blocks desugar to exactly these constants, so the
model, the checks, the intrinsics and the scheduler are the same whichever is chosen:

```moonshot
job ROD (priority: 22, on_error: OnError::Restart) {
    state start () { … }
    state hold (commanded: Cmd, clicks_seen: int) { … }
}

task RADAR (every: 100ms) {
    altitude_rate = $lr::velocity_z();
}
```

Section 1.7 has the samples written as blocks, 2.6 the desugaring and the five places the two
differ. **Recommendation: option 4's blocks over option 2's model**, with `start` and `select`
staying library calls (question 1). The decisions for Ryan are in section 12.

## 1. The surface, in samples

Every sample follows today's rules and house style. Subs a sample uses but doesn't define, such as
`braking_thrust`, are program code not shown; `$lm::`, `$dps::`, `$lr::` are illustrative runtime
bindings.

### 1.1 Descent: P63 and P66, a noun, a task, three jobs

```moonshot
type Rate = sp<B9, m/s>;
type Cmd = Rate in -10.0m/s .. 1.0m/s;
type Altitude = dp<B24, m> in 0.0m .. 30_000.0m;

const CLICK: sp<B0, m/s> = ~0.3048m/s;     // 1 ft/s a ROD click

var altitude_rate: Option<Rate> = None;    // written by read_radar (RADAR, interrupt)
var altitude: Altitude = 15_000.0m;        // written by the servicer
var rod_cmd: Cmd = -1.0m/s;                // written by rod_hold; N60 shows it

const SERVICER: Job = Job { entry: servicer_start, priority: 20, on_error: OnError::Restart };
const BRAKING: Job = Job { entry: braking_start, priority: 21 };     // on_error: Abort, the default
const ROD: Job = Job { entry: rod_start, priority: 22, on_error: OnError::Restart };

const RADAR: Task = Task { run: read_radar, every: 100ms, budget: 150mct };

const P63: Program = Program { number: 63, jobs: [SERVICER, BRAKING], safe: engine_safe };
const P66: Program = Program {
    number: 66,
    jobs: [SERVICER, ROD],                 // the servicer runs on undisturbed
    tasks: [RADAR],
    safe: engine_safe,
    load_limit: 85,
};

state servicer_start () {
    goto servicer(due: $clock::now() + 2s);
}

state servicer (due: time) {
    altitude = integrate_step(alt: altitude);
    goto wait_until(time: due) then goto servicer(due: due + 2s);
}

state braking_start () {
    goto braking(clicks_seen: $lm::rod_clicks(), due: $clock::now() + 2s);
}

state braking (clicks_seen: int, due: time) {
    if $lm::att_hold() and $lm::rod_clicks() != clicks_seen {
        goto $program::select(program: P66);   // Luminary's P64 to P66, at a guidance pass
    }
    $dps::set_thrust(value: braking_thrust(alt: altitude));
    goto wait_until(time: due) then goto braking(due: due + 2s, ..);
}

state rod_start () {
    $dsky::show(verb: 16, noun: N60);
    goto rod_hold(commanded: -1.0m/s, clicks_seen: $lm::rod_clicks());
}

state rod_hold (commanded: Cmd, clicks_seen: int) {
    let clicks = $lm::rod_clicks();
    let cmd: Cmd = saturate(commanded + CLICK * wrap(clicks - clicks_seen));
    rod_cmd = cmd;
    $dps::set_thrust(value: rod_thrust(cmd: cmd, measured: altitude_rate));
    goto wait(for: 200ms) then goto rod_hold(commanded: cmd, clicks_seen: clicks);
}

sub read_radar() {
    altitude_rate = $lr::velocity_z();
}

sub engine_safe() {
    $dps::set_thrust(value: 4_500.0N);
}

const N60: Noun = Noun { number: 60, show: n60 };     // no `load`: the crew can't key it

sub n60() -> Readout {
    return Readout {
        r1: Some(tenths_fps(rate: rod_cmd)),
        r2: match altitude_rate {
            Some(r) => Some(tenths_fps(rate: r)),
            None => None,                  // blank when there's no data
        },
        r3: Some(feet(alt: altitude)),     // 0..30 km is 0..98,425 ft: proven to fit
    };
}

const FLIGHT: Computer = Computer { programs: [P63, P66], nouns: [N60], start: P63 };

state main () {
    goto $program::fly(computer: FLIGHT);
}
```

What the compiler finds:
- **Roots**: `MAIN` (`<stdlib>`'s job for `main`), `SERVICER`, `BRAKING`, `ROD`, `RADAR`, and
  `<stdlib>`'s `KEYS`, `MONITOR` and `ABORT`. `n60` runs in `KEYS` and `MONITOR`, because their code
  calls it through `noun.show` (2.3), so it gets a copy in each.
- **Overlay**: `BRAKING` and `ROD` share no program, so they share a slot and frames.
- **One writer per program**: the throttle by `BRAKING` in P63 and `ROD` in P66; `altitude` by
  `SERVICER`, `rod_cmd` by `ROD`, `altitude_rate` by `RADAR`.
- **Resume tables**: `SERVICER`'s entry, `servicer`, its copy of `wait_until` and the arm: four
  points. `ROD`'s likewise; `BRAKING`'s adds its copy of `select`.
- **Fields**: `engine_safe` is repeatable and bounded (2.2); `read_radar` fits 150 MCT and does
  only what interrupt code may (2.4); P66's T3 load is within 85%.

At `braking`'s `select`, one save ends `BRAKING`, starts `ROD`, leaves `SERVICER` alone and arms
`RADAR` (3.4). A restart before it stays in P63; one after is in P66 with `ROD` at its entry.

### 1.2 A noun the crew loads, and an extended verb

```moonshot
type Lat = sp<B0, deg> in -90.0deg .. 90.0deg;   // hypothetical: B0 in half-revolutions

var site_lat: Lat = 0.0deg;     // written by the key job: V25 N89
var r2_enabled: bool = true;    // written by the key job: V58

const N89: Noun = Noun { number: 89, show: n89, load: n89_load };
const V58: Verb = Verb { number: 58, run: toggle_r2 };

sub n89() -> Readout {
    return Readout { r1: Some(hundredths(angle: site_lat)), r2: None, r3: None };
}

// The crew's entry, in hundredths of a degree. `false` lights OPR ERR and stores nothing.
sub n89_load(keyed: Keyed) -> bool {
    match keyed.r1 {
        Some(d) => {
            if d < -9_000 or d > 9_000 {
                return false;
            }
            site_lat = degrees(hundredths: d);
            return true;
        }
        None => {
            return false;
        }
    }
}

sub toggle_r2() {
    r2_enabled = not r2_enabled;
}
```

Both go in the `Computer`: `nouns: [N60, N89], verbs: [V58]`. The key job calls `n89_load` and
`toggle_r2`, so it's their one writer, and their writes are saved with its next `goto` (4.5).

### 1.3 A one-shot scheduled task

```moonshot
// expect: tests pass
//
// A Task with no `every` runs when it's scheduled, once. The restart sweep runs this with a GOJAM
// at every cycle: stamp must run exactly once, on time.

var fired_at: Option<time> = None;     // written by stamp (interrupt)

sub stamp() {
    fired_at = Some($clock::now());
}

const STAMP: Task = Task { run: stamp };

state main () {
    let due = $clock::now() + 50cs;
    $task::schedule_at(task: STAMP, time: due);    // in the save of the goto below
    goto wait(for: 1s) then goto check(due: due);
}

state check (due: time) {
    match fired_at {
        Some(t) => {
            if t >= due and t <= due + 2cs {
                goto $tests::pass;
            }
            goto $tests::fail(code: 1);
        }
        None => {
            goto $tests::fail(code: 2);
        }
    }
}
```

A restart before `main`'s save runs it again, and the schedule with it; one after keeps STAMP's
entry armed. A restart in `stamp` runs it again, since its entry is disarmed in its own end save.

### 1.4 A test: two jobs and a periodic task

```moonshot
// expect: tests pass
//
// The restart sweep runs this with a GOJAM at every cycle: no tick may be lost or repeated, and
// CHECKER must be started once, whatever the restart hits.

var ticks: int in 0 .. 100 = 0;    // written by tick (interrupt)
var seen: int in 0 .. 100 = 0;     // written by the counter job

sub tick() {
    ticks = saturate(ticks + 1);
}

const TICK: Task = Task { run: tick, every: 10cs };
const COUNTER: Job = Job { entry: count_start, priority: 10 };
const CHECKER: Job = Job { entry: check, priority: 5 };

const TEST: Program = Program { number: 1, jobs: [COUNTER], tasks: [TICK] };

state main () {
    goto $program::select(program: TEST);
}

state count_start () {
    $job::start(job: CHECKER);         // in the save of the goto below
    goto count;
}

state count () {
    seen = ticks;                      // a one-word read: never torn
    goto wait(for: 5cs) then goto count;
}

state check () {
    goto wait(for: 2s) then {
        elapsed => {
            if ticks >= 19 and ticks <= 21 and seen <= ticks {
                goto $tests::pass;
            }
            goto $tests::fail(code: 1);
        },
    }
}
```

`TEST` has the default `safe`, which does nothing; it commands no outputs, so that's allowed. A
restart inside `count_start`'s save redoes it, and the start finds CHECKER's word already 1 and
leaves it (3.3). `CHECKER` is in no program, so it's treated as concurrent with everything.

### 1.5 Crew dialogue

```moonshot
// <stdlib>/dsky.moon
state confirm (verb: VerbNumber, noun: Noun) exits {
    proceed,
    terminate,
} {
    match $dsky::flash(verb: verb, noun: noun) {   // repeatable: requests the flash, the key so far
        Some(Key::Proceed) => {
            exit proceed;
        }
        Some(Key::Terminate) => {
            exit terminate;
        }
        _ => {
            goto wait(for: 20cs) then goto confirm(..);
        }
    }
}

// In a program: V99 N62, "go for engine ignition?"
state ask_ignition () {
    goto $dsky::confirm(verb: 99, noun: N62) then {
        proceed => {
            goto ignite;
        },
        terminate => {
            goto $program::select(program: P00);
        },
    }
}
```

A restart re-runs `confirm` and the request flashes again, as in Luminary. It polls every 200 ms;
phase 7 can wake it on the key instead (4.3), with the same signature.

### 1.6 The `<stdlib>` side

This is all of the scheduler's Moonshot code, apart from the DSKY's (4.5). Each `$core::` call acts
in the caller's next save (section 3).

```moonshot
// <stdlib>/job.moon

const MAIN: Job = Job { entry: main, priority: 20 };     // a fresh start starts it

// Start `job` at its entry. A running job goes on undisturbed.
sub start(job: Job) {
    $core::start(job: job);
}

// End `job`: paused, it never runs again; asleep, it never wakes.
sub stop(job: Job) {
    $core::stop(job: job);
}

// Start `job` again from its entry, running or not.
sub restart(job: Job) {
    $core::stop(job: job);
    $core::start(job: job);
}

sub running(job: Job) -> bool {
    return $core::running(job: job);
}
```

```moonshot
// <stdlib>/task.moon

// Run `task` once at `time`. Scheduling it again before it runs moves it: the last one wins.
sub schedule_at(task: Task, time: time) {
    $core::disarm(task: task);
    $core::arm(task: task, at: time);
}

sub schedule(task: Task, after: time) {
    schedule_at(task: task, time: $clock::now() + after);
}

sub cancel(task: Task) {
    $core::disarm(task: task);
}
```

```moonshot
// <stdlib>/program.moon

const P00: Program = Program { number: 0 };
const ABORT: Job = Job { entry: aborting, priority: 31, on_error: OnError::Restart };

// Change program. `$core::select` ends what `program` doesn't list; this starts the rest. A job
// or task in both goes on. The caller's own job ends, and starts again from its entry if
// `program` lists it.
state select (program: Program) {
    $core::select(program: program);
    for job in program.jobs {
        $core::start(job: job);
    }
    let now = $clock::now();
    for task in program.tasks {
        $core::arm(task: task, at: now);           // an armed task stays on its grid
    }
    done;
}

// `goto abort(alarm: c)`: record it, end every job, and let ABORT make the outputs safe.
state abort (alarm: int) {
    end_all(code: alarm);
    done;
}

// Also what a task's failed check does under OnError::Abort, and the restart path's escalation.
sub end_all(code: int) {
    $alarm::record(code: code);                    // FAILREG and PROG, in the save
    for job in $core::jobs() {
        $core::stop(job: job);
    }
    $core::start(job: ABORT);
}

state aborting () {
    $core::selected().safe();                      // repeatable: a restart in it runs it again
    goto select(program: P00);
}

state fly (computer: Computer) {
    $dsky::attach(computer: computer);
    goto select(program: computer.start);
}
```

That's plain code: subs, states, loops over constant tables. A different library can write
different code on the same intrinsics (2.5).

### 1.7 The same, written as blocks (option 4)

The descent, from 1.1. The types, the shared data, `engine_safe`, `N60`, `n60`, `FLIGHT` and
`main` are as there; only the jobs, the task and the programs change.

```moonshot
job SERVICER (priority: 20, on_error: OnError::Restart) {
    state start () {
        goto cycle(due: $clock::now() + 2s);
    }

    state cycle (due: time) {
        altitude = integrate_step(alt: altitude);
        goto wait_until(time: due) then goto cycle(due: due + 2s);
    }
}

job BRAKING (priority: 21) {
    state start () {
        goto guide(clicks_seen: $lm::rod_clicks(), due: $clock::now() + 2s);
    }

    state guide (clicks_seen: int, due: time) {
        if $lm::att_hold() and $lm::rod_clicks() != clicks_seen {
            goto $program::select(program: P66);
        }
        $dps::set_thrust(value: braking_thrust(alt: altitude));
        goto wait_until(time: due) then goto guide(due: due + 2s, ..);
    }
}

job ROD (priority: 22, on_error: OnError::Restart) {
    state start () {
        $dsky::show(verb: 16, noun: N60);
        goto hold(commanded: -1.0m/s, clicks_seen: $lm::rod_clicks());
    }

    state hold (commanded: Cmd, clicks_seen: int) {
        let clicks = $lm::rod_clicks();
        let cmd: Cmd = saturate(commanded + CLICK * wrap(clicks - clicks_seen));
        rod_cmd = cmd;
        $dps::set_thrust(value: rod_thrust(cmd: cmd, measured: altitude_rate));
        goto wait(for: 200ms) then goto hold(commanded: cmd, clicks_seen: clicks);
    }
}

task RADAR (every: 100ms, budget: 150mct) {
    altitude_rate = $lr::velocity_z();
}

program P63 (number: 63, safe: engine_safe) { SERVICER, BRAKING }

program P66 (number: 66, safe: engine_safe, load_limit: 85) { SERVICER, ROD, RADAR }
```

The two-job test, from 1.4:

```moonshot
var ticks: int in 0 .. 100 = 0;    // written by TICK (interrupt)
var seen: int in 0 .. 100 = 0;     // written by COUNTER

task TICK (every: 10cs) {
    ticks = saturate(ticks + 1);
}

job COUNTER (priority: 10) {
    state start () {
        $job::start(job: CHECKER);
        goto count;
    }

    state count () {
        seen = ticks;
        goto wait(for: 5cs) then goto count;
    }
}

job CHECKER (priority: 5) {
    state start () {
        goto wait(for: 2s) then {
            elapsed => {
                if ticks >= 19 and ticks <= 21 and seen <= ticks {
                    goto $tests::pass;
                }
                goto $tests::fail(code: 1);
            },
        }
    }
}

program TEST (number: 1) { COUNTER, TICK }

state main () {
    goto $program::select(program: TEST);
}
```

Side by side, what each writes for one job and one task:

| | Option 2: constants | Option 4: blocks |
|---|---|---|
| A job | `const ROD: Job = Job { entry: rod_start, priority: 22 };` and its states at module level | `job ROD (priority: 22) { state start () {…} … }` |
| Its entry | Named in `entry:` | The block's state called `start` |
| Which job a state is in | Found from the call graph | Written: the block it's in (shared states still found) |
| A task | `const RADAR: Task = Task { run: read_radar, every: 100ms };` and `sub read_radar` | `task RADAR (every: 100ms) { … }`, the body its code |
| A program | `const P66: Program = Program { number: 66, jobs: [...], … };` | `program P66 (number: 66, …) { SERVICER, ROD, RADAR }`: its roots, jobs and tasks together |
| Starting, selecting | `$job::start(job: ROD)`, `goto $program::select(program: P66)` | The same |
| `wait`, `confirm`, `select` | Module-level states, copied per job | The same: a block's states `goto` them |

## 2. The built-in types


### 2.1 What the language gains

- **Constant records and tables.** `[T]` is a table: a constant list in fixed memory, its length
  known at build. `for x in table { … }` walks one.
- **References to subs and states.** A sub's or state's name as a value is a reference: one word,
  its CADR. Its type says only its signature, `sub() -> Readout` or `state()`: **no effects in
  types**. A record holding a reference or a table can only be a constant, and a value of such a
  record type (a `Noun`, a `Job`) is a one-word reference to one of its constants.
- **Calls through references.** `noun.show()` calls whichever sub the constant holds. The compiler
  knows the finite set of subs stored in that field across the program's constants, and the
  analyses take their union: the cost is the worst, the effect is `once` if any is (so the call
  then takes `commit`), and the call is in the caller's context.
- **Field defaults.** `type Noun = { …, load: sub(keyed: Keyed) -> bool = $dsky::no_load }`. A
  default is a constant; a field with one may be left out of a record literal. The built-ins use
  them, and so may any record.
- **Module-level `var`** for shared data, in place of `shared`.
- **Three built-in types**, `Job`, `Task` and `Program`, with their field types `Priority`,
  `Period`, `Timer` and `OnError`. They're in scope everywhere, as `Option` is. No keyword is added;
  `job`, `task`, `program`, `noun`, `verb`, `start` and `shared` leave semantics 1.1.

### 2.2 The fields, and who reads each

| Type | Field | Type | Default | Read by | For |
|---|---|---|---|---|---|
| `Job` | `entry` | `state()`, no parameters | — | compiler | The root: what the job reaches; its restart point 1 |
| | `priority` | `Priority` | — | compiler, runtime | Yield placement and the load check; dispatch order |
| | `on_error` | `OnError` | `Abort` | runtime | A failed check in its code (semantics 10.2) |
| `Task` | `run` | `sub()` | — | compiler | The root: what the task reaches, checked as interrupt code |
| | `every` | `Period` | none: one-shot | compiler, runtime | The load check; the next due time after a run |
| | `budget` | `time` | `1ms` | compiler | `run`'s worst case must fit; the load check |
| | `timer` | `Timer` | `T3` | compiler, runtime | Which interrupt runs it; T3's tasks run back to back |
| | `on_error` | `OnError` | `Abort` | runtime | A failed check in its code |
| `Program` | `number` | `ProgramNumber` | — | library | The PROG display, V37 |
| | `jobs`, `tasks` | `[Job]`, `[Task]` | `[]` | compiler, library | Overlay and one writer; what `select` starts |
| | `safe` | `sub()` | `$program::no_outputs` | compiler, library | Checked (below); called by `aborting` |
| | `load_limit` | `int in 1 .. 100` | `100` | compiler | The load check's ceiling, in percent |

| Type | Definition | Why |
|---|---|---|
| `Priority` | `int in 1 .. 31` | Relative. Pinball's jobs are 30, so a job above 29 outranks the DSKY |
| `Period` | `time in 1cs .. 1_296_000s` | T3's resolution; 15 days is half the clock's wrap, so due times compare |
| `Timer` | `T3`, `T5` | The timer list, or T5RUPT of its own (the DAP) |
| `OnError` | `Restart`, `Abort`, `Continue` | Semantics 10.2 |

- **Moonshot code reads only the fields marked library.** The others live in the compiler's
  tables, laid out as it likes, which is how `every` can be absent: a one-shot task has period 0
  in the task table, and no code asks.
- **A built-in constant is checked where it's written**, since every reference is a constant:
  - `entry` is a state with no parameters; two `Job`s naming one entry are an error. A job is a
    singleton.
  - `run` is a sub with no parameters and no return; its code obeys 2.4 and fits `budget`.
  - `safe` is repeatable (no `commit` anywhere it reaches), bounded, and uses no interpreter. A
    program whose roots command an output and whose `safe` is the default is an error (10.2).
  - A program's `tasks` all have `every`. A task's `every` on `T5` is at most 16383 cs, and a
    program lists at most one `T5` task.
- **`on_error` gets a default**, `Abort`, where semantics 10.2 says it's required on every job
  and program. Ryan's own sample leaves it off `Program`, which no longer has one: a task carries
  its own, and verbs and loads run in the key job (question 7). `MAIN`'s is the `--on-error`
  option, as today.

### 2.3 Roots, and how the compiler knows each context

- **A root is a reachable `Job` or `Task` constant.** Its `entry` or `run` is where its code starts.
  The roots are found from `main`'s job and every constant named by reachable code or by a
  reachable constant (a `Computer` lists programs, a program lists jobs and tasks).
- **Everything else is in the context of whoever calls it**, found by the call graph from the
  roots, including calls through references. A sub reached from two roots gets a copy per root,
  as a state reached from two jobs does (`wait`, `select`).
- So **there's no hand-off form**. A one-shot task is a `Task` constant, which `$task::schedule`
  takes. A noun's `show` runs in pinball's key job because the key job's code is `<stdlib>`
  Moonshot that calls `noun.show()` (4.5); nothing marks it.
- `$core::current()` is a build-time constant in each copy: the job it was copied for.

### 2.4 What the compiler checks with the contexts

These are semantics 8's checks, now applied per root:
- **Interrupt code** (what a `Task` reaches) has no `goto`, `wait`, `done`, `commit` or
  interpretive maths, and fits its `budget`. It may call the `$core::` request intrinsics: a task's
  end is a save (4.3).
- **One writer per datum and output, per program**: roots in no program count in every one, and
  the key job does too. Code reached through a program's `safe` is the one exception for outputs.
- **Untorn reads**: interrupt-level data read from a job is read under `INHINT` when it's more than
  one word.
- **Overlay**: two roots with no program in common share slots and frames, if each is in some
  program; a root in none overlays nothing.
- **Yield points and the load check**: `priority`, `every`, `budget` and `timer` feed semantics
  12's analysis, and the compiler places `CCS NEWJOB / TC CHANG1` so no stretch exceeds 0.64 s.
- **The once rule and range analysis** apply per root, unchanged.

### 2.5 Where the AGC bends "facilities, not policies"

Rust's compiler knows `Future` and `Send` and no executor. These three types know more than that:
a job's priority, a task's period and timer, and that one program is selected at a time are
scheduling ideas, and they're in the compiler. That's the bend, and it's deliberate: with no heap,
the compiler must lay out every context's memory before the program runs, and the load check, yield
placement and overlay need exactly those facts. A library that wanted a different shape (say, jobs
with several instances) would need the compiler to change. What it can still choose:

| Choice | `<stdlib>`'s | What another library could write on the same intrinsics |
|---|---|---|
| Starting a running job | It goes on (`$core::start` alone) | Restart it (`stop` then `start`), or an alarm (`running` first) |
| Order | Priority, at yield points | Round robin among equals; but the load check assumes priority |
| Timers | A sorted list on T3 | A scan of the entries every T3RUPT |
| After a restart | Every job resumes at its word | Only `Restart` jobs resume; or every restart is a fresh start |
| Program change | Starts the new program's jobs; the caller ends | Starts only some; keeps the caller; a `confirm` first |
| Abort | `ABORT` runs `safe`, then P00 | Restart instead; a different safe sequence |
| The DSKY | Pinball, adapted (4.5) | Anything that reads `Noun` and `Verb`, or no DSKY at all |

What a library can't choose is what the compiler guarantees: static slots and frames, the save
protocol and once rule, that a program's unlisted roots don't run while it's selected, yield
placement, what interrupt code may do, and the checks. A library also can't pick a pool of core
sets allocated at run time, as Luminary's `NOVAC` does: the slot is the compiler's.

### 2.6 Option 4's blocks, desugared to the same model

The compiler's model is one: **roots** (each a job or a task, with its fields), **programs** (sets
of roots, with their fields), the code each root reaches, and the save with its `$core::` requests.
Everything from typeck on (2.3-2.5, sections 3 and 4) works on that model and never sees which
grammar wrote it. Option 4 adds three items to the grammar, each lowered in resolve to what
option 2 writes by hand:

```
job ROD (priority: 22) {                  state ROD·start () { … }          // private to ROD
    state start () { … }          →       state ROD·hold (…) { … }
    state hold (…) { … }                  const ROD: Job = Job { entry: ROD·start, priority: 22 };
}

task RADAR (every: 100ms) {       →       sub RADAR·run() { … }
    …                                     const RADAR: Task = Task { run: RADAR·run, every: 100ms };
}

program P66 (number: 66) {        →       const P66: Program = Program {
    SERVICER, ROD, RADAR                      number: 66, jobs: [SERVICER, ROD], tasks: [RADAR],
}                                         };
```

(`·` marks a name only the compiler writes.) The header's fields are the type's fields, with the
same defaults and the same checks, less the one the block supplies: `entry`, `run`, or the lists.
`Job`, `Task` and `Program` stay built-in types: `$job::start(job: ROD)`, `program.jobs` and
`$core::selected().safe()` need them as types, whichever writes the values.

Where the two can't be the same, and what each changes in the compiler:

1. **Which job a state belongs to.** Option 2 finds it: a state is in every job that reaches it.
   Option 4 writes it for the block's states, and still finds it for module-level ones (`wait`,
   `confirm`, `select`, a program's shared states), which are copied per job exactly as in option 2.
   So reachability isn't replaced, only given a fact it can check: an owned state is never copied,
   and its job's resume table is numbered in block order. Resolve gains an owner on each state; the
   copier skips owned ones.
2. **Scoping.** A block is a namespace, and its states are **private**: `goto hold` works inside
   `ROD` and nowhere else, so another job can't reach `ROD`'s states, which is item 1's check for
   free, as a name error. Lookup is the block, then the module, then `<stdlib>`. A block state may
   not take a module-level name (two `wait`s would read ambiguously). Resolve gains one scope level.
3. **The entry.** Option 2 names it in `entry:`; option 4 requires a state called `start` in each
   block (an error without one). Each job's `start` is its own, by item 2.
4. **A task's code has no name.** Option 2's `run: read_radar` is a sub a job could also call (it
   gets a copy per root). Option 4's task body can only run as the task; code it shares, it calls.
5. **Keywords.** `job`, `task` and `program` are words the library uses as names (`for job in
   program.jobs`, `$job::start(job: …)`). They're keywords only where an item starts: no item starts
   with an identifier today, so the parser takes `<ident> <ident> (` at item level as a block when
   the first is one of the three, and the words stay identifiers everywhere else. That's a few
   productions in crates/syntax, and no change to the expression grammar.

What stays the same, on purpose:
- **`start` and `select` stay library calls.** Option 4's sketch had `start ROD;`. As syntax, what
  starting a running job does (4.2) and what a program change starts would be the compiler's
  choice, a policy; as `$job::start(job: ROD)` it's `<stdlib>`'s, and 2.5's table still holds.
- **One way to write each.** With option 4 chosen, blocks are the only way: `Job`, `Task` and
  `Program` have no literals, as a type with private fields has none. `<stdlib>` writes blocks too:
  `job ABORT (priority: 31, on_error: OnError::Restart) { state start () { … } }`, with `aborting`'s
  body as its `start`, and `MAIN` as `job MAIN (priority: 20) { state start () { goto main; } }`,
  one more restart point than option 2's.

## 3. Starting and stopping inside the save

### 3.1 Why the start must run in the save

A job's resume word is 0 when it isn't running, otherwise the restart point it's at. A start
writes 1 over a 0 and leaves a running job's word alone. That test can't run in the caller's body:
a value staged there is written by the save whatever happened between, so a job started meanwhile
by another and gone on to its fifth state would be sent back to its entry. The test and the write
must both happen in the save, under `INHINT` and the save-pending word, where a redo after a GOJAM
finds the same answer.

6a00b67 did this with `@in_save` on a library sub. That changed what a call means without anything
at the call site showing it, and a sub can be called from any context. Instead **the request is a
compiler intrinsic, and requests work as shared-data writes already do**: the body records them,
and the caller's next save applies them. Every context has a save: a job's `goto`, `exit` or
`done`, a task's end, the key job's return to its loop. So `$job::start` is a plain sub that any
context can call, and `start` still settles semantics 17.3.

### 3.2 The intrinsics

| Intrinsic | When | What |
|---|---|---|
| `$core::start(job: J)` | save | J's word: 1 over a 0, nothing over a running job; and `NEWJOB` set |
| `$core::stop(job: J)` | save | J's word: 0 |
| `$core::arm(task: T, at: t)` | save | T's entry armed for `t`, unless it's armed already |
| `$core::disarm(task: T)` | save | T's entry disarmed |
| `$core::select(program: P)` | save | The selected-program word; 0 into every job some program lists and P doesn't; those tasks disarmed; and `None` into each shared `Option` with no writer in P (semantics 8.3) |
| `$core::running(job: J)` | body | J's saved word isn't 0. One word, never torn |
| `$core::selected()` | body | The saved selected program |
| `$core::current()` | build | The job this copy of the code runs in |
| `$core::jobs()` | build | A table of every job |

- **Requests in the body, effects in the save.** Each root has request words in its staging area:
  a start bit and a stop bit per job it may start or stop, an arm bit and a due time per task it
  may arm, and the program it may select, all from the union the analysis finds. Each body that
  can request clears them at its entry, so a restart that runs it again starts clean. A later
  request overrides an earlier one, except that a stop then a start is a restart from the entry,
  and a disarm then an arm moves the entry, which `restart` and `schedule_at` use.
- **The save applies them in a fixed order**: the staged arguments and working copies; the
  caller's own word; the select; the stops and disarms; then the starts and arms. So a job that
  starts itself in its own `done` begins again, which is what `select` relies on.
- **`start` and `arm` respect the selected program.** A job or task that some program lists is
  started or armed only if the selected program (after this save's select) lists it too. That
  makes "a program's unlisted roots don't run" the intrinsics' guarantee, not a promise the
  library must keep, and it's what lets the compiler overlay them.
- **A stop can reach a job that's running**, from a task that interrupts it mid-body. So every
  save begins by testing its own word: a job stopped while it ran ends there, saving nothing.
- The once rule allows requests after a `commit`, as it allows shared-data writes: they're saved,
  not actions. A request in an arm is allowed for the same reason.

### 3.3 The lowered save

`count_start` in 1.4 does `$job::start(job: CHECKER); goto count;`. The start is on every path to
the `goto`, with a constant operand, so it needs no request bit and is inlined:

```
SAV3    CCS     JS.COUNTER      # its own word: 0 if a task stopped it while it ran
        TCF     +2              # > 0: go on
        TCF     SWDROP          # 0: the job ends here, saving nothing
        CAF     TWO             # count's entry, COUNTER's restart point 2
        TS      JS.COUNTER      # its own word
        CA      JS.CHECK        # $core::start(job: CHECKER): 1 over a 0
        EXTEND
        BZF     +2
        TCF     +4              # running: it goes on
        CAF     ONE
        TS      JS.CHECK
        TS      NEWJOB          # a job started: the next yield looks
        TCF     SWRETURN
```

`CHECKER` is in no program, so there's no program test. `select`'s save, in `BRAKING`'s copy, has
operands only known as it runs, so the body staged them and the save hands them to three routines
the compiler emits once per program:

```
SAV31   CCS     JS.BRAKING      # select's copy in BRAKING: its own word first
        TCF     +2
        TCF     SWDROP
        CAF     ZERO            # done
        TS      JS.BRAKING
        CA      STG.BRAKING.SEL # $core::select(program: P66), staged by the body
        TC      SELECTP         # the selected word; 0 into BRAKING's word (P66 lists SERVICER)
                                # P63's tasks P66 doesn't list disarmed;
                                # Options with no writer in P66 set to None
        CA      STG.BRAKING.RQS # start bits: SERVICER, ROD
        TC      STARTJS         # for each: 1 over a 0, if the selected program lists it; NEWJOB
        CA      STG.BRAKING.ARM # arm bits and due times: RADAR at now
        TC      ARMTS           # for each: armed, unless it is, if the selected program lists it
        TCF     SWRETURN
```

The save stays one routine under `INHINT` and the save-pending word, and the once rule (E0412) is
unchanged. A `commit` phase and an arm are restart points of their job, as each is a phase in
group 1 today. `requires` and `goto … else` check in the caller's body, before the save, and touch
none of this.

## 4. The `<stdlib>` scheduler

### 4.1 Why our own

Phase 2 imported Luminary's runtime with as few changes as possible, which got a first program
onto the AGC. But Luminary was written for jobs and tasks created at run time by code the assembler
couldn't see. Moonshot's compiler sees every job, state and timer before the program runs, so most
of what Luminary allocates at run time can be allocated at build time, and most of its limits
needn't exist. Checked against runtime/ and the compiler at d9f2bdf:

| What | Where | What it costs Moonshot |
|---|---|---|
| **6 restart groups** | `NUMGRPS`, `PHASE1`-`PHASE6` | One group per job: at most six jobs, fewer if tasks need groups too |
| **63 restart points a group** | the 7-bit phase in `PHSCHNGX`'s word | Every state, arm and `wait` copy is a phase. Past 63, `Lir::phase_word` silently spills into the option bits |
| **8 core sets, 5 VAC areas** | `MPAC` … `PRIORITY +83D`, `VAC1`-`VAC5` | 316 words whatever the program; 1201/1202 when more jobs exist at once |
| **9 Waitlist slots, 16383 cs** | `LST1 +7`, `LST2 +17D`, 14-bit deltas | 1203 at ten pending timers |
| **3 `DELAYJOB` slots** | `DELAYLOC +2` | `SLEEPUNT` loops in 160 s steps |
| **A two-step job start** | `PHSCHNGX`, then `NOVAC` | The restart path rebuilds a job the save activated but `NOVAC` never made; `ALM_JOB_RUNNING` |

And two leaks: **pinball starts a job per keystroke** (`KEYRUPT1` does `NOVAC CHARIN`), which a
key queue replaces (4.5), and **V30 and V31 start any address** the crew types, which go.

**A program is its jobs' resume words, their states' parameters, its shared data, the selected
program and the timers' due times.** Everything else (who is ready, the timer list, `NEWJOB`) is
rebuilt after a restart. That's "a state is its parameters", one level up.

### 4.2 Jobs: slots and dispatch

The compiler's job table has, per job, its `Job` constant, resume word, save-pending word, resume
table, and its slot:

| Slot word | Words | Kept across a restart | What it is |
|---|---|---|---|
| resume word | 1 | **yes**, written only by saves | Range-checked at a restart: past the table's end is a fresh start (1107) |
| save-pending | 1 | **yes** | The save routine running, or 0 (adapted/save.agc, per job) |
| restart count | 1 | **yes**, zeroed by a save | For escalation (semantics 10.3), per job |
| registers | 12 | no: the job resumes at its state's entry | Luminary's core-set layout, `MPAC` … `PRIORITY` |
| wake, flags | 3 | no | Its timer entry's due time; asleep, its list link |
| interpreter area | 44 | no | Only if it reaches interpretive code (5.1) |

So a job costs 18 words, 62 with the interpreter, plus its frames as now. There's no count to
exceed: the build fails when erasable runs out, as any build does.

**Dispatch** keeps Luminary's protocol, so the interpreter, pinball and the Night Watchman keep
working, and replaces how jobs are found:
- The running job's registers stay at core set 0's addresses; a job change copies them out to its
  slot and the next job's in. (Luminary swaps sets; with fixed slots a job must come home.)
- A job is **ready** when its word isn't 0 and it isn't asleep. `NEWJOB` at 067 is set when a ready
  job may outrank the running one; a job yields only at `CCS NEWJOB / TC CHANG1`, which the
  compiler places, and at the interpreter's `CHANG2`.
- `CHANGJOB` picks the highest-priority ready job by walking the table (ties to the earlier row).
  **It never resumes a job whose word is 0**: that job was ended while paused, and is dropped with
  its unsaved working copies. That's semantics 9.1's ending-job rule, in one place; 3.2's own-word
  test is the same rule for a job stopped while running.
- `JOBSLEEP` sleeps the running job; `JOBWAKE n` wakes job *n* by slot, not by searching for a
  return address. `PRIOCHNG` goes: priority is a field.

**Starting a job that's running does nothing, and it goes on.** That's repeatable, so re-running
the body or redoing the save gives the same result, and a cycle that starts its helper every pass
needs no test. An alarm, as `ALM_JOB_RUNNING`, would fire falsely on the redo; a precondition, like
`requires`, can rarely be proven, since whether a job runs depends on timing. And Apollo 11's 1202
can't happen as it did: an overrunning cycle doesn't make a second job, it runs late, and the load
check says whether it can.

### 4.3 Timers and tasks

`TIME3` carries **the timer list**: periodic tasks on `T3`, scheduled tasks, job wakes, pinball's
timers. `TIME4` stays Luminary's (DSKY output, flashing, relays). `TIME5` runs a program's one `T5`
task, the DAP; `TIME6` times jets if a DAP needs it (phase 9).

- **Every user of T3 has an entry of its own**: its due time (absolute, two words), an armed flag
  and a link, allocated with the `Task` or the job's slot. So no timer runs out, and 1203 and 1104
  go. Armed entries form a list sorted by due time; T3 is set for the head, or for 16000 cs if it's
  further off, so a due time can be any distance away, and `LONGCALL`, `DELAYJOB` and `SLEEPUNT`'s
  loop go.
- **Waits** stay states in `<stdlib>/waits.moon`, the deadline their parameter. The entry is
  `DCA DEADLINE / TC SLEEPJOB`: arm the job's entry, sleep, return when due. A restart while
  waiting re-enters the wait, which arms the same deadline. A job waits for one thing at a time, so
  one entry a job is enough, and a **wait for an event** (the crew's key) is the same entry woken a
  second way, by slot.
- **A periodic task's entry keeps its nominal time**, never overlaid; each run advances it by
  `every`, so it doesn't drift. A one-shot task's entry is disarmed by its run.
- **A task's end is a save.** Its double-buffer flip (semantics 8.2), the entry's advance or
  disarm, and any requests it made are one save routine under the interrupt context's one
  save-pending word (interrupts don't nest), which the restart path redoes. A restart mid-task
  finds the entry still armed and due, so the task runs again: once, from the top.
- After a restart, a periodic task whose nominal time has passed runs once at once and goes back on
  its grid, so a restart neither loses a run nor bunches several.
- T3's tasks run back to back in one T3RUPT, so the load check bounds it by the sum of the
  selected program's T3 budgets, blocking time for every other interrupt, T5RUPT's DAP among them.

### 4.4 Restarts

| Kept: written only by saves, never overlaid while live | Rebuilt by the restart path |
|---|---|
| resume words, save-pending words, restart counts | ready and asleep flags, `NEWJOB`, registers |
| the frames their words name; shared data | the timer list's links, T3, T5 |
| the selected-program word, `MODREG`; `FAILREG` | job wakes: each wait state re-arms its own |
| task entries' due times and armed flags | the DSKY: the state that asked for a display asks again |

A **restart** (GOJAM, or `goto restart`, which is `BAILOUT`): (1) escalation, per job (`RSTLIMIT`,
1110), which does `end_all` (1.6); (2) redo every pending save, the jobs' and the interrupt
context's; (3) make ready each job with a word in range, at that point's `2CADR`, with its
interpreter area set; (4) sort the armed task entries into the list; (5) re-issue the engine latch
and the DSKY output; (6) dispatch. Steps 3 and 4 replace `RESTARTS`, its tables, phase types A/B/C,
`TBASE` and `PHSPRDT`. The path knows nothing of programs or aborts: an abort is the `ABORT` job,
resumed like any other.

A **fresh start** (power-up, V36, an escalated loop, a corrupt word) clears every slot, entry and
pending save, initialises shared data, selects P00 and writes 1 into `MAIN`'s word. `FSTRTPND`
stays. `SYSMAIN` and `SYSEXIT` go: `main` is a job like any other, and a test ends at `EXIT` when no
job runs and no entry is armed.

**With state exits.** `goto abort` is 1.6's library state: its save records the alarm, writes 0
into every job's word and 1 into `ABORT`'s; `aborting` runs `safe` (repeatable, so a GOJAM inside
it runs it again) and selects P00. **Arms read captures in place** (semantics 6.7, exits.rs), which
is sound because nothing writes the caller's frame while its return is pending, and with several
jobs it still holds. No other job writes it: a state belongs to one job, and the per-job copies of
`wait` give each job its own sites, `$site` dispatch and E0425 check; without them job B's
`goto wait(…)` would overwrite the site word A's pending return reads. Tasks, verbs and loads write
only shared data. A stopped job's arm never runs, since the scheduler drops a job with word 0
first. Pre-emption mid-arm is harmless: frames and workspaces are per root. One thing semantics 6.7
should say: an arm that names a **shared** variable reads it when the arm runs, not as captured.
Phase 4 updates exits.rs's module doc and sweeps a two-job program with both jobs waiting on a
pending arm.

### 4.5 Programs, nouns, verbs and the key job

`main` hands over to `fly` (1.6), which attaches the `Computer` and selects its start program. V37
does what `select` does, from the key job. The records:

| `<stdlib>` record | Fields |
|---|---|
| `Noun` | `number: NounNumber`, `show: sub() -> Readout`, `load: sub(keyed: Keyed) -> bool = $dsky::no_load`, `octal: bool = false` |
| `Verb` | `number: ExtendedVerb`, `run: sub()` |
| `Computer` | `programs: [Program]`, `nouns: [Noun] = []`, `verbs: [Verb] = []`, `start: Program` |
| `Readout`, `Keyed` | `r1`, `r2`, `r3`: `Option<Digits>` |

| Type | Definition | Why |
|---|---|---|
| `ProgramNumber`, `NounNumber`, `VerbNumber` | `int in 0 .. 99` | Two DSKY digits |
| `ExtendedVerb` | `int in 40 .. 99` | Below 40 are pinball's |
| `Digits` | `dp<B28> in -99_999 .. 99_999` | Five digits and a sign |

**The key job is Moonshot code.** KEYRUPT queues the key (4 deep) and wakes `KEYS`, a `<stdlib>`
job at priority 30. Its state hands each key to pinball, which says what it needs from the program,
and the state makes the call:

```moonshot
// <stdlib>/dsky.moon
const KEYS: Job = Job { entry: keys, priority: 30, on_error: OnError::Continue };

state keys () {
    let need = $pinball::key();                    // takes one queued key, if any
    match need.kind {
        Need::Show => {
            $pinball::display(readout: noun(number: need.number).show());
        }
        Need::Load => {
            if not noun(number: need.number).load(keyed: need.keyed) {
                $pinball::operator_error();
            }
        }
        Need::Verb => {
            verb(number: need.number).run();
        }
        _ => {}
    }
    goto wait_key then goto keys;
}
```

(`noun` and `verb` look the number up in the attached `Computer`; an unknown one is pinball's OPR
ERR, not shown.) So a noun's subs and a verb's `run` are in `KEYS`'s context by the call graph,
their writes are saved at `keys`'s `goto`, and `KEYS` is their one writer. A failed check in them
takes `KEYS`'s `Continue`: an alarm, not an abort of the landing for a mistyped key. `MONITOR`, at
30 too, re-displays a V16 noun every second the same way. `$dsky::show(verb: 16, noun: N60)` from a
program is a runtime call, repeatable, into pinball's own erasable, as Luminary's `NVSUB` is, so a
restart that re-enters the state puts the display back.

## 5. What stays imported from Luminary

### 5.1 The interpreter (phases 5 and 6)

Imported nearly whole. It needs the running job's registers at core set 0's addresses (kept, 4.2);
a work area per interpretive job, the slot's interpreter area, which the restart walk points
`PUSHLOC` and `FIXLOC` at in place of `FINDVAC`'s search; and its `CCS NEWJOB / TCF CHANG2` check
in `DANZIG`, which calls the new `CHANGJOB` unchanged. Tasks can't run interpretive code; `KEYS`
gets an area if pinball's decimal conversions need it.

### 5.2 Pinball (phase 7)

Imported and adapted, behind the `$pinball::` calls 4.5 uses:

| Luminary | Here |
|---|---|
| `KEYRUPT1`: `NOVAC CHARIN`, a job per key | KEYRUPT queues the key and wakes `KEYS`. A fifth key before it runs is dropped with OPR ERR |
| `CHARIN` … `VERBFAN`, calling `NNADTAB`'s addresses | `$pinball::key()`: the same parsing, returning what it needs instead of reading erasable itself |
| `MONREQ`: a Waitlist task each second doing `NOVAC MONDO` | `MONITOR` and its entry, armed while a V16 display is up |
| `TSTLTS`, `VBRQWAIT`, flashing | Entries of their own; flashing stays in T4RUPT |
| `ENDIDLE`, `NVSBUSY`: `JOBWAKE` by return address | `JOBWAKE` by the slot recorded |
| `NNADTAB`, `NNTYPTAB`, scale routines | `Noun` records; `Readout` and `Keyed` carry the digits |
| V30, V31 | Removed |

V06, V16, V21-V25, V35-V37 stay. After a restart the queue is empty and a half-typed verb is lost,
as in Luminary. `GOFLASH`, `GODSP` and `PRIOLARM` aren't imported: `$dsky::` calls replace them.

### 5.3 What of runtime/luminary goes

EXECUTIVE (340 words) is **rewritten** as runtime/sched.agc: `NEWJOB`, `CHANGJOB`, `CHANG1`,
`JOBSLEEP`, `JOBWAKE`, `ENDOFJOB` and `DUMMYJOB` keep their names and protocol; `NOVAC`, `FINDVAC`,
`SPVAC` and `PRIOCHNG` go. WAITLIST (240) is **rewritten** as runtime/timers.agc, keeping `T3RUPT`'s
entry and exit. PHASE_TABLE_MAINTENANCE, adapted/phschngx, RESTARTS_ROUTINE and RESTART_TABLES (360)
**go**. FRESH_START_AND_RESTART is **rewritten in part**: hardware set-up, `GOJAM`, `ENEMA` and V36
stay; `STARTSUB`'s wiping and `GOPROG` are replaced by 4.4's walk. adapted/save and
adapted/escalate are kept, per job; everything else stays.

## 6. The guarantees, and how this keeps each

| Guarantee | Compiler | `<stdlib>` and runtime |
|---|---|---|
| **A journaled job start** | `$core::start` in the starter's save, under its save-pending word | Before the save, dropped; inside, redone; after, resumed (3.3) |
| **Priority checks at suspension points** | Yield points placed by timing | `CHANG1`, `CHANG2`, every sleep and `ENDOFJOB`; `NEWJOB` at 067 |
| **The context analysis** | `Job` and `Task` roots; the call graph, through references | `KEYS` and `MONITOR` are roots like any other |
| **One writer per datum and output** | Per program; `start`/`arm` refuse unlisted roots | `select` starts only the new program's (1.6) |
| **Untorn reads** | From the kinds; `INHINT` around exposed multi-word reads | Saves under `INHINT`; a resume word is one word |
| **Tasks re-established after a restart** | Entries kept with their due times | The walk sorts them (4.4) |
| **The abort state, repeatable `safe`** | `safe` checked where each program names it | `abort` ends every job; `ABORT` runs `safe`, selects P00 |

## 7. Options considered

### 7.1 The surface (Ryan chose 2, 28 Dec, and asked to weigh 4 against it)

The same fragment in each: notes/surface-options.md in t:investigate-moonshot-repo-language-desig
has them whole.

1. **Plain records over two core types**, `Resumable` and `Interrupt`, nested in library records,
   with an `Exclusive<T>` for programs. The purest split; noisy where things are declared.
2. **Built-in types, like `Option`, with library verbs.** Reads cleanly, no new grammar; the
   compiler knows three types' shapes but not what `start` or `select` do.
3. **Declaration keywords**: `job ROD(…) = rod_start;`, `start ROD;`. The shortest, but five
   keywords, and `start` and `select` become syntax.
4. **A job contains its states**: `job ROD (…) { state start () { … } }`. Designed in full in 1.7
   and 2.6, over option 2's model.
5. **Attributes on the code**: `@job(…) state rod_start()`. Declarations sit by the code; it's the
   annotation style Ryan found hard to read.

6a00b67's `@context`/`@mode`/`@in_save` surface was a sixth: every check of these, the scheduler's
shape out of the compiler, but a mini-language of annotations naming fields in strings.

**2 against 4.** The model, checks, intrinsics, scheduler and costs are the same (2.6), so this is
only how programs read and what the front end does:

| | Option 2: constants | Option 4: blocks |
|---|---|---|
| Reading a job | Its fields in one place, its states anywhere in the file | Its fields and states together, as the AGC's listings group them |
| Which job runs a state | Ask the compiler (a report could show it) | Read it, except for shared states |
| A state reached by two jobs by mistake | Copied silently: a second copy, more erasable | A name error: block states are private |
| Ceremony | `const ROD: Job = Job {`, a name for each entry and each task's sub | None; `start` is a fixed name |
| Grammar | None: records, tables, references | Three item forms, three contextual keywords, one scope level |
| Sharing a task's code with a job | Name the sub in both | Call a sub from the task's body |
| Indentation | States at column 0 | States one level in: 4 of the 100 columns |
| Front-end work | — | Desugaring in resolve, an owner per state, one scope level |

**Recommendation: option 4's blocks over option 2's model**: a job's states in its block are what
a reader of Luminary's P66 expects, and privacy turns a silent extra copy into a name error, for a
small, contained cost in the front end. Everything else in this proposal stands either way.

### 7.2 Whose scheduler

| | Option | For | Against |
|---|---|---|---|
| A | **Keep Luminary's** | Flight-proven, imported and swept | 4.1's limits; 381 words whatever the program; the two-step start |
| B | **Luminary's, tables sized by the compiler** | Least new code | Keeps the 7-bit phase, two-step start, restart tables, deltas, `ALM_JOB_RUNNING` |
| C | **Our own, static** (section 4) | No counts; a job is a resume word, which the restart model already understands | New code where Luminary's was flight-proven; pinball adapted |

**Recommendation: C**, as before. B keeps most of A's indirections to avoid writing a scheduler
that's small next to phase 4's compiler work. A's flight record is real, but here the restart
sweep, run on every build, is what makes the runtime proven (section 12).

### 7.3 Smaller choices within C

- **Timer list, not a scan**: a scan has nothing to rebuild but costs about 14 MCT an entry in every
  T3RUPT (2.6 ms with 16), all latency for the DAP.
- **Resume word an index, not a `2CADR`**: one word, and a corrupt one is caught by the range check.
- **Registers copied, not swapped**: with fixed slots a job must come home; 24 words a change.
- **The key job in Moonshot, not pinball calling the program**: the context comes from the call
  graph, with no hand-off form; pinball's parsing returns what it needs instead of calling out.

## 8. What it changes, layer by layer

**Language.** Added: constant records and tables with `for … in`, references without effects in
their types, calls through them, field defaults, module-level `var`, the three built-in types and
four field types, and the nine `$core::` intrinsics. Seven keywords leave semantics 1.1 (none is in
the grammar, so crates/syntax gains only `for … in` over a table and the `[T]` and `sub(…)` type
forms; with option 4, `job`, `task` and `program` stay as contextual words and the three block
items are added, 2.6); `@interrupt(T5RUPT)`, `@period` and `@load_limit` go, into fields. New library files:
`<stdlib>/job.moon`, `task.moon`, `program.moon`, `dsky.moon`.

**Semantics.** Section 8 is rewritten: the built-ins and their checks (2.2-2.4), the intrinsics
(3.2), `<stdlib>`'s jobs, tasks and timers (4.2, 4.3); 9 and 10 follow 4.5 and 4.4; 17.3 is
settled (3.1); 6.7 gains the several-jobs argument (4.4); 7, 11, 12 and 14 lose `DELAYJOB`, the
capacity counts and the `PHSCHNGX` lowering, and gain slots, entries and T3RUPT's sum.

**Compiler.** Typeck knows `Job`, `Task` and `Program` as it knows `Option`, and checks their
constants (2.2). Roots are found from them, code is copied per root, and the job, task and resume
tables are emitted; `Lir::phase_word` and `Lir.restarts` become a per-root list, and the 7-bit
phase and its silent spill go. The intrinsics lower to request words in staging and to the save's
fixed order (3.2); `SELECTP`, `STARTJS` and `ARMTS` are emitted once. program.agc.in loses
`PROGSTRT`, `SYSMAIN`, `SYSEXIT`, `SLEEPUNT` and the restart table; `Body.wakes_at` goes. New IR:
the resume word and request words, as place kinds, and a call through a reference.

**Runtime.** Section 5.3; runtime/interface.moon loses `$runtime::phase_change`, `start`, `schedule`
and `sleep`, and gains `SLEEPJOB`, the `$pinball::` calls and the tables' layout.

**Tests.** The restart sweep stays the main tool and sweeps more: 1.3, 1.4, the two-job arm program
(4.4), a program change mid-wait, a `stop` of a job paused at a yield point, one stopped by a task
mid-body, a GOJAM inside `safe`. tests/runtime/ loses `groups` and `phschngx`, rewrites the
Executive and Waitlist tests, and gains a GOJAM mid-insert in the timer list and a resume word out
of range. A deliberately broken restart walk must fail the sweep, as the broken save does today.
Each step adds its example to examples/ (`jobs.moon`, `tasks.moon`, `programs.moon`, `dsky.moon`).

## 9. What it costs

Estimates; the build report gives real numbers.

- **Erasable.** Luminary's tables (core sets 96, VAC 220, Waitlist 26, `DELAYLOC` 3, phase tables
  12, `TBASE`/`PHSPRDT` 12, save-pending 6, restart counts 6) take **381 words** whatever the
  program. Here: 18 words a job, 44 more with the interpreter, overlaid across programs; 4 a timer
  entry; a few request words a root that makes requests; 4 for the key queue. For 1.1, seven slots
  (`MAIN`, `SERVICER`, `BRAKING` and `ROD` shared, `KEYS`, `MONITOR`, `ABORT`) and the entries come
  to **about 190 words**. `MAIN` and `ABORT` are in no program, so they overlay nothing (question 8).
- **Fixed.** About 950 words of Executive, Waitlist, phase tables and restart routine go; about 600
  come back (scheduler 200, timer list 150, restart walk 100, saves and the three request routines
  100, the key job's Moonshot 50).
- **Work.** About what 6a00b67's would be, spent differently: no annotations to design, parse and
  check; instead three types typeck knows, field checks, the intrinsics' lowering, and the key job
  moved into Moonshot. The scheduler is small but flight-critical, so its tests are the work.

## 10. Order of work

Nothing built uses jobs, tasks or programs, so no program changes.

1. **Constant records, tables, references and field defaults**, before phase 4, with an example;
   with option 4 chosen, the `job`, `task` and `program` blocks and their desugaring land with the
   built-in each one makes, in steps 2, 4 and 5.
2. **`Job` and the scheduler under today's one job**: the built-in, slots, the walk, the timer
   list, `SLEEPJOB` in place of group 1, with `MAIN` the only root. Every program and the full sweep
   stay green, which tests the new restart path against all of phase 3.
3. **Several jobs**: the job intrinsics, `<stdlib>/job.moon`, copies per root, yield points,
   `examples/jobs.moon`.
4. **Tasks**: `Task`, the task intrinsics, `schedule`, T5, the interrupt checks; Checkpoint E.
5. **Programs and abort**: `Program`, `$core::select`, `select`, `abort`, `ABORT`, P00.
6. **The interpreter's areas** (phase 6), then **pinball** (phase 7): the key queue, `KEYS`,
   `MONITOR`, `Noun`, `Verb`, `Computer`, `confirm`, `examples/dsky.moon`.

The phase-word spill past 63 points (kb restart-points-past-63-silently-corrupt) is a separate
fix, needed before step 2 lands.

## 11. Risks

What Luminary's code gave us, and must now be tested instead:
- **Dispatch under load**: Luminary's flew through Apollo 11's 1202s; ours is new. A sweep runs one
  timing, so interleaving runs and a load test (overrunning jobs, a task storm) cover it.
- **The timer list**: a GOJAM mid-insert leaves it half linked; it's rebuilt, and a test does that.
- **Pinball and the interpreter**: written for `NOVAC`, `JOBWAKE` by address and swapped core
  sets; each call is adapted by hand, and `$pinball::key()` turns pinball's call-outs into returns.
  `CHANG2` under a GOJAM is a phase 6 sweep case.
- **A job stopped by a task mid-body** can still make an output call before its next save finds
  its word 0 and drops the save. The window is its body's rest, at most one segment; a task that
  stops jobs should be rare, and the sweep covers one.
- **The `safe` exemption** from one writer is the one promise left: `aborting` calls `safe` only
  after `abort`'s save stopped every other job. A library that called it elsewhere would make two
  writers of an output with no error.
- **Losing the 1202 class**: overload shows as lateness, not an alarm that sheds work; the load
  check is the defence (question 10).

## 12. Open questions for Ryan

1. **Which grammar: option 4's `job`, `task` and `program` blocks, or option 2's constants?**
   Recommended: blocks (7.1), desugared in resolve to the same model (2.6), with `start` and
   `select` library calls in both, and one way to write each: with blocks chosen, the three types
   have no literals. Either way the rest of this proposal is unchanged.
2. **`Job`, `Task` and `Program` as built-in types whose fields the compiler reads (2.2), with
   start, stop, select, timers and restarts in `<stdlib>` on the nine `$core::` intrinsics (3.2)?**
   Recommended: yes. The rest assume it.
3. **Our own static scheduler (C), rather than Luminary's (A) or Luminary's with sized tables (B)?**
   Recommended: C (7.2).
4. **Requests in the body, applied by the save, in place of `@in_save`; a stop then a start is a
   restart from the entry; a job starting itself in its own `done` begins again?** Recommended:
   yes (3.2).
5. **`start` and `arm` refuse a root the selected program doesn't list, so the compiler can trust
   programs without a promise?** Recommended: yes (3.2). The other way, `select` must keep it.
6. **The key job written in Moonshot, so nouns' and verbs' contexts come from the call graph with
   no hand-off form?** Recommended: yes (4.5); it costs adapting pinball to return what it needs.
7. **Defaults: `on_error: Abort` on `Job` and `Task`, `budget: 1ms`, `timer: T3`, `safe` a
   do-nothing sub, `load_limit: 100`; and `Program` without `on_error`?** Recommended: yes.
   Semantics 10.2 says `on_error` is required because no default is obvious; Abort is the safe one,
   and Ryan's sample leaves it off.
8. **`MAIN` and `ABORT` in no program, 36 words that overlay nothing?** Recommended: yes for now;
   listing them in a `<stdlib>` program of their own could overlay them later.
9. **Field defaults for every record, not only the built-ins?** Recommended: yes; `Noun.load` and
   `Computer.verbs` want them, and the rule is small.
10. **No run-time alarm for a job running late; the load check is the defence?** Recommended: yes
   for now; revisit with a real P66 in phase 9.
11. **Smaller defaults, each recommended yes:** starting a running job does nothing; scheduling a
    scheduled task moves it; job entries take no parameters and jobs are singletons; a resume word
    without a complement, range-checked; drop V30 and V31; pinball's keys through a queue of 4;
    `confirm` polls every 200 ms until phase 7 wakes it on the key.

**`on_error`, deferred.** A state-level handler (state-exits, option F) would be a header clause,
`} on_error { … } {`, after `requires` and `exits`, refining the `Job`'s field, which stays the
fallback. Here it would be a second column of the resume table the compiler emits: per restart
point, the handler's entry or 0, which the library's restart walk reads. Nothing here gets in its
way.
