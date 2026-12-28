# Proposal: jobs, tasks and programs as declarations, on a scheduler of our own

Status: **decided (Ryan, 28 Dec); not built.** It settles semantics 8 (jobs, tasks, shared data)
and 9's programs and abort, which are marked unsettled, before phase 4 starts. Nouns, verbs and
crew dialogue are phase 7's (5.2). It replaces docs/proposals/programs-and-jobs.md, which assumed
Luminary's Executive, Waitlist and restart groups would stay. It builds on restart-model.md (a
state is its parameters) and state-exits.md (exits, arms, waits as states). Section 12 records the
decisions, and the one question still open.

**Headline: `job`, `task` and `program` are declarations; what they do is library code.** A job
holds its states, a task its subs, and a program lists its jobs and tasks:

```moonshot
job ROD(priority: 22, on_error: OnError::Restart) {
    state start () {
        goto await_rate(polls: 0) then goto hold(commanded: -1.0m/s, clicks_seen: $lm::rod_clicks());
    }

    state await_rate (polls: int) requires { polls < 10 } exits { valid, } { … }

    state hold (commanded: Cmd, clicks_seen: int) { … }
}

task RADAR(every: 100ms) {
    sub run() {
        altitude_rate = $lr::velocity_z();
    }
}

program P66(number: 66, abort: ENGINE_SAFE) { SERVICER, ROD, RADAR }
```

They're declarations, not constants, because declaring one changes what the compiler builds, as
declaring a type or a state does: a job is a root with a slot and a resume table, a task is a root
checked as interrupt code, and a program is a set of roots that run only while it's selected. Each
desugars to a value of a built-in type, `Job`, `Task` or `Program`, which the library takes as a
handle: `$core::start(ROD)`, `goto $program::select(next: P66)`.

From the declarations the compiler allocates memory per root, emits resume tables, and checks the
contexts against each other. Starting, stopping, timers and restarts are `<stdlib>` and runtime/
code on five small `$core::` intrinsics that act inside a save (section 3). Headers configure jobs,
tasks and programs; annotations only make claims about code. An abort is a program change: it
selects the selected program's `abort` program, whose job makes the outputs safe. The scheduler is
our own and static (section 4): every job has a slot, a job is its resume word, timers are a sorted
list of static entries, and a restart resumes each job where its word says. For the descent
sample, erasable for scheduling falls from 381 words to about 70.

## 1. The surface, in samples

Every sample follows today's rules and house style. What's new is only what this proposal adds:
the `job`, `task` and `program` blocks, module-level `var`, `@budget` on a task's `run`
(semantics 12.2), the `Job`, `Task`, `Program` and `OnError` values, the `$core::` intrinsics, and
`<stdlib>`'s `$program::select` and `$task::schedule_at`. Everything else parses with today's
parser and follows today's rules: with the blocks taken apart into module-level states and subs,
each sample parses at 15a2546, except 5.2's sketch, which says what it lacks. 1.1's `BRAKING`
and `ROD`, with stub subs for the bindings and the shared data, also compile: the once rule, the
`requires` proofs and the exits hold as 1.1 says. Subs a sample uses but doesn't define, such as
`braking_thrust`, are program code not shown. Of the runtime bindings only `$clock::now` is callable today;
`$dps::engine_on` is declared in runtime/interface.moon as an output, which no program can call
yet, and `$lm::`, `$lr::`, `$dps::set_thrust` and `$dps::trim_gimbal` are illustrative.

### 1.1 Descent: P63 and P66, a task, four jobs

```moonshot
type Rate = sp<B9, m/s>;
type Cmd = Rate in -10.0m/s .. 1.0m/s;
type Altitude = dp<B24, m> in 0.0m .. 30_000.0m;

const CLICK: sp<B0, m/s> = ~0.3048m/s;     // 1 ft/s a ROD click
const ALM_NO_RADAR: int = 0o1521;

var altitude_rate: Option<Rate> = None;    // written by RADAR (interrupt)
var altitude: Altitude = 15_000.0m;        // written by SERVICER

job SERVICER(priority: 20, on_error: OnError::Restart) {
    state start () {
        goto cycle(due: $clock::now() + 2s);
    }

    state cycle (due: time) {
        altitude = integrate_step(alt: altitude);
        goto wait_until(time: due) then goto cycle(due: due + 2s);
    }
}

job BRAKING(priority: 21) {               // on_error: Abort, the default
    state start () {
        $dps::engine_on();                     // a latch: repeatable
        goto guide(clicks_seen: $lm::rod_clicks(), due: $clock::now() + 2s);
    }

    state guide (clicks_seen: int, due: time) {
        if $lm::att_hold() and $lm::rod_clicks() != clicks_seen {
            goto $program::select(next: P66);  // Luminary's P64 to P66, at a guidance pass
        }
        // What can fail comes before the commit; the goto after it can't fail.
        let pulses = gimbal_pulses(alt: altitude);
        $dps::set_thrust(value: braking_thrust(alt: altitude));
        commit $dps::trim_gimbal(pulses: pulses);  // once: each pulse moves the gimbal
        goto wait_until(time: due) then goto guide(due: due + 2s, ..);
    }
}

job ROD(priority: 22, on_error: OnError::Restart) {
    state start () {
        goto await_rate(polls: 0) then goto hold(commanded: -1.0m/s, clicks_seen: $lm::rod_clicks());
    }

    // RADAR's first sample, after the select armed it: ten polls, then an abort.
    state await_rate (polls: int) requires { polls < 10 } exits { valid, } {
        match altitude_rate {
            Some(_) => {
                exit valid;
            }
            None => {
                goto wait(for: 10cs) then {
                    elapsed => {
                        goto await_rate(polls: polls + 1) else {
                            goto abort(alarm: ALM_NO_RADAR);
                        }
                    },
                }
            }
        }
    }

    state hold (commanded: Cmd, clicks_seen: int) {
        let clicks = $lm::rod_clicks();
        let cmd: Cmd = saturate((commanded + CLICK * wrap(clicks - clicks_seen)) as Cmd);
        $dps::set_thrust(value: rod_thrust(cmd: cmd, measured: altitude_rate));
        goto wait(for: 200ms) then goto hold(commanded: cmd, clicks_seen: clicks);
    }
}

task RADAR(every: 100ms) {
    @budget(150mct)
    sub run() {
        altitude_rate = $lr::velocity_z();
    }
}

job SAFING(priority: 30, on_error: OnError::Restart) {
    // Repeatable: a restart in it runs it again. No commit, so no `trim_gimbal` (2.4).
    state start () {
        $dps::set_thrust(value: 4_500.0N);
        goto $program::select(next: P00);
    }
}

program P63(number: 63, abort: ENGINE_SAFE) { SERVICER, BRAKING }

// The servicer runs on undisturbed.
program P66(number: 66, abort: ENGINE_SAFE, load_limit: 85) { SERVICER, ROD, RADAR }

program ENGINE_SAFE(number: 70) { SAFING }

state main () {
    goto $program::select(next: P63);
}
```

`trim_gimbal` stands for an incremental output, declared `once` in its binding: a repeat moves the
gimbal twice. `engine_on` and `set_thrust` write absolute values, so they're repeatable.

What the compiler finds:
- **Roots**: `MAIN` (`<stdlib>`'s job for `main`), `SERVICER`, `BRAKING`, `ROD`, `RADAR` and
  `SAFING`.
- **Owners**: `cycle`, `guide`, `await_rate` and `hold` are private to their blocks; `wait_until`,
  `wait` and `select` are module-level, so each job that reaches them gets its own copy.
- **Overlay**: `BRAKING`, `ROD` and `SAFING` share no program, so they share a slot and frames.
- **One writer per program**: the throttle by `BRAKING` in P63, `ROD` in P66 and `SAFING` in
  ENGINE_SAFE; `altitude` by `SERVICER`, `altitude_rate` by `RADAR`.
- **The once rule** (E0412): `guide`'s one action is `trim_gimbal`. What can fail comes before
  it: `gimbal_pulses`, `braking_thrust` and the select test. After it comes only the `goto` into
  `wait_until` with `time: due`, which can't fail; `due + 2s` is in the arm, a state of its own.
  `SAFING` can't call `trim_gimbal` at all: an abort program's job has no `commit` (2.4).
- **`requires`** (E0811): `start`'s `goto await_rate(polls: 0)` is proven by range analysis.
  The arm's `polls + 1` isn't, since a state's own `requires` proves nothing about its next
  `goto`, so it has an `else`, which aborts.
- **Exits**: `await_rate` has one exit, so `start` writes its arm in the `then goto` form. It
  waits in an arm of its own and goes back with `goto await_rate(…)` and no `then`, which hands
  `start`'s return on. `ROD`'s copy of `wait` has two sites, `await_rate`'s and `hold`'s.
- **Resume tables**, in block order: `SERVICER`'s `start`, `cycle`, the arm and its copy of
  `wait_until`: four points. `BRAKING`'s `start`, `guide`, the arm and its copies of `wait_until`
  and `select`: five. `ROD`'s `start`, its arm, `await_rate`, its arm, `hold`, its arm and its
  copy of `wait`: seven. `SAFING`'s `start` and its copy of `select`: two. A `commit` adds no
  point.
- **Fields**: `RADAR`'s `run` fits 150 MCT and does only what interrupt code may (2.4); P66's CPU
  load is within 85%.

At `guide`'s `select`, one save ends `BRAKING`, starts `ROD`, leaves `SERVICER` alone and arms
`RADAR` (3.3). A restart before it stays in P63; one after is in P66 with `ROD` at its `start`.
The select comes before the trim, so the pass that changes program trims nothing. A GOJAM after
`trim_gimbal` and before `guide`'s save repeats the pulse: that's the hardware window semantics
6.4 accepts, and no yield point goes in it (3.4).

`ROD` begins by waiting for `RADAR`'s first sample. If ten polls see none, the `else` aborts. A
failed check in `BRAKING`, or that abort, records the alarm and selects ENGINE_SAFE, which stops
`SERVICER` and whichever of `BRAKING` and `ROD` runs, and starts `SAFING` in the slot they share.
A `ROD` stopped while it waits in `await_rate` never takes the arm: its return is dropped with it
(3.4).

### 1.2 A one-shot scheduled task

```moonshot
// expect: tests pass
//
// A task with no `every` runs when it's scheduled, once. The restart sweep runs this with a GOJAM
// at every cycle: STAMP must run exactly once, on time.

var fired_at: Option<time> = None;     // written by STAMP (interrupt)

task STAMP {
    sub run() {
        fired_at = Some($clock::now());
    }
}

state main () {
    let due = $clock::now() + 50cs;
    $task::schedule_at(which: STAMP, time: due);   // in the save of the goto below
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
entry armed. A restart in `run` runs it again, since its entry is disarmed in its own end save.

### 1.3 A test: two jobs and a periodic task

```moonshot
// expect: tests pass
//
// The restart sweep runs this with a GOJAM at every cycle: no tick may be lost or repeated, and
// CHECKER must be started once, whatever the restart hits.

var ticks: int in 0 .. 100 = 0;    // written by TICK (interrupt)
var seen: int in 0 .. 100 = 0;     // written by COUNTER

task TICK(every: 10cs) {
    sub run() {
        ticks = saturate(ticks + 1);
    }
}

job COUNTER(priority: 10) {
    state start () {
        $core::start(CHECKER);         // in the save of the goto below
        goto count;
    }

    state count () {
        seen = ticks;                  // a one-word read: never torn
        goto wait(for: 5cs) then goto count;
    }
}

job CHECKER(priority: 5) {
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

program TEST(number: 1) { COUNTER, TICK }

state main () {
    goto $program::select(next: TEST);
}
```

`TEST`'s abort is P00, the default, which lists nothing: it commands no outputs, so nothing needs
making safe. A restart inside `COUNTER`'s `start` save redoes it, and the start finds CHECKER's
word already 1 and leaves it (3.3). `CHECKER` is in no program, so it's treated as concurrent with
everything, and neither a select nor an abort stops it.

### 1.4 The `<stdlib>` side

This is all of the scheduler's Moonshot code. Each `$core::` call acts in the caller's next save
(section 3), and takes its operand positionally, as intrinsics do (semantics 5.2).

```moonshot
// <stdlib>/job.moon

job MAIN(priority: 20) {                  // a fresh start starts it
    state start () {
        goto main;
    }
}
```

```moonshot
// <stdlib>/task.moon

// Run `which` once at `time`. Scheduling it again before it runs moves it: the last one wins.
sub schedule_at(which: Task, time: time) {
    $core::disarm(which);
    $core::arm(which, at: time);
}
```

```moonshot
// <stdlib>/program.moon

program P00(number: 0) {}

// Change program: `$core::select` stops what `next` doesn't list and starts what it does; a job
// or task in both goes on. The caller's own job ends, and starts again from its `start` if `next`
// lists it.
state select (next: Program) {
    $core::select(next);
    done;
}
```

That's plain code: two declarations, a sub and a state. A different library can write different
code on the same intrinsics (2.5). Starting and stopping a job and disarming a task need no library
sub: code calls `$core::start`, `$core::stop` and `$core::disarm` itself. `abort` stays the
runtime's state, as today: `goto abort(alarm: code)` takes the runtime's abort path, as a failed
check under `OnError::Abort` and escalation do (4.4). `MAIN`'s `start` is one restart point more
than `main` alone.

## 2. The declarations and their built-in types

### 2.1 What the language gains

- **Three declarations**, `job`, `task` and `program`, each a header argument list and a body: a
  job's and a task's body is `Item*`, a program's a list of names (2.6).
- **Block scope**: a block's states and subs are private to it (2.6).
- **Module-level `var`** for shared data, in place of `shared`.
- **Three reserved keywords**, `job`, `task` and `program`; `noun`, `verb`, `start` and `shared`
  leave semantics 1.1.
- **Four built-in types**: `Job`, `Task` and `Program`, the values the declarations make, and
  `OnError`. They're in scope everywhere, as `Option` is, and have no record literals: a
  declaration is the only way to make one. A declaration's name is a value of its type, one word,
  as a state's name is a reference to it.
- **Five `$core::` intrinsics** (3.2).

### 2.2 The header arguments, and who reads each

A header is an argument list: values for the built-in's fields. The block supplies the rest: a
job's entry is its `start`, a task's code its `run`, a program's jobs and tasks its list.

| Declaration | Argument | Type | Default | Read by | For |
|---|---|---|---|---|---|
| `job` | `priority` | `int in 1 .. 31` | — | compiler, runtime | Yield placement and the load check; dispatch order |
| | `on_error` | `OnError` | `Abort` | runtime | A failed check in its code (semantics 10.2) |
| | `period` | `time in 1cs .. 1_296_000s` | worked out | compiler | The load check, when the compiler can't work out how often it runs |
| | `deadline` | `time in 1cs .. 1_296_000s` | none | compiler | Each segment finishes within it of the job waking, pre-emption included |
| `task` | `every` | `time in 1cs .. 1_296_000s` | none: one-shot | compiler, runtime | The load check; the next due time after a run |
| | `on_error` | `OnError` | `Abort` | runtime | A failed check in its code |
| `program` | `number` | `int in 0 .. 99` | — | runtime | The PROG display: `SELECTP` writes it into `MODREG`. Unique |
| | `abort` | `Program` | `P00` | runtime | Selected when the program aborts (4.4) |
| | `load_limit` | `int in 1 .. 100` | `100` | compiler | The load check's ceiling, in percent of the CPU |
| | `background` | `int in 0 .. 99` | `0` | compiler | Load the program can't see (counter increments, downlink), in percent |

- **The ranges.** Priorities are decimal and relative; pinball's `CHARIN` runs at `CHRPRIO`,
  OCT 30000, which is priority 24, so a job at 25 or more outranks the DSKY. A period's floor is
  T3's resolution, and 15 days is half the clock's wrap, so due times compare. A program number is
  two DSKY digits. `OnError` is `Restart`, `Abort` or `Continue` (semantics 10.2).
- **A job's `period` isn't `every`**: nothing re-runs a job on a grid; it says how often something
  else starts or wakes it, for the load check only.
- **Moonshot code reads no field.** `Job`, `Task` and `Program` are opaque handles: code passes one
  to an intrinsic or a library sub and reads nothing from it. The fields live in the compiler's
  tables, laid out as it likes, which is how `every` can be absent: a one-shot task has period 0
  in the task table, and no code asks.
- **A task's budget is `@budget` on its `run`**, a claim about code (semantics 12.2), not a header
  argument. A `run` without one must fit 1 ms, as semantics 8.2 says.
- **A declaration is checked where it's written**:
  - A job's block holds states and subs, and has a state called `start`, with no parameters. A job
    is a singleton: its entry takes no parameters, and nothing starts a second instance. `start`
    has no `requires` and no `exits`, as `main` has neither (E0109): no `goto` enters it. The
    intrinsics, a select and the restart walk do, with no arguments to check and no arms to
    return to.
  - A task's block holds subs only, and has one called `run`, with no parameters and no return;
    what it reaches obeys 2.4 and fits its `@budget`.
  - Anything else in a block is an error: a `type`, `const`, `enum` or `var`, or a nested `job`,
    `task` or `program`. Those are module-level.
  - A program lists jobs and tasks, each once; its tasks all have `every`. Its `number` is unique
    among the programs.
  - A program's `abort` isn't the program itself, and lists none of its jobs and tasks. P00 is
    the exception: its `abort` is itself, and it lists nothing, so nothing in it can fail.
- **No check that an abort program makes the outputs safe.** The nearest cheap rule, that a
  program's `abort` must command every output its roots do, fails at the abort program itself,
  whose own `abort` is P00; and what makes an output safe is a value, which the compiler can't
  judge. A per-program abort test in the sweep covers it (section 11).
- **`on_error` defaults to `Abort`**, where semantics 10.2 required it on every job and program
  because no default was obvious: Abort is the safe one. `Program` has none: each job and task
  carries its own, and `MAIN` takes the default like any job. The other defaults (`abort: P00`,
  `load_limit: 100`, `background: 0`, and 1 ms for a `run` without `@budget`) are what a program
  that doesn't care should get.

### 2.3 Roots, and how the compiler knows each context

- **A root is a reachable job or task.** Its `start` or `run` is where its code starts. The roots
  are found from `MAIN` and every declaration named by reachable code or by a reachable program's
  list or `abort`.
- **A block's states and subs belong to it.** Everything else is in the context of whoever calls
  it, found by the call graph from the roots. A module-level sub or state reached from two roots
  gets a copy per root (`wait`, `select`).
- So **there's no hand-off form**. A one-shot task is a `task` declaration, which
  `$task::schedule_at` takes.

### 2.4 What the compiler checks with the contexts

These are semantics 8's checks, now applied per root:
- **Interrupt code** (what a task reaches) has no `goto`, `wait`, `done`, `commit` or interpretive
  maths, and fits its `run`'s `@budget`. It may call the `$core::` request intrinsics: a task's end
  is a save (4.3). So it uses none of semantics 6.4-6.7: with no `goto` it checks no `requires`,
  takes no `exit` and has no arms, and with no `commit` it calls no `once` sub. That's what lets a
  restart mid-task run `run` again from the top (4.3): everything it does is repeatable.
- **One writer per datum and output, per program**: roots in no program count in every one. There
  are no exceptions: an abort selects a program, which stops whatever that program doesn't list,
  so the abort program's job is a writer like any other.
- **Roots in no program command no outputs**: no abort program would make them safe, and an abort
  doesn't stop them (4.4).
- **Abort programs**, the ones some program's `abort` names, have jobs that make outputs safe
  while everything else waits. Each such job outranks every job not in an abort program, those in
  no program and the runtime's `CHARIN` included. It follows the rules semantics 10.2 sets for a
  `safe:` sub: only repeatable output calls, no `commit`, a bounded worst case, and no check that
  can fail. Breaking any of these is a compile error. With no `commit` it calls no `once` sub, so
  it makes outputs safe with absolute writes, which a restart in it repeats harmlessly. A
  `requires` and `goto … else` are allowed in it: the check is a branch, not a failure.
- **A `requires` reads only its state's parameters**: no module-level `var`, directly or in a sub
  it calls (E0810, widened). The check runs once, in the caller's body, and a restart trusts the
  saved arguments (semantics 6.5). A shared variable can change under another writer between the
  check and any run of the state, so a condition that read one would prove nothing there.
- **Untorn reads**: interrupt-level data read from a job is read under `INHINT` when it's more than
  one word.
- **Overlay**: two jobs with no program in common share a slot and frames, if each is in some
  program; a root in none overlays nothing. A job's own three words are never overlaid (4.2). So
  `MAIN`, in no program, has a 16-word slot that overlays nothing; a `<stdlib>` program of its own
  could overlay it later.
- **Yield points and the load check**: `priority`, `period`, `deadline`, `every`, `@budget`,
  `load_limit` and `background` feed semantics 12's analysis, and the compiler places `CCS NEWJOB
  / TC CHANG1` so no stretch exceeds 0.64 s, and none between a committed action and the save
  after it (3.4). There's no run-time alarm for a job running late: the load check is the
  defence, to revisit with a real P66 in phase 9.
- **The once rule and range analysis** apply per root, unchanged; 3.4 says what they mean when a
  stop, a select or an abort comes between a body and its save.

### 2.5 Where the AGC bends "facilities, not policies"

Rust's compiler knows `Future` and `Send` and no executor. These declarations tell it more than
that: a job's priority, a task's period, that one program is selected at a time, and what a program
change stops and starts are scheduling ideas, and they're in the compiler. That's the bend, and
it's deliberate: with no heap, the compiler must lay out every context's memory before the program
runs, and the load check, yield placement and overlay need exactly those facts. A library that
wanted a different shape (say, jobs with several instances) would need the compiler to change. What
it can still choose:

| Choice | `<stdlib>`'s | What another library could write on the same intrinsics |
|---|---|---|
| Starting a running job | It goes on (`$core::start` alone) | Restart it (`stop` then `start`) |
| Order | Priority, at yield points | Round robin among equals; but the load check assumes priority |
| Timers | A sorted list on T3 | A scan of the entries every T3RUPT |
| After a restart | Every job resumes at its word | Only `Restart` jobs resume; or every restart is a fresh start |
| Program change | All of the new program's roots start; the caller ends | Only some: the save applies stops after the select (3.2); keep the caller |

That's why starting and selecting are calls, not syntax: as `start ROD;`, what starting a
running job does would be the compiler's choice, a policy.

**The program change is the compiler's, and still overridable.** `$core::select` does the whole
change, stopping what the new program doesn't list and starting what it does, in `SELECTP` and
`STARTJS`, which the compiler emits from its program table. So the library walks no table, and the
language needs no loop over one. A library that wants only some of a program's jobs selects and
stops the rest in the same save. Where a library does need code Moonshot can't express, it calls
runtime assembly, as the waits call `SLEEPJOB`: Ryan, "not everything in the stdlib has to be
written in the moon language".

What a library can't choose is what the compiler guarantees: static slots and frames, the save
protocol and once rule, that a program's unlisted roots don't run while it's selected, yield
placement, what interrupt code may do, the abort path (4.4), and the checks. A library also can't
pick a pool of core sets allocated at run time, as Luminary's `NOVAC` does: the slot is the
compiler's.

### 2.6 How the blocks lower

Resolve lowers each declaration to a value of its built-in type, and everything after it (2.3-2.5,
sections 3 and 4) works on that model: **roots** (each a job or a task, with its fields),
**programs** (sets of roots, with their fields), the code each root reaches, and the save with its
`$core::` requests.

```
job ROD(priority: 22) {                   state ROD·start () { … }          // owned by ROD
    state start () { … }          →       state ROD·hold (…) { … }
    state hold (…) { … }                  ROD: Job { entry: ROD·start, priority: 22 }
}

task RADAR(every: 100ms) {        →       sub RADAR·run() { … }             // owned by RADAR
    sub run() { … }                       RADAR: Task { run: RADAR·run, every: 100ms }
}

program P66(number: 66,           →       P66: Program {
        abort: ENGINE_SAFE) {                 number: 66, abort: ENGINE_SAFE,
    SERVICER, ROD, RADAR                      jobs: [SERVICER, ROD], tasks: [RADAR],
}                                         }
```

(`·` marks a name only the compiler writes, and the right side is the compiler's value, not
syntax.) The header's arguments are the type's fields, with their defaults and checks, less the
ones the block supplies. A job takes no parameters: it's a singleton with a parameterless entry.
A program's `jobs` and `tasks` are its row of the program table, which the runtime reads; Moonshot
code can't (2.2).

The grammar reuses what's there:
- **The header is `Comma<Arg>`**, the argument list of calls and gotos, so `job ROD(priority: 22)`
  is written as a call is, with no space before `(`: these are arguments, not a state's parameter
  list. Like `exit`'s, it may be left out with nothing to say: `task STAMP {`.
- **A job's and a task's block is `Item*`**, as a module's top level is: a job's holds states and
  subs, a task's subs only (2.2). One parser and one scope rule serve both.
- **A program's body is a brace list of names**, the shape of `enum E { A, B }`, and may be empty.
  Jobs and tasks go in one list; the compiler knows each one's kind.

What the blocks add to the compiler:
1. **An owner per state and sub.** A block's states and subs belong to it, are never copied, and
   its resume table numbers them in block order. Module-level ones (`wait`, `select`, a program's
   shared states) are still copied per root by the call graph. So reachability isn't replaced,
   only given a fact it can check. Resolve gains an owner on each item; the copier skips owned
   ones.
2. **Block scope.** A block is a namespace, and its items are **private**: `goto hold` works inside
   `ROD` and nowhere else, so another job can't reach `ROD`'s states, which item 1's check gets as
   a name error. A state reached by two jobs by mistake is an error, not a silent second copy.
   Lookup is the block, then the module, then `<stdlib>`. A block item may not take a module-level
   name (two `wait`s would read ambiguously). Resolve gains one scope level.
3. **Fixed entry names.** A job's entry is its `state start ()`, a task's its `sub run()`, as a
   whole program's is `state main ()`, which `MAIN` enters; a block without one is an error.
   `start` matches `$core::start`: starting a job runs its `start`. `run` matches what a task
   does: it runs to completion. A task may have private helper subs beside `run`.
4. **Reserved keywords.** `job`, `task` and `program` join semantics 1.1, since every item starts
   with a reserved keyword (`state`, `sub`, `type`, `const`, `enum`). `$job`, `$task` and
   `$program` stay single identifier tokens, which the lexer already reads. No name may be one of
   the three, so the library's parameters are `which:` and `next:`
   (`schedule_at(which: STAMP, …)`, `select(next: P66)`), and intrinsics take the handle
   positionally (`$core::start(ROD)`). A
   parameter named `job` couldn't be read in its own body, so adding the three to `ArgName`, as
   `for` is, wouldn't help.

## 3. Starting and stopping inside the save

### 3.1 Why the start must run in the save

A job's resume word is 0 when it isn't running, `JSNEW` (bit 14 alone, above every restart point)
when it must begin again at `start`, otherwise the restart point it's at. A start writes 1 over a
0 and leaves a running job's word alone. That test can't run in the caller's body:
a value staged there is written by the save whatever happened between, so a job started meanwhile
by another and gone on to its fifth state would be sent back to its entry. The test and the write
must both happen in the save, under `INHINT` and the save-pending word, where a redo after a GOJAM
finds the same answer.

6a00b67 did this with `@in_save` on a library sub. That changed what a call means without anything
at the call site showing it, and a sub can be called from any context. Instead **the request is a
compiler intrinsic, and requests work as shared-data writes already do**: the body records them,
and the caller's next save applies them. Every context has a save: a job's `goto`, `exit` or
`done`, a task's end. So `$core::start` can be called from any context, and `start` still settles
semantics 17.3.

### 3.2 The intrinsics

| Intrinsic | When | What |
|---|---|---|
| `$core::start(J)` | save | J's word: 1 over a 0, nothing over a running job, `JSNEW` over one this save stopped; and `NEWJOB` set |
| `$core::stop(J)` | save | J's word: 0, and its wake entry disarmed |
| `$core::arm(T, at: t)` | save | T's entry armed for `t`, unless it's armed already |
| `$core::disarm(T)` | save | T's entry disarmed |
| `$core::select(P)` | save | The program change: the selected-program word; 0 into every job some program lists and P doesn't, with its wake entry disarmed, and those tasks disarmed; `None` into each shared `Option` with no writer in P (semantics 8.3); then P's jobs started and P's tasks armed at now, as `start` and `arm` do, so armed ones stay on their grid |

- **Requests in the body, effects in the save.** Each root that may make a request has request
  words in its staging area: a start word and a stop word, a bit per row of the job table (one
  word per 15 jobs); an arm word, a bit per row of the task table, and a due time per task it may
  arm; and the program it may select. Which jobs, tasks and programs it may name is the union the
  analysis finds, which sizes the due times and the select word and feeds the checks. Each body
  that can request clears them at its entry, so a restart that runs it again starts clean. A later
  request overrides an earlier one of the same kind.
- **The save applies them in a fixed order**: the staged arguments and working copies; the
  caller's own word; the select; the stops and disarms; then the starts and arms. So a job that
  starts itself in its own `done` begins again, which is what `select` relies on; a disarm then an
  arm moves the task's entry, which `schedule_at` uses; and a library that selects and stops some
  of the new program's jobs in one save gets only the rest.
- **A start and a stop of the same job in one save** are a compile error where the analysis sees
  both, as with constant operands on paths to the same save. Where it can't, the order is the
  rule: the stop then the start writes `JSNEW`, and the job begins again at `start`, whether it
  was running mid-body or paused at a yield. Its registers are discarded: its next save finds
  `JSNEW` and saves nothing (3.3), and `CHANGJOB` enters it at `start`, not where it paused (4.2).
- **`start` and `arm` respect the selected program.** A job or task that some program lists is
  started or armed only if the selected program (after this save's select) lists it too. That
  makes "a program's unlisted roots don't run" the intrinsics' guarantee, not a promise the
  library must keep, and it's what lets the compiler overlay them. A start or arm the analysis
  proves always refused is a compile error: one from a root whose programs all leave its operand
  out, with no select in the same save that names a program listing it.
- **A stop can reach a job that's running**, from a task that interrupts it mid-body. So every
  save begins by testing its own word: a job stopped while it ran ends there, saving nothing, and
  one stopped and started begins again at `start`.
- The once rule allows requests after a `commit`, as it allows shared-data writes: they're saved,
  not actions. A request in an arm is allowed for the same reason.

### 3.3 The lowered save

`COUNTER`'s `start` in 1.3 does `$core::start(CHECKER); goto count;`. The start is on every path
to the `goto`, with a constant operand, so it needs no request bit and is inlined:

```
SAV3    CA      JS.COUNTER      # its own word
        EXTEND
        BZF     SWDROP          # 0: a task stopped it while it ran; it ends, saving nothing
        MASK    BIT14
        EXTEND
        BZF     +2
        TCF     SWANEW          # JSNEW: stopped and started; it begins again at `start`
        CAF     TWO             # count's entry, COUNTER's restart point 2
        TS      JS.COUNTER      # its own word
        CA      JS.CHECK        # $core::start(CHECKER): 1 over a 0
        EXTEND
        BZF     +2
        TCF     +4              # running: it goes on
        CAF     ONE
        TS      JS.CHECK
        TS      NEWJOB          # a job started: the next yield looks
        TCF     SWRETURN
```

`CHECKER` is in no program, so there's no program test. `select`'s save, in `BRAKING`'s copy,
hands the staged program to `SELECTP`, which the compiler emits once from its program table:

```
SAV31   CA      JS.BRAKING      # select's copy in BRAKING: its own word first, as in SAV3
        EXTEND
        BZF     SWDROP
        MASK    BIT14
        EXTEND
        BZF     +2
        TCF     SWANEW
        CAF     ZERO            # done
        TS      JS.BRAKING
        CA      STG.BRAKING.SEL # $core::select(P66), staged by the body
        TC      SELECTP         # the selected word; 0 into each listed job P66 doesn't list,
                                # its wake disarmed, and its tasks disarmed; Options with no
                                # writer in P66 to None; then STARTJS and ARMTS on P66's row:
                                # ROD started, SERVICER goes on, RADAR armed at now
        TCF     SWRETURN
```

`STARTJS` and `ARMTS` also apply a save's staged start and arm bits when their operands aren't
constants. The save stays one routine under `INHINT` and the save-pending word, and the once rule
(E0412) is unchanged. Each state, arm and copy of a wait is a restart point of its job, as each
is a phase in group 1 today; a `commit` adds none. `requires` and `goto … else` check in the
caller's body, before the save, and touch none of this.

### 3.4 Stops, selects and aborts against `commit`, `requires` and exits

A job's `commit`, `requires` checks and pending returns are its own body's, kept by its own saves
(semantics 6.4-6.7). A stop, a select or an abort reaches a job from outside: while it's paused at
a yield or asleep, while it runs (a task's request, or an abort from a task's failed check), or in
the job's own save. What happens then follows from two rules already decided: a job whose word is
0 never runs again, and a save that finds its own word 0 or `JSNEW` saves nothing (3.2, 4.2).

**`commit`.**
- **A job stopped between an action and its save** has done the action, once. The save is
  dropped, with its arguments, working copies and requests, and the state never runs again: the
  word is 0, or `JSNEW`, and then the job begins at `start`, which is a fresh run, not the state
  again. So a stop never repeats a committed action. What's lost is what the state would have done
  next. The output keeps what the action left, and its writer in the new program, or the abort
  program's job, commands it from there. Running the save instead of dropping it would break one
  writer per program: its working copies would land after the new program's writer started.
- **No yield point between an action and its save.** Semantics 6.4 accepts that a GOJAM between
  the two repeats the action, because the window is a few instructions. A yield there would let
  every higher-priority job run inside it, and a GOJAM while they run resumes this job at its
  state's entry, repeating the action. So the compiler places none from a state's first action to
  its save, and a stretch there over the 0.64 s limit is a compile error whose help says to move
  work before the `commit`. Interrupts stay enabled, so a task can still run in the window: T3RUPT's
  sum (4.3) bounds how much it grows (12, open question 1).
- **Nothing after an action fails** (E0412), so no `on_error` policy, `Restart` included, and no
  escalation of this job's count runs the state again. An abort from elsewhere, another root's
  failed check or escalation, stops this job as above.
- **`goto abort`, `goto $program::select(…)` and requests after a `commit`** are allowed. The
  first two are saves, which nothing runs again. Requests are saved, not actions (3.2), and are
  dropped with the save if a stop got there first.
- **An abort program's job has no `commit`** (2.4), so the abort path has no `once` output: a GOJAM
  in it under `OnError::Restart` runs it again from the top, which only absolute writes survive.

**`requires`.**
- **A check and the save it guards are in one job.** A `goto` reaches only its own job's states: a
  block's are private, and a module-level state reached from two jobs is copied per job. A start,
  a select or the restart walk enters a job only at `start`, which has no `requires` (2.2). So no
  check crosses a job or a program change.
- **What the check proved holds at the save.** It reads only the staged arguments (2.4), in the
  caller's staging area, which no other root writes. A job stopped between the check and the save
  drops the save, so it never enters the state; a job that goes on across a select in that save
  enters it as checked. An `else` runs in the body, like any code before the save.

**Exits and arms.**
- **A pending return lives in its job's frames**: `$site` in the target's, the captures and a kept
  return in the caller's (semantics 6.7). A job stopped while it waits in a state with exits, its
  own or its copy of `wait`, never takes the arm: the stop disarms its wake in the same save (3.2),
  and the scheduler drops a job with word 0 before it runs (4.2). Stopped and started (`JSNEW`), it
  begins at `start`, which reads no frame, and its first `goto … then` writes a `$site` afresh. A
  program change that doesn't list the job is a stop.
- **So a stopped job's frames are dead**, and a job that overlays its slot may write them at once.
  A job's frames are live only while its word names one of its restart points: overlay relies on
  that, and the restart walk keeps it, resuming only words in range (4.4).
- **A job that goes on across a select keeps its frames.** Overlay is only between jobs that share
  no program, so nothing the new program starts shares them, and its arm runs after the wait as if
  nothing happened.
- **Arms read captures in place** (semantics 6.7, exits.rs), which is sound because nothing writes
  the caller's frame while its return is pending, and with several jobs that still holds. No other
  job writes it: a block's state belongs to its job, and the per-job copies of `wait` give each job
  its own sites, `$site` dispatch and E0425 check; without them job B's `goto wait(…)` would
  overwrite the site word A's pending return reads. Tasks write only shared data. Pre-emption
  mid-arm is harmless: frames and workspaces are per root. An arm that names a **shared** variable
  reads it when the arm runs, not as captured, which semantics 6.7 should say.
- **A job stopped mid-arm** drops the arm's save, as any state's: an arm is a state, and a restart
  point of its job. `exit` is a save too, and tests its own word first like the rest.

Phase 4 updates exits.rs's module doc and sweeps a two-job program with both jobs waiting on a
pending arm, a stop of a job waiting with one, and a GOJAM between an action and its save while
another job is ready.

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

Pinball has two leaks of its own: `KEYRUPT1` starts a job per keystroke (`NOVAC CHARIN`), which
becomes one job with a slot (5.2), and V30 and V31 start any address the crew types, for phase 7.

**A program is its jobs' resume words, their states' parameters, its shared data, the selected
program and the timers' due times.** Everything else (who is ready, the timer list, `NEWJOB`) is
rebuilt after a restart. That's "a state is its parameters", one level up.

### 4.2 Jobs: slots and dispatch

The compiler's job table has, per job, its `Job` constant, its resume table, three words of its
own and a slot, which jobs that share no program share (2.4):

| Word | Words | Per | Kept across a restart | What it is |
|---|---|---|---|---|
| resume word | 1 | job | **yes**, written only by saves | Range-checked at a restart: `JSNEW` resumes at `start`; past the table's end is a fresh start (1107) |
| save-pending | 1 | job | **yes** | The save routine running, or 0 (adapted/save.agc, per job) |
| restart count | 1 | job | **yes** | For escalation (semantics 10.3; 4.4) |
| registers | 12 | slot | no: the job resumes at its state's entry | Luminary's core-set layout, `MPAC` … `PRIORITY` |
| wake entry | 4 | slot | no | Its timer entry (4.3): due time (two words), armed flag, list link |
| interpreter area | 44 | slot | no | Only if it reaches interpretive code (5.1) |

So a job costs 3 words that are never overlaid and a 16-word slot, 60 with the interpreter, plus
its frames as now. A restart finds every job's word, however the slots are shared. There's no
count to exceed: the build fails when erasable runs out, as any build does.

**Dispatch** keeps Luminary's protocol, so the interpreter, pinball and the Night Watchman keep
working, and replaces how jobs are found:
- The running job's registers stay at core set 0's addresses; a job change copies them out to its
  slot and the next job's in. (Luminary swaps sets; with fixed slots a job must come home.)
- A job is **ready** when its word isn't 0 and it isn't asleep. `NEWJOB` at 067 is set when a ready
  job may outrank the running one; a job yields only at `CCS NEWJOB / TC CHANG1`, which the
  compiler places, and at the interpreter's `CHANG2`.
- `CHANGJOB` picks the highest-priority ready job by walking the table (ties to the earlier row).
  **It never resumes a job whose word is 0**: that job was ended while paused, and is dropped with
  its unsaved working copies. That's semantics 9.1's ending-job rule, in one place; the save's
  own-word test (3.3) is the same rule for a job stopped while running. **A job whose word is
  `JSNEW` it enters at `start`**, discarding the registers it paused with, and `start`'s entry
  writes 1 over `JSNEW`, so a later stop and start is told apart again. Each yield point checks
  the same way, since a job resumed there passes through `CHANGJOB`.
- `JOBSLEEP` sleeps the running job; `JOBWAKE n` wakes job *n* by slot, not by searching for a
  return address. `PRIOCHNG` goes: priority is a field.

**Starting a job that's running does nothing, and it goes on.** That's repeatable, so re-running
the body or redoing the save gives the same result, and a cycle that starts its helper every pass
needs no test. An alarm, as `ALM_JOB_RUNNING`, would fire falsely on the redo; a precondition, like
`requires`, can rarely be proven, since whether a job runs depends on timing. And Apollo 11's 1202
can't happen as it did: an overrunning cycle doesn't make a second job, it runs late, and the load
check says whether it can.

### 4.3 Timers and tasks

`TIME3` carries **the timer list**: periodic and scheduled tasks, job wakes, pinball's timers.
`TIME4` stays Luminary's (DSKY output, flashing, relays). `TIME5` keeps runtime/adapted/t5disp.agc
and `$runtime::t5_start`, dormant until phase 9's DAP gives a task a `timer:` argument (section
10). `TIME6` stays unused.

- **Every user of T3 has an entry of its own**: its due time (absolute, two words), an armed flag
  and a link, four words allocated with the `Task` or the job's slot. So no timer runs out, and
  1203 and 1104 go. Armed entries form a list sorted by due time; T3 is set for the head, or for
  16000 cs if it's further off, so a due time can be any distance away, and `LONGCALL`,
  `DELAYJOB` and `SLEEPUNT`'s loop go. A job's entry is in its slot, so `stop` disarms it in the
  same save (3.2): left armed, a stopped job's wake would fire for the next job in the slot.
- **Waits** stay states in `<stdlib>/waits.moon`, the deadline their parameter. The entry is
  `DCA DEADLINE / TC SLEEPJOB`: arm the job's entry, sleep, return when due. A restart while
  waiting re-enters the wait, which arms the same deadline. A job waits for one thing at a time, so
  one entry a job is enough; a wait for an event is the same entry woken a second way, by slot.
- **A periodic task's entry keeps its nominal time**, never overlaid; each run advances it by
  `every`, so it doesn't drift. A one-shot task's entry is disarmed by its run.
- **A task's end is a save.** Its double-buffer flip (semantics 8.2), the entry's advance or
  disarm, and any requests it made are one save routine under the interrupt context's one
  save-pending word (interrupts don't nest), which the restart path redoes. A restart mid-task
  finds the entry still armed and due, so the task runs again: once, from the top.
- After a restart, a periodic task whose nominal time has passed runs once at once and goes back on
  its grid, so a restart neither loses a run nor bunches several.
- T3's tasks run back to back in one T3RUPT, so the load check bounds it by the sum of the
  selected program's budgets, blocking time for every other interrupt.

### 4.4 Restarts and aborts

| Kept: written only by saves, never overlaid while live | Rebuilt by the restart path |
|---|---|
| resume words, save-pending words (the abort path's too), restart counts | ready and asleep flags, `NEWJOB`, registers |
| the frames their words name; shared data | the timer list's links, T3 |
| the selected-program word; `FAILREG` | `MODREG`, from the selected program's `number` |
| task entries' due times and armed flags | job wakes: each wait state re-arms its own |

The selected-program word names a row of the program table; `MODREG` is only what PROG shows.

A **restart** (GOJAM, or `goto restart`, which is `BAILOUT`): (1) redo every pending save, the
jobs' and the interrupt context's, then the abort path's, so no redone save can undo an abort;
(2) escalation, per job (`RSTLIMIT`, 1110), which aborts; (3) make ready each job with a word in
range, at that point's `2CADR` (`JSNEW` at its `start`'s), with its interpreter area set; (4)
sort the armed task entries into the list; (5) re-issue the engine latch and the DSKY output; (6)
dispatch. Steps 3 and 4 replace `RESTARTS`, its tables, phase types A/B/C, `TBASE` and `PHSPRDT`.

**Restart counts.** A GOJAM adds one to the count of the job that was running when it hit (in core
set 0), and to no other; a GOJAM with no job running counts against none. A save the job makes
zeroes its count. A save the restart path redoes doesn't: it isn't progress (semantics 10.3).

An **abort** is a program change, and one runtime path makes it: `goto abort(alarm: code)`, a
failed check under `OnError::Abort` and escalation all take it. The path is a save of its own,
under `INHINT` and a save-pending word of its own: it records the alarm in `FAILREG`, stages the
selected program's `abort` row of the program table, sets the word, ends the failing root and
calls `SELECTP`, then clears the word. A GOJAM inside finds the word set, and step 1 finishes the
select: `SELECTP` on the staged row is repeatable, since stopping a stopped job and starting a
started one change nothing. A failed task's double-buffered writes are dropped: its end save,
which would flip them, never runs.

The select stops every job and task the abort program doesn't list, so its job (`SAFING` in 1.1)
is the one writer of the outputs it makes safe, and then selects P00. That job outranks every
other (2.4), so it's dispatched next, and it follows the rules semantics 10.2 sets for a `safe:`
sub: repeatable under `Restart`, so a GOJAM inside it runs it again, and with no check that can
fail. Jobs in no program, `MAIN` among them, go on: they're in no program because they're
concurrent with every one, and they command no outputs (2.4). A library that wants them stopped
stops them from the abort program's job.

A **fresh start** (power-up, V36, an escalated loop, a corrupt word) clears every slot, entry and
pending save, initialises shared data, selects P00 and writes 1 into `MAIN`'s word. `FSTRTPND`
stays. `SYSMAIN` and `SYSEXIT` go: `main` is a job like any other, and a test ends at `EXIT` when no
job runs and no entry is armed.

**With state exits.** A pending return lives in its job's frames, which a stop leaves dead and a
select keeps: 3.4 says why that is sound, and what a stop, a select or a GOJAM does to an arm.

## 5. What stays imported from Luminary

### 5.1 The interpreter (phases 5 and 6)

Imported nearly whole. It needs the running job's registers at core set 0's addresses (kept, 4.2);
a work area per interpretive job, the slot's interpreter area, which the restart walk points
`PUSHLOC` and `FIXLOC` at in place of `FINDVAC`'s search; and its `CCS NEWJOB / TCF CHANG2` check
in `DANZIG`, which calls the new `CHANGJOB` unchanged. Tasks can't run interpretive code.

### 5.2 Pinball and the DSKY (phase 7)

Nouns, verbs, the key job and crew dialogue are phase 7's proposal. The direction: a program
dispatches nouns and verbs with its own `match` on the number, called from a key job, so the call
graph gives each noun's code its context and no table is walked:

```moonshot
// P66's nouns. NounNumber and Readout are placeholders for phase 7's types.
sub p66_noun(number: NounNumber) -> Option<Readout> {
    match number {
        60 => Some(n60()),
        _ => None,                  // OPR ERR
    }
}
```

Each program has its own such sub. The sketch needs integer literal patterns (`60 =>`), which the
grammar lacks today; phase 7 adds them or matches another way.

Until then pinball is imported as phase 2 left it, with one change: `CHARIN` becomes a job with a
slot, since `NOVAC` goes. A job the runtime needs is declared in runtime/interface.moon as a `job`
block, so it gets a job-table row and slot as any job does, in no program:

```moonshot
job CHARIN(priority: 24) {                // CHRPRIO
    state start () {
        $runtime::charin();               // pinball's CHARIN, returning in place of ENDOFJOB
        done;
    }
}
```

`KEYRUPT1` stores the key and starts `CHARIN` by its resume word, as `$core::start` does, in place
of `NOVAC CHARIN`. A key pressed while `CHARIN` still runs is lost until phase 7's key queue. This
proposal also needs of pinball that `ENDIDLE` and `NVSBUSY` wake by slot (4.2).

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
| **The context analysis** | `Job` and `Task` roots; the call graph | `MAIN` is a root like any other |
| **One writer per datum and output** | Per program, with no exceptions; `start`/`arm` refuse unlisted roots | `select` stops what the new program doesn't list (3.2) |
| **Untorn reads** | From the kinds; `INHINT` around exposed multi-word reads | Saves under `INHINT`; a resume word is one word |
| **Tasks re-established after a restart** | Entries kept with their due times | The walk sorts them (4.4) |
| **An abort that makes the outputs safe** | `abort` names a program, P00 by default; its jobs outrank all others and follow semantics 10.2's `safe:` rules (2.4) | An abort selects it, under a save-pending word of its own; its job makes the outputs safe, repeatable under `Restart` (4.4) |

## 7. Options considered

### 7.1 The surface (Ryan chose 4, 28 Dec)

notes/surface-options.md in t:investigate-moonshot-repo-language-desig has each written whole.

1. **Plain records over two core types**, `Resumable` and `Interrupt`: the purest split, noisy
   where things are declared.
2. **Constants of built-in types**, `const ROD: Job = Job { entry: rod_start, … }`, with library
   verbs: no new grammar.
3. **Declaration keywords**, `job ROD(…) = rod_start;` and `start ROD;`: the shortest, but
   `start` and `select` become syntax, a policy (2.5).
4. **Blocks**: a job holds its states, a task its subs, a program lists its roots. Chosen.
5. **Attributes on the code**, `@job(…) state rod_start()`: the annotation style Ryan found hard to
   read, as was 6a00b67's `@context`/`@mode`/`@in_save`.

**Why 4.** Ryan's reason: declaring a job, task or program isn't defining a constant. It changes
what the compiler builds (a root, a slot, a resume table, checks), as declaring a type or a state
does, so it's a declaration. Options 2 and 4 share the model, checks, intrinsics, scheduler and
costs; they differ in how programs read:

| | 2: constants | 4: blocks |
|---|---|---|
| Reading a job | Its fields in one place, its states anywhere | Together, as the AGC's listings group them |
| Which job runs a state | Ask the compiler | Read it, except for shared states |
| A state reached by two jobs by mistake | A silent second copy | A name error |
| Ceremony | `const ROD: Job = Job {`, a name for each entry and task sub | None: `start` and `run` are fixed |
| Grammar and front end | None | Three items, three keywords, an owner per item, one scope level |

### 7.2 Whose scheduler

| | Option | For | Against |
|---|---|---|---|
| A | **Keep Luminary's** | Flight-proven, imported and swept | 4.1's limits; 381 words whatever the program; the two-step start |
| B | **Luminary's, tables sized by the compiler** | Least new code | Keeps the 7-bit phase, two-step start, restart tables, deltas, `ALM_JOB_RUNNING` |
| C | **Our own, static** (section 4) | No counts; a job is a resume word, which the restart model already understands | New code where Luminary's was flight-proven |

**Chosen: C.** B keeps most of A's indirections to avoid writing a scheduler that's small next to
phase 4's compiler work. A's flight record is real, but here the restart sweep, run on every build,
is what makes the runtime proven (section 11).

### 7.3 Smaller choices within C

- **Timer list, not a scan**: a scan has nothing to rebuild but costs about 14 MCT an entry in every
  T3RUPT (2.6 ms with 16), all latency for the other interrupts.
- **Resume word an index, not a `2CADR`**: one word, and a corrupt one is caught by the range check.
- **Registers copied, not swapped**: with fixed slots a job must come home; 24 words a change.

## 8. What it changes, layer by layer

**Language.** Added: the `job`, `task` and `program` items, each a `Comma<Arg>` header and an
`Item*` or name-list body (2.6), with block scope; module-level `var`; the keywords `job`, `task`
and `program`; the built-in types `Job`, `Task`, `Program` and `OnError`; five `$core::`
intrinsics. `noun`, `verb`, `start` and `shared` leave semantics 1.1. Header arguments take over
the annotations that configure a job, task or program: a task's `every`, a job's `period` and
`deadline`, a program's `load_limit` and `background`. Semantics 12.2 then lists only `@budget` on
a sub or state, a task's `run` among them, a claim about code, as `@asm` is; `@deadline` on a
state goes, since its job's `deadline` covers it. New library files: `<stdlib>/job.moon`,
`task.moon`, `program.moon`.

**Semantics.** Section 8 is rewritten: the declarations and their checks (2.2-2.4, 2.6), the
intrinsics (3.2), `<stdlib>`'s jobs, tasks and timers (4.2, 4.3); 9's programs and 10's abort
follow 1.4 and 4.4, and 9's nouns, verbs and crew dialogue stay unsettled until phase 7; 17.3 is
settled (3.1); 6.7 gains the several-jobs argument (4.4); 7, 11, 12 and 14 lose `DELAYJOB`, the
capacity counts and the `PHSCHNGX` lowering, and gain slots, entries and T3RUPT's sum.

**Compiler.** Resolve lowers the declarations to `Job`, `Task` and `Program` values, with an owner
on each block item and the block scope (2.6). Typeck knows the four types as it knows `Option`,
and checks the headers and their ranges (2.2). Roots are found from them, module-level code is
copied per root, and the job, task, program and resume tables are emitted; `Lir::phase_word` and
`Lir.restarts` become a per-root list, and the 7-bit phase and its silent spill go. The intrinsics
lower to request words in staging and to the save's fixed order (3.2); `SELECTP`, `STARTJS` and
`ARMTS` are emitted once. program.agc.in loses `PROGSTRT`, `SYSMAIN`, `SYSEXIT`, `SLEEPUNT` and
the restart table; `Body.wakes_at` goes. New IR: the resume word and request words, as place kinds.

**Runtime.** Section 5.3; runtime/interface.moon loses `$runtime::phase_change`, `start`, `schedule`
and `sleep`, and gains `SLEEPJOB`, the `CHARIN` job (5.2) and the tables' layout. The abort path in
`CHKFAIL` and escalation reads the program table's `abort` row, under a save-pending word of its
own (4.4).

**Tests.** The restart sweep stays the main tool and sweeps more: 1.2, 1.3, the two-job arm program
(4.4), a program change mid-wait, a `stop` of a job paused at a yield point, one stopped by a task
mid-body, an abort per program and a GOJAM inside its abort program's job. tests/runtime/ loses
`groups` and `phschngx`, rewrites the Executive and Waitlist tests, and gains a GOJAM mid-insert in
the timer list, a resume word out of range, and `SELECTP` against the program table, a GOJAM
mid-select among them. A deliberately broken restart walk must fail the sweep, as the broken save
does today. Each step adds its example to examples/ (`jobs.moon`, `tasks.moon`, `programs.moon`).

## 9. What it costs

Estimates; the build report gives real numbers.

- **Erasable.** Luminary's tables (core sets 96, VAC 220, Waitlist 26, `DELAYLOC` 3, phase tables
  12, `TBASE`/`PHSPRDT` 12, save-pending 6, restart counts 6) take **381 words** whatever the
  program. Here: 3 words a job, never overlaid; a 16-word slot, 44 more with the interpreter,
  overlaid across programs; 4 a task's timer entry; two save-pending words, the interrupt
  context's and the abort path's; and a few request words a root that makes requests. For 1.1:
  five jobs' words (15), three slots (48: `MAIN`; `SERVICER`; `BRAKING`, `ROD` and `SAFING`
  shared), RADAR's entry (4), the two save-pending words (2), and the staged programs of `MAIN`'s,
  `BRAKING`'s and `SAFING`'s `select` and of the abort path (4) come to **73 words**, before
  `CHARIN` (19) and phase 7's DSKY jobs.
- **Fixed.** About 940 words of Executive (340), Waitlist (240), phase tables and restart routine
  (360) go; about 560 come back (scheduler 200, timer list 150, restart walk 100, saves and
  `SELECTP`, `STARTJS` and `ARMTS` 110).
- **Work.** About what 6a00b67's would be, spent differently: no annotations to design, parse and
  check; instead three declarations and the types they make, header checks and the intrinsics'
  lowering. The scheduler is small but flight-critical, so its tests are the work.

## 10. Order of work

Nothing built uses jobs, tasks or programs, so no program changes. Each declaration lands with the
built-in it makes, and each header argument with its declaration.

1. **`job` and the scheduler under today's one job**: the three keywords, the declaration, `Job`,
   slots, the walk, the timer list, `SLEEPJOB` in place of group 1, with `MAIN` the only root.
   Every program and the full sweep stay green, which tests the new restart path against all of
   phase 3.
2. **Several jobs**: the job intrinsics, owners and copies per root, yield points,
   `examples/jobs.moon`.
3. **Tasks**: `task`, `Task`, the task intrinsics, `schedule_at`, the interrupt checks;
   Checkpoint E.
4. **Programs and abort**: `program`, `Program`, the program table, `$core::select` with `SELECTP`,
   `STARTJS` and `ARMTS`, `select`, P00, the runtime's abort path with its save-pending word, and
   the abort-program checks.
5. **The interpreter's areas** (phase 6). Pinball and the DSKY are phase 7's proposal (5.2). A
   task's `timer:` argument waits for phase 9's DAP, the only T5 task; until then
   runtime/adapted/t5disp.agc and `$runtime::t5_start` stay dormant.

The phase-word spill past 63 points (kb restart-points-past-63-silently-corrupt) is a separate
fix, needed before step 1 lands.

## 11. Risks

What Luminary's code gave us, and must now be tested instead:
- **Dispatch under load**: Luminary's flew through Apollo 11's 1202s; ours is new. A sweep runs one
  timing, so interleaving runs and a load test (overrunning jobs, a task storm) cover it.
- **The timer list**: a GOJAM mid-insert leaves it half linked; it's rebuilt, and a test does that.
- **The interpreter**: written for `NOVAC` and swapped core sets; each call is adapted by hand.
  `CHANG2` under a GOJAM is a phase 6 sweep case.
- **A job stopped by a task mid-body** can still make an output call before its next save finds
  its word 0 and drops the save. The window is its body's rest, at most one segment; a task that
  stops jobs should be rare, and the sweep covers one.
- **An abort program that doesn't make an output safe**: nothing checks it (2.2), so each program's
  abort test must.
- **Losing the 1202 class**: overload shows as lateness, not an alarm that sheds work; the load
  check is the defence (2.4).

## 12. Decisions (Ryan, 28 Dec)

1. **Grammar**: `job`, `task` and `program` blocks, the only way to write each (7.1, 2.6).
2. **Built-in types and intrinsics**: `Job`, `Task`, `Program` and `OnError`, whose fields only
   the compiler and runtime read; to Moonshot code all three handles are opaque. Start, stop,
   select, timers and restarts are `<stdlib>` and runtime code on five `$core::` intrinsics:
   `start`, `stop`, `arm`, `disarm` and `select`. `goto abort` takes the runtime's abort path, as
   failed checks and escalation do, so nothing needs `selected` or an alarm-recording sub. Code
   calls the intrinsics itself where a library sub would only wrap one; `schedule_at` stays, since
   it disarms before it arms. `current`, `running`, `$job::running`, `$job::restart` and
   `$task::schedule(after:)` had no user and were dropped (2.2, 3.2).
3. **Scheduler**: our own and static, C (7.2).
4. **Requests**: made in the body, applied by the save in a fixed order: own word, select, stops
   and disarms, starts and arms. A start and a stop of the same job in one save are a compile
   error where the analysis sees both; elsewhere the job begins again at `start` (3.2).
5. **Program membership**: `start` and `arm` refuse a root the selected program doesn't list, and
   one the analysis proves always refused is a compile error (3.2).
6. **The DSKY is phase 7's**: nouns, verbs, the key job and crew dialogue leave this proposal, and
   with them tables, references to subs and states, calls through them and record field defaults.
   The direction is a program's own `match` on the number, called from a key job (5.2). Pinball's
   key queue of 4, dropping V30 and V31, and `confirm` polling until it wakes on the key go to
   phase 7 with it.
7. **Defaults**: `on_error: Abort`, `abort: P00`, `load_limit: 100`, `background: 0`, and 1 ms for
   a task's `run` without `@budget`; `program` has no `on_error`, and `MAIN` takes the default
   like any job (2.2).
8. **Jobs in no program**: `MAIN` among them, they overlay nothing for now (2.4), command no
   outputs, and neither a select nor an abort stops them (4.4).
9. **Abort is a program change**: `abort: Program` on a program, default P00. Aborting records the
   alarm and selects the selected program's `abort` program, whose job makes the outputs safe and
   selects P00. That job outranks every other and follows the rules semantics 10.2 set for a
   `safe:` sub, so the outputs are made safe at once and nothing in the abort can fail; and a
   program's `abort` is neither itself nor one that lists its roots. `goto abort`, a failed check
   under `OnError::Abort` and restart escalation take that one path, a save of its own. One writer per
   program holds with no exemption. No `safe:` sub, `ABORT` job or stop-every-job walk; and no
   check that an abort program commands the outputs (2.2, 2.4, 4.4).
10. **Lateness**: no run-time alarm; the load check is the defence (2.4).
11. **Smaller defaults**: starting a running job does nothing (4.2); scheduling a scheduled task
    moves it (1.4); jobs are singletons with parameterless entries (2.2); a resume word without a
    complement, range-checked (7.3).
12. **`select` does the whole program change**: it stops and disarms what the new program doesn't
    list, starts what it lists and arms its tasks at now, in the compiler-emitted `SELECTP`,
    `STARTJS` and `ARMTS`. So no library code walks a table, there's no `for … in` over one, no
    `$core::jobs()` and no `$sched::` routines, and a `Program` has no readable fields. The policy
    stays overridable, since the save applies stops after the select. Where a library needs code
    Moonshot can't express, it calls runtime assembly; Ryan: "not everything in the stdlib has to
    be written in the moon language" (2.5, 3.2).
13. **Headers configure, annotations claim**: header arguments for what configures a job, task or
    program (job `period` and `deadline`, program `background`, as well as `every` and
    `load_limit`), with their ranges stated on the argument instead of named types. A task's
    budget is `@budget` on its `run`, since it's a claim about code, as `@budget` on any sub or
    state is, and `@asm`. A task's `timer:` waits for phase 9 (2.2, 8).

**`on_error`, deferred.** A state-level handler (state-exits, option F) would be a header clause,
`} on_error { … } {`, after `requires` and `exits`, refining the job's `on_error`, which stays the
fallback. Here it would be a second column of the resume table the compiler emits: per restart
point, the handler's entry or 0, which the library's restart walk reads. Nothing here gets in its
way.

**Open (for Ryan).**
1. **Interrupts between an action and its save.** 3.4 keeps them enabled, so a task can run in the
   few instructions between a `commit` and its save, and a GOJAM then repeats the action. The
   alternative is `INHINT` from a state's first committed action to its save, which shuts that
   window to the save's own length but delays every task by the stretch between them, which the
   load check would then have to count against each task's lateness. Recommended: enabled, since
   tasks are short and budgeted (4.3) and semantics 6.4 already accepts the window.
