# Moonshot language semantics (draft)

Status: **design draft, for discussion**. Almost nothing here is implemented yet. Today's compiler
handles `state` and `sub` bodies, `let`, `+`, named-argument calls, `return`, `$tests::` and `@asm`,
with one type, `WORD`. Section 15 lists what exists. The examples use the proposed syntax and won't
compile until the features they use land.

The goal is a language for writing an LM guidance computer program: P63 through P66 and the
routines under them. It runs on the real Block II AGC through yaYUL and yaAGC, alongside a runtime
adapted from Luminary (Executive, Waitlist, restart, interpreter, pinball). Every construct below has
a direct lowering to something the AGC and Luminary actually do. Section 14 maps them.

## Contents

1. [Principles](#1-principles)
2. [Types and scaling](#2-types-and-scaling)
3. [Arithmetic and safety](#3-arithmetic-and-safety)
4. [Control flow](#4-control-flow)
5. [Subroutines](#5-subroutines)
6. [States, values and restarts](#6-states-values-and-restarts)
7. [Suspension: `yield` and `checkpoint`](#7-suspension-yield-and-checkpoint)
8. [Jobs, tasks and shared data](#8-jobs-tasks-and-shared-data)
9. [Programs, nouns and verbs (the DSKY)](#9-programs-nouns-and-verbs-the-dsky)
10. [Alarms and error policy](#10-alarms-and-error-policy)
11. [Memory model](#11-memory-model)
12. [Timing and load analysis](#12-timing-and-load-analysis)
13. [Hardware access and `@asm`](#13-hardware-access-and-asm)
14. [Lowering summary](#14-lowering-summary)
15. [Implementation status and order of work](#15-implementation-status-and-order-of-work)
16. [Complete examples](#16-complete-examples)
17. [Open questions](#17-open-questions)

---

## 1. Principles

1. **Honest to the hardware.** There's no stack, no heap and no recursion. Memory is static and
   computed at compile time. A construct that can't be lowered to fixed AGC code and erasable
   memory doesn't belong in the language.
2. **Safe by default, unsafe by declaration.** Arithmetic is checked. Scales and units are checked.
   Shared data needs atomic access. Loops are bounded. Each relaxation is spelled out at the point
   of use (`wrapping_add`, `@asm unsafe`).
3. **Restarts are part of the language.** A program has to survive a hardware restart in the
   middle of anything, as Luminary did. States, values and checkpoints say what survives. The
   compiler generates the phase bookkeeping that Luminary's programmers wrote by hand.
4. **Static answers to "does it fit?"** The compiler reports fixed memory, erasable memory,
   worst-case time and CPU load. You don't find out by flying.
5. **Ergonomics that cost nothing at runtime.** Named arguments, type inference for locals, and
   `yield` in straight-line code are all resolved at compile time.

## 2. Types and scaling

### 2.1 Fixed point with the scale in the type

The AGC has no floating point. Every quantity is a fraction in ones' complement, with a
programmer-chosen power-of-two scale. Luminary wrote this in comments ("altitude, meters, scaled
B24"). Moonshot puts it in the type:

| Type | Storage | Meaning |
|---|---|---|
| `sp<Bk>` | 1 word | single precision: a value in (−2^k, 2^k), stored as value / 2^k, 14 bits plus sign |
| `dp<Bk>` | 2 words | double precision: the same scale, 28 bits plus sign |
| `vec<dp<Bk>>` | 6 words | a 3-vector of `dp`, the interpreter's native vector |
| `mat<dp<Bk>>` | 18 words | a 3×3 matrix of `dp` |
| `int` | 1 word | an alias for `sp<B14>`: whole numbers −16383..16383 (today's `WORD`) |
| `flag` | 1 bit | a bit in a flagword, packed by the compiler |
| `enum E { … }` | 1 word | a closed set of named values |
| `time` | 2 words | an alias for `dp<B28, cs>`: mission time in centiseconds, like TIME2/TIME1 |
| `Option<T>` | T + 1 word | a value that may be missing, such as a radar read without lock. `match` must handle `None`. |

`k` can be negative: `sp<B-3>` holds values in (−1/8, 1/8) at finer resolution.

### 2.2 Units

A type may carry a unit as a second parameter: `dp<B24, m>`, `sp<B9, m/s>`, `sp<B14, cs>`. Units
combine under `*` and `/` and must match under `+`, `-` and comparison. A unitless type is
dimensionless. Units are a compile-time check only and generate no code.

Type aliases keep signatures readable:

```moonshot
type Altitude  = dp<B24, m>;
type Rate      = sp<B9, m/s>;      // ±512 m/s, 1/32 m/s resolution
type Accel     = sp<B4, m/s2>;     // ±16 m/s², about 0.001 m/s² resolution
```

### 2.3 Literals

Numeric literals are exact decimals until they're given a type. The compiler scales them and
rejects any value that doesn't fit:

```moonshot
let h: Altitude = 15_000.0 m;     // stored as 15000 / 2^24
let r: Rate     = -1.0 m/s;
let bad: Rate   = 600.0 m/s;      // error: 600 m/s does not fit sp<B9, m/s> (max 511.97)
```

Durations have suffixes `cs`, `s` and `ms`. `2s` is 200 centiseconds. A duration that isn't a whole
number of centiseconds is an error.

### 2.4 Conversions

- **Implicit conversion** is allowed only when the range can't be lost: `sp<B9>` to `sp<B12>`, or
  `sp` to `dp` of the same or larger scale. Low-order bits may be lost (fixed point is like that).
  A lint, off by default, flags precision loss.
- **`x as T`** is needed whenever range could be lost. It's checked at runtime: a value that doesn't
  fit raises the overflow alarm (section 10). It's free when the compiler can prove the value fits.
- Units never convert implicitly. `x as dp<B24, ft>` is a unit error. Write
  `$units::m_to_ft(x)` or multiply by a typed constant.
- `as` may drop a unit, as in `t as int`, where the target is unitless and the scale holds the
  range. It never changes one unit into another.

## 3. Arithmetic and safety

### 3.1 Result types

| Expression | Result |
|---|---|
| `a + b`, `a - b` | operands must have the same unit. The result scale is the larger of the two. The compiler shifts the other operand. |
| `a * b` | `sp<Ba>*sp<Bb>` gives `dp<B(a+b)>`. The AGC's `MP` produces a double-length product, so this is free. Units multiply. |
| `a / b` | scale `B(a−b)`. Units divide. |
| `-a`, `abs(a)` | the same type. `-a` is a ones' complement `CS`, which can't overflow. |
| `a < b` and friends | `bool`. Operands must have the same unit. `−0` and `+0` compare equal. |
| `vec * dp`, `dot`, `cross`, `unit`, `mat * vec` | interpretive operations (section 3.4) |

### 3.2 Checked by default

Each of these raises the overflow alarm `ALM_OVERFLOW` unless the compiler proves it can't happen:

- **Overflow of `+` and `-`.** It's detected with `TS`, which skips the next instruction when A
  holds an overflow. That costs one extra word and no time on the fast path.
- **Division where |dividend| ≥ |divisor|** after scaling. The AGC's `DV` silently returns garbage
  in this case. The compiler checks the magnitudes before the `DV`.
- **Division by zero** (±0).
- **Narrowing `as`** that loses range.

Unchecked forms are explicit: `wrapping_add(a, b)`, `saturating_add(a, b)` and
`saturating_sub(a, b)`. The saturating forms are the normal choice for control laws and match what
Luminary's DAP does by hand. `saturate(x, to: T)` converts to `T`, clamping to its range.
`clamp(x, lo: a, hi: b)` clamps to explicit bounds and has the type of `a` and `b`.

The compiler tracks value ranges: literals, the declared ranges of `[values]`, `clamp(x, lo, hi)`
results, and comparisons in `if` conditions. It omits checks it can prove unnecessary, so safety
doesn't cost fixed memory where it isn't needed. A check that the compiler can prove always fails
is a compile error.

### 3.3 Minus zero

Ones' complement has a −0. All comparisons treat ±0 as equal. `x == 0` is true for both. Values
read from hardware are normalised to +0 when stored. Code can still see −0 through `@asm`.

### 3.4 Vector and double-precision math

Expressions over `dp`, `vec` and `mat` compile to Luminary's interpreter: `TC INTPRET`, packed
opcode pairs, `STORE`/`STODL`, the push-down list and `EXIT`. Scalar `sp` and `int` stay in basic
instructions. The developer doesn't choose; the compiler does. Interpreter code runs only inside
a job that has a VAC area (section 8). Using it in a `task` is a compile error.

```moonshot
let g: vec<dp<B2, m/s2>> = unit(r) * -GM_MOON / dot(r, r);
```

## 4. Control flow

```moonshot
if h < 150.0 m { … } else if h < 1_000.0 m { … } else { … }

match mode {
    Mode::Auto     => …,
    Mode::Attitude => …,
}                                  // must be exhaustive

for i in 0..3 { … }                // the bound must be a compile-time constant

while not converged bound 8 { … }  // bound required: at most 8 iterations,
                                   // then ALM_LOOP_BOUND (section 10)
```

- `while` must declare a `bound N` unless the body contains a `yield` (section 7). A job loop that
  suspends can run forever; a loop that doesn't suspend can't.
- There's no `break`-with-value, no early `return` from a state, and no `goto` inside a `sub`.
- There's no recursion, direct or mutual. It's already rejected today.

## 5. Subroutines

```moonshot
sub clamp_rate(r: Rate, limit: Rate) -> Rate {
    if r > limit { return limit; }
    if r < -limit { return -limit; }
    return r;
}
```

- Arguments are named at the call site: `clamp_rate(r: x, limit: 3.0 m/s)`. Order doesn't matter.
  Every argument is required. Evaluation is left to right as written, and all arguments are
  evaluated before the call. That's already true today.
- A `sub` runs to completion. It can't `yield`, `checkpoint` or `goto`.
- A `sub`'s workspace (return address, parameters, locals and temporaries) is static erasable.
  **The compiler makes one copy per priority context that can reach the sub** (section 8.4), so a
  sub called from a job and from a task can't corrupt itself. Copies that can never be live
  together share memory (section 11).
- `sub` bodies are idempotent-agnostic. Restart safety is handled at the state level (section 6.4).

## 6. States, values and restarts

A state is a restartable step of a job. It's the language's unit of "what survives a restart".

```moonshot
state countdown (from: int) [
    remaining: int = from,       // initialised from the parameter
    ticks:     int = 0,          // initialised from nothing in particular
] {
    …
}
```

### 6.1 The four rules

1. **Parameters are the message and `[values]` is the memory.** Parameters can be read only in
   the `[values]` initialisers. The body reads and writes values and its own `let` locals.
   `[remaining]` is shorthand for `[remaining: T = remaining]`, keeping a parameter of the same
   name and type.
2. **Initialisers run on `goto` entry, never on restart.** A restart resumes the body at its most
   recent checkpoint (section 7) with the values as they were committed there.
3. **Changes to values are transactional between checkpoints.** The body works on a working
   copy of the values it assigns. Its changes are committed at the next checkpoint: a `yield`, a
   `checkpoint`, a `goto` or `done`. A restart throws away uncommitted changes. That makes
   `samples = samples + 1` safe: a restart can't apply it twice. Writes to `shared protected` data
   from a state body (section 8.3) are committed the same way. The compiler gives a working copy
   only to values the body actually assigns.
4. **Every commit, `goto` included, is journaled.** `goto S(args)` lowers to:
   1. **Stage.** Evaluate the arguments, then every initialiser of S, into the job's staging area.
      This step may read the current state's values freely, so `goto countdown(from: remaining - 1)`
      is fine. It's interruptible, and a restart here just resumes the old state.
   2. **Commit.** `INHINT`. Set the group's *commit-pending* word. Copy staging into the values.
      `PHASCHNG` to (job group, S's entry phase). Clear commit-pending. `RELINT`.
   3. **Enter.** Jump to S's body.

   GOJAM ignores `INHINT`, so a restart can land in the middle of the copy. The restart path checks
   each group's commit-pending word first. If it's set, the staging area is complete (it was
   filled before the word was set). The restart path redoes the copy and the `PHASCHNG`, which are
   both idempotent, and only then restarts the group. A restart therefore sees either the old state
   whole or the new state whole. This is a write-ahead journal with a log of one entry. It costs
   one word per restart group plus the staging area, which the job's states share.

### 6.2 Values are typed, ranged and initialised

Every value has a declared type and an initialiser. A value is definitely initialised on entry, so
reading one is always safe. Values carry their type's range into the range analysis of section 3.2.

### 6.3 Ending

- `goto S(…)` moves to another state of the same job, or to the same state.
- `done` ends the job (`ENDOFJOB`). Its restart group goes inactive and its values' memory can be
  reused.
- A state body that reaches its end without `goto` or `done` is a compile error.

### 6.4 Effects between checkpoints

After a restart, code runs again from the last checkpoint. Reads and computations re-running is
harmless. Some effects aren't harmless when repeated: scheduling a waitlist task, starting a job,
or issuing a one-shot hardware command. Runtime functions are declared with an effect class:

- `idempotent`: safe to repeat, such as setting the throttle to an absolute value or updating a
  display.
- `once`: must not repeat, such as `$waitlist::schedule`, `start job`, or firing a pyro.

**A `once` effect must be followed immediately by a checkpoint, or be the last thing before a
`goto`.** The compiler enforces this. It's the discipline Luminary kept by hand around `WAITLIST`
calls and `PHASCHNG`.

This narrows the window to a few instructions. It can't close it: an effect on the outside world
can't be part of an erasable commit. A restart between the effect and its checkpoint repeats it.
So `once` effects in the runtime are designed to tolerate a rare repeat. For example,
`$waitlist::schedule` replaces a pending entry for the same task rather than adding a second one.
The language guarantees the repeat is at most one, and only after a restart.

## 7. Suspension: `yield` and `checkpoint`

### 7.1 `yield`

`yield` suspends the current job until something happens:

```moonshot
yield after 2s;                         // timer (Waitlist)
let key = yield $dsky::flash(verb: 99, noun: N62);   // crew response (pinball)
yield until landing_radar_valid;        // a flag, re-checked on each wakeup
```

`yield` may appear anywhere in a state body, including inside `if`, `match` and loops, but never in
a `sub` or a `task`. The compiler **splits the state at each yield** into internal phases:

- Each `yield` becomes a checkpoint: a new restart phase of the same group.
- Each `let` local that's live across the yield is promoted into a hidden extension of the state's
  `[values]`, written with the same two-phase commit before the phase change.
- On wakeup, or on restart while suspended, the job resumes after the yield with its promoted locals
  restored.

This is a normal state machine. The compiler writes the extra states. Section 16.3 shows a source
state and what it splits into.

What wakes a suspended job:

| Form | Lowering |
|---|---|
| `yield after d` | `WAITLIST` a task for `d` that wakes the job (`JOBWAKE`), then `JOBSLEEP` |
| `yield $dsky::flash(…)` | pinball's flash-and-wait (`GOFLASH`/`GOFLASHR` style). Resumes with `Key::Proceed`, `Key::Enter`, or `Key::Terminate` |
| `yield until f` | sleep. Whoever sets `f` with `signal f` wakes waiting jobs |
| `yield at t` | like `yield after`, with the delay computed from an absolute `time`. A deadline in the past wakes at once. |

### 7.2 `checkpoint`

`checkpoint;` is a `yield` that doesn't suspend. It records a restart point in the middle of a long
computation, so a restart doesn't repeat the expensive part. It also satisfies the "a `once` effect
needs a checkpoint" rule of section 6.4.

## 8. Jobs, tasks and shared data

### 8.1 Jobs

A job is a state machine run by the Executive. It's a Luminary job, with a priority and a restart
group.

```moonshot
job rod_guidance {
    priority: 20,
    group:    3,             // restart group; the compiler assigns phases
    start:    rod_init,      // the first state
    on_error: restart,       // section 10
}
```

- A job is a singleton. `start rod_guidance` creates it (`NOVAC`, or `FINDVAC` when it uses
  interpretive math; the compiler infers which). Starting a job that's already running raises
  `ALM_JOB_RUNNING`. Overload is an alarm, not silent duplication.
- Jobs at the same priority run in FIFO order. A higher-priority job pre-empts at the next Executive
  check (`CHANG1`/`PRIOCHNG`). In Luminary that's after the current job ends, sleeps, or hits a
  priority check. Moonshot inserts `$exec::check` calls (`CCSHOLE`-style priority checks) at
  `yield`, `checkpoint`, and at loop back-edges in long jobs, according to the timing analysis.

### 8.2 Tasks

A task is a Waitlist task. It runs at interrupt level (T3RUPT), with interrupts inhibited, and must
be short.

```moonshot
@budget(300 mct)            // the compiler proves the worst case is under this
task read_radar() {
    altitude_raw = $lr::read_altitude();
    $waitlist::schedule(task: read_radar, after: 100ms);
}
```

Compile-time restrictions on a task:
- no `yield`, `checkpoint`, `goto`, or interpretive math (`dp`/`vec` expressions);
- every loop needs a constant bound;
- worst-case time within its `@budget`, or a default of 1 ms (about 85 MCT) if none is given;
- it may `start` a job, `signal` a flag, `schedule` a task, and write shared data.

Recurring tasks reschedule themselves, as Luminary's do. `@period(2s)` on a task is sugar for
"reschedule at the end" plus a declared period for the load analysis.

### 8.3 Shared data

Data shared between jobs and tasks is declared at module level:

```moonshot
shared altitude_raw: dp<B24, m> = 0.0 m;
shared rod_clicks:   int        = 0;
```

- A shared value has a single writer context by default. A second writer at a different priority is
  a compile error, unless every write is inside `atomic { }`.
- **Any read of a multi-word shared value from a context that can be interrupted by its writer must
  be inside `atomic { }`.** Otherwise a `dp` can be torn, with the high word old and the low word
  new. This was a real AGC hazard.
- `atomic { … }` lowers to `INHINT … RELINT`. It must be bounded and short (a default budget of
  100 MCT). It can't call subs that contain loops.
- Shared values aren't restart-protected unless they're declared `shared protected`. Then the
  restart path leaves them alone, which is the default for erasable anyway, and they're excluded
  from memory overlap.

### 8.4 Priority contexts

The compiler computes, for every `sub`, which contexts can reach it: each job, each task (all
tasks share the interrupt context, since they can't pre-empt each other), and the restart path.
It gives the sub one workspace copy per context. That's what makes static workspaces safe with
concurrency.

## 9. Programs, nouns and verbs (the DSKY)

### 9.1 Programs (major modes)

```moonshot
program P66 "rate of descent" {
    start: [rod_guidance],
    tasks: [read_radar],
    @load_limit(85%),
}
```

- A program is selected with `V37 E 66 E`, or from code with `change_program(P66)`, which is how
  Luminary moves from P63 to P64 automatically.
- Entering a program starts its jobs and tasks. **Leaving it stops all of them** (the runtime
  enforces this). So the compiler may overlap the memory of jobs in different programs.
- The current program shows in the PROG display.

### 9.2 Nouns

A noun is a display or load descriptor: which values appear in R1 to R3, and how they're formatted.

```moonshot
noun N60 {
    r1: horizontal_velocity as display(fmt: "xxxx.x", unit: ft/s),
    r2: altitude_rate       as display(fmt: "xxxx.x", unit: ft/s),
    r3: altitude            as display(fmt: "xxxxx",  unit: ft),
}
```

The compiler generates Luminary's noun tables (the scale and format codes pinball reads). It also
converts units for display: the crew saw feet, the guidance works in metres. A noun names shared
or protected values, so it can be shown at any time.

### 9.3 Verbs

The standard verbs (V06 display, V16 monitor, V21 to V25 load, V37 change program and so on) come
from pinball. Programs define extended verbs:

```moonshot
verb V58 "enable/disable R2 radar" {
    toggle radar_r2_enabled;
}
```

An extended verb body is a short routine: no `yield`, bounded, like a task.

### 9.4 Crew dialogue

Flashing a verb and noun and waiting for a response is a `yield` (section 7.1). It's
restart-protected like any other, so a restart in the middle of a dialogue re-flashes the same
request:

```moonshot
match yield $dsky::flash(verb: 99, noun: N62) {     // "please enable engine"
    Key::Proceed   => goto ignite(),
    Key::Terminate => done,
    Key::Enter     => goto ask_enable(),
}
```

## 10. Alarms and error policy

### 10.1 Raising

```moonshot
alarm(ALM_RADAR_DATA_BAD);              // record, light PROG, continue
check(h > 0.0 m, alarm: ALM_NEG_ALT);   // alarm if the condition is false
```

Alarm codes are octal constants, as on the DSKY (V05 N09 shows the last three). The runtime raises
the Executive overloads 1201 and 1202 itself.

### 10.2 Policy

A failed safety check (overflow, a division guard, a loop bound, a narrowing `as`, `check`) is
handled according to the policy of the job it happens in:

| `on_error` | Lowering | Effect |
|---|---|---|
| `restart` | `BAILOUT` | software restart: every active group resumes from its last checkpoint. That's what happened at the 1202s on Apollo 11. |
| `abort` | `POODOO` | terminate the program's jobs and go to P00, with the alarm on the PROG light |
| `continue` | `ALARM` | record the alarm and continue with a defined substitute value (saturated result, zero quotient) |

A task uses the policy of the program it belongs to. `restart` is the default, because it's the
one Luminary relied on. `continue` must be chosen explicitly, job by job.

### 10.3 Restart loop protection

If the same group restarts more than N times in a window, the runtime escalates to `abort`, so a
deterministic bug can't loop forever. N is a runtime setting.

## 11. Memory model

| Class | Lives in | Lifetime | Overlap |
|---|---|---|---|
| Constants, code, noun tables | fixed memory (36 banks) | forever | none |
| `shared protected` | unswitched erasable when possible | forever | none |
| `shared` | erasable | while its program is selected | across programs |
| Job values (all states of one job, plus yield-promoted locals) | erasable | while the job runs | **a union across the job's states**; overlap across programs |
| Staging temporaries for `goto` | erasable | the duration of one `goto` | shared by every state of the job |
| `sub` workspaces | erasable, one copy per context | the duration of a call | **overlaid by call graph** |
| Runtime (core sets, VAC areas, restart words, pinball) | fixed erasable layout | forever | none |

- A job's states are never live together, so they share one region sized to the largest state.
  The `goto` staging area is what makes this safe: the new state's values are computed before the
  old ones are overwritten.
- Two `sub` workspace copies can share memory when their call graphs show they're never active
  together in the same context.
- Code placement, cross-bank calls (`BANKCALL`/`POSTJUMP`), and `EBANK=` settings are entirely the
  compiler's job. The developer never writes them.
- Every build writes a **memory report**: fixed words per bank, erasable by class, and the overlap
  savings. A build that doesn't fit fails with the largest contributors listed.

## 12. Timing and load analysis

Static analysis answers "is there time?", with annotations where the compiler can't know.

### 12.1 What the compiler counts

- Every basic instruction has a fixed cost in memory cycle times (MCT, 11.72 µs). Every interpreter
  operation has a cost measured once from Luminary's interpreter and stored in a table.
- Worst-case execution time (WCET) is computed per path: for every task; for every job segment
  between two suspension points; for every `atomic` block; and for every interrupt handler in the
  runtime.
- Loop bounds come from `for` ranges and `while … bound N`.

### 12.2 Annotations

| Annotation | On | Meaning |
|---|---|---|
| `@budget(t)` | task, sub, `atomic`, job segment | WCET must be ≤ t (in `mct`, `ms`, `cs`). An error if it's exceeded. |
| `@period(t)` | task, job | the activation period, for the load analysis |
| `@deadline(t)` | job | from activation to the next suspension must finish within t, including pre-emption by higher priorities |
| `@load_limit(p)` | program | the total CPU load must be ≤ p |
| `@background(p)` | program | load the program can't see, such as cycle stealing by PIPA and CDU counter increments, the DAP when it's owned by the runtime, and the downlink |

### 12.3 The load check

For each program, the compiler adds up WCET / period across all its periodic tasks and jobs, the
runtime's interrupt handlers, and `@background`, then compares the sum with `@load_limit`. For
deadlines it does a standard response-time analysis over the priorities. The report shows the
margin per program. With a 10% margin, the 1202 situation on Apollo 11 (radar cycle stealing that
nobody planned for) would have shown up as "load 103%" at compile time, provided the background
was declared honestly.

### 12.4 Checking the analysis

WCET is conservative, and any analysis can be wrong. The test harness measures real cycle counts
on yaAGC for each task and segment, and fails if a measurement exceeds the static bound. The
analysis is never trusted alone.

## 13. Hardware access and `@asm`

- Hardware is reached through typed runtime modules: `$imu`, `$pipa`, `$lr` (landing radar),
  `$dps` (descent engine), `$rcs`, `$dsky` and `$clock`. They wrap counters such as `THRUST`,
  `CDUX` and `PIPAX`, and the I/O channels (`CHAN11`, `CHAN13` and others). They return scaled,
  typed values, for example `$lr::read_altitude() -> dp<B24, m>`, and declare their effect class
  and cost.
- `@asm` stays available for the runtime and for experiments, but it's unsafe:

  ```moonshot
  @asm unsafe(writes: [KEY], clobbers: [A, L]) {
      CAE  p
      XCH  KEY
  }
  ```

  Inside `@asm`, nothing is checked. The block must declare what it writes and clobbers. Writing
  anything undeclared is the author's problem. Each block needs a `@budget` before it can be used
  in a task. The current single-instruction `@asm INSTR (operand)` form becomes this block form.

## 14. Lowering summary

| Construct | AGC / Luminary mechanism |
|---|---|
| `sp`, `dp` arithmetic | `AD`, `SU`, `MP`, `DV`, `DAS`, `DCA`, `TS` overflow skip |
| `vec`, `mat`, `dp` expressions | interpretive code: `TC INTPRET`, `VXM`, `MXV`, `DOT`, `UNIT`, `VXSC`, `STORE`, `EXIT` |
| `state` | one restart phase per entry and per checkpoint, in the job's group. Restart table entries point at the body, not the initialisers. |
| `goto` | staging, then `INHINT`, copy, `PHASCHNG`, `RELINT`, `TCF` |
| `yield after` | `WAITLIST` a wake task, then `JOBSLEEP`; the task does `JOBWAKE` |
| `yield $dsky::flash` | pinball flash-and-wait |
| `done` | `ENDOFJOB` and deactivating the group's phase |
| `job` / `start` | `NOVAC` / `FINDVAC` with the priority, and a restart table entry |
| `task` / `schedule` | `WAITLIST` / `LONGCALL`, `TASKOVER` |
| `atomic` | `INHINT` … `RELINT` |
| `program` | a major mode: `V37` dispatch, PROG display, starting and stopping jobs |
| `noun`, `verb` | pinball noun tables and the extended-verb dispatch |
| `alarm`, policies | `ALARM`, `BAILOUT`, `POODOO` |
| Cross-bank call | `BANKCALL` / `POSTJUMP`, chosen by the placement pass |

## 15. Implementation status and order of work

Today the compiler has: `state` and `sub` bodies, `let`, `+`, named-argument calls, `return`,
`$tests::`, single-instruction `@asm`, and the type `WORD`. It checks for recursion, unknown,
duplicate and missing arguments, a missing or duplicate `main`, and the literal range. `prog`,
`inc` and `[values]` parse but are ignored or unimplemented.

Order of work. Each step lands with test programs (`// expect:` headers, run on yaAGC).

1. **An expression IR and control flow:** comparisons, `-`, `if`, `match`, `for`, bounded `while`.
   Every later step needs the IR.
2. **Types and checked arithmetic:** `sp`/`dp` with scales, units, literals, conversions, the
   overflow checks and the range analysis.
3. **States properly:** `[values]`, `goto` with the two-phase commit, `done`, and restart phases.
   The harness gains **restart tests** (section 16.6): force a GOJAM at chosen points in yaAGC and
   check that the program resumes correctly.
4. **A first real measurement:** port one Luminary routine, such as the P66 rate-of-descent loop,
   and compare its fixed-memory size and cycle count with the original on the same inputs.
5. **The runtime from Luminary:** the Executive, Waitlist, restart and alarms. Then `job`, `task`,
   `yield`, `checkpoint`, `shared`, `atomic`, and per-context workspace copies.
6. **The interpreter:** `vec`/`mat`/`dp` lowering onto Luminary's interpreter.
7. **The DSKY:** `program`, `noun`, `verb`, pinball, flash dialogues.
8. **Memory overlap, code banking, and the memory and timing reports.**

## 16. Complete examples

All in the proposed syntax. Runtime functions used: `$dsky::show`, `$dsky::flash`, `$lr::*`,
`$dps::*`, `$pipa::*`, `$clock::now`, `$waitlist::schedule` and `$tests::exit_with`. Their
signatures are given where they're first used.

### 16.1 Types, checked arithmetic and control flow

```moonshot
// A pure calculation: scales and units are checked, and overflow is impossible or alarmed.

type Altitude = dp<B24, m>;
type Rate     = sp<B9, m/s>;
type Seconds  = sp<B14, s>;

const MAX_DESCENT: Rate = 30.0 m/s;

// Time to reach the ground at the current rate, saturated to 16383 s.
sub time_to_ground(h: Altitude, hdot: Rate) -> Seconds {
    if hdot >= 0.0 m/s {
        return 16_383.0 s;                     // climbing or level: "never"
    }
    // dp<B24, m> / sp<B9, m/s> gives B15 s. Narrowing to B14 can overflow, so
    // saturate explicitly rather than alarm.
    let t = h / -hdot;                         // DV guard inserted (section 3.2)
    return saturate(t, to: Seconds);
}

sub classify(h: Altitude) -> Phase {
    if h > 2_000.0 m       { return Phase::Braking; }
    else if h > 150.0 m    { return Phase::Approach; }
    else                   { return Phase::Terminal; }
}

enum Phase { Braking, Approach, Terminal }

state main () [] {
    let t = time_to_ground(h: 1_200.0 m, hdot: -20.0 m/s);   // 60 s
    let p = classify(h: 1_200.0 m);
    match p {
        Phase::Approach => $tests::exit_with(value: t as int),
        _               => $tests::exit_with(value: -1),
    }
    done;
}

// expect: ASSRTVAL = 60
```

Compile errors these rules produce (illustrative diagnostics):

```moonshot
let a: Altitude = 100.0 m;
let r: Rate = 2.0 m/s;
let x = a + r;
//      ^^^^^ error: cannot add m and m/s

let y: Rate = a as Rate;
//            ^^^^^^^^^ error: unit mismatch: m vs m/s

let z: sp<B9, m/s> = r + r;
//                   ^^^^^ ok, but r has no known range, so the compiler
//                         inserts an overflow check (a TS skip) here.

while true { $dsky::show(noun: N60); }
// error: unbounded loop with no yield. Add `bound N` or a `yield`.
```

### 16.2 States: values, self-goto and done

```moonshot
// Count down on the DSKY once a second, then finish.
//   - `from` is a parameter: readable only in the initialisers.
//   - `remaining` is initialised from it. `tick_at` comes from no parameter: it's computed
//     fresh on every entry, which is what a self-goto wants here.
//   - The state goes to itself: the old values are read during staging, then replaced.

shared protected display_value: int = 0;

noun N91 { r1: display_value as display(fmt: "xxxxx") }

state start_countdown () [] {
    $dsky::show(verb: 16, noun: N91);       // monitor N91 once; idempotent
    goto countdown(from: 10);
}

state countdown (from: int) [
    remaining: int  = from,
    tick_at:   time = $clock::now() + 1s,   // $clock::now() -> time
] {
    display_value = remaining;              // committed at the next checkpoint (rule 3)
    if remaining == 0 {
        done;
    }
    yield at tick_at;                       // a fixed deadline: restarts don't stretch the second
    goto countdown(from: remaining - 1);    // range analysis: remaining > 0 here, so no check
}

job counter { priority: 10, group: 4, start: start_countdown(), on_error: abort }
```

On a restart while suspended at the `yield`, the job resumes after the yield with `remaining` and
`tick_at` intact. The display isn't re-requested, and the count doesn't skip or repeat. On a
restart during the `goto` staging, it resumes after the yield again and re-runs the `goto`. A
restart during the commit is covered by rule 4. If `remaining` were a counter that the body
incremented, rule 3 would stop a restart applying the increment twice.

### 16.3 What `yield` splits into

Source:

```moonshot
state settle () [ samples: int = 0 ] {
    let start = $clock::now();            // $clock::now() -> time
    yield after 50ms;
    let elapsed = $clock::now() - start;  // `start` is live across the yield
    samples = samples + 1;
    if samples < 4 { goto settle(); }
    done;
}
```

What the compiler builds (not written by hand; shown for the semantics):

```moonshot
state settle () [
    samples: int  = 0,
    __start: time = 0cs,                  // promoted: live across the yield
] {
    __start = $clock::now();
    // phase settle.1 committed here: __start written, then PHASCHNG
    $wake_me(after: 50ms);  sleep;        // WAITLIST + JOBSLEEP
    // ── restart resumes here (phase settle.1) ──
    let elapsed = $clock::now() - __start;
    samples = samples + 1;
    if samples < 4 { goto settle(); }     // re-runs the initialisers: samples is reset to 0!
    done;
}
```

Note that `goto settle()` re-runs the initialisers, so `samples` would reset to 0 and the loop would
never end. The compiler catches this: **a self-`goto` that doesn't pass or keep a value that the
loop condition depends on is a warning.** The correct version keeps it:

```moonshot
state settle (n: int) [ samples: int = n ] {
    …
    if samples < 4 { goto settle(n: samples + 1); }
    done;
}
```

### 16.4 Jobs, tasks, shared data and atomic

```moonshot
// A task samples the accelerometers every 2 s and starts a job to process them.

shared delta_v:  vec<dp<B7, m/s>> = [0.0, 0.0, 0.0] m/s;   // written by the task
shared velocity: vec<dp<B7, m/s>> = [0.0, 0.0, 0.0] m/s;   // written by the job

@period(2s)
@budget(200 mct)
task read_accs() {
    delta_v = $pipa::read_and_zero();      // -> vec<dp<B7, m/s>>; `once` effect,
                                           // fine: tasks aren't restart-resumed
    start servicer;                        // alarm ALM_JOB_RUNNING if the last one is still going
}

job servicer { priority: 20, group: 2, start: integrate, on_error: restart }

@deadline(1500ms)
state integrate () [] {
    let dv = atomic { delta_v };           // 6 words: must not tear against read_accs
    let g  = $nav::gravity(at: $nav::position());          // interpretive math → FINDVAC
    velocity = velocity + dv + g * 2s;
    checkpoint;                            // the expensive part is done; don't repeat it
    $dsky::refresh();                      // idempotent
    done;
}
```

Compile-time results for this example would include:
- `servicer` uses `vec` math, so it's started with `FINDVAC` and needs a VAC area.
- `$nav::gravity`'s workspace gets one copy (only `servicer` reaches it).
- Reading `delta_v` without `atomic` would be an error: `read_accs` is a task (interrupt level), so
  it can interrupt `servicer` in the middle of a 6-word read.
- The load line: `read_accs` 200 MCT / 2 s, plus `servicer` WCET / 2 s, is added to the program's
  total.

### 16.5 A small P66: rate of descent, crew input, throttle

```moonshot
// P66 holds a commanded descent rate. Each click of the ROD switch changes it by 1 ft/s.
// The throttle is commanded from the error between commanded and measured rate.
// Illustrative guidance: the real P66 law has more terms.

type Rate   = sp<B9, m/s>;
type Accel  = sp<B4, m/s2>;
type Thrust = sp<B14, N>;

const CLICK:     Rate   = 0.3048 m/s;         // 1 ft/s
const TAU:       sp<B4, s> = 1.5 s;           // response time constant
const THR_MIN:   Thrust = 4_700.0 N;          // about 10% DPS
const THR_MAX:   Thrust = 16_000.0 N;         // about 60% DPS, the throttle region

shared rod_clicks:   int  = 0;                // written by the ROD switch task only
shared altitude_rate: Rate = 0.0 m/s;         // written by read_radar only
shared radar_ok:      flag = false;

noun N60 {
    r2: altitude_rate as display(fmt: "xxxx.x", unit: ft/s),
}

// ── Interrupt level ─────────────────────────────────────────────────────────

@period(100ms)
@budget(150 mct)
task read_radar() {
    match $lr::read_velocity_z() {             // -> Option<Rate>; idempotent read
        Some(v) => { altitude_rate = v; radar_ok = true; }
        None    => { radar_ok = false; }
    }
}

@budget(60 mct)
task rod_switch() {                            // scheduled by the runtime on a switch change
    rod_clicks = saturating_add(rod_clicks, $lm::rod_switch_delta());   // ±1
}

// ── Guidance job ────────────────────────────────────────────────────────────

job rod_guidance { priority: 22, group: 3, start: rod_hold(rate: -1.0 m/s, seen: 0), on_error: restart }

state rod_hold (rate: Rate, seen: int) [
    commanded: Rate = rate,
    clicks_seen: int = seen,
] {
    // Apply new switch clicks since the last cycle.
    let clicks = atomic { rod_clicks };        // 1 word: atomic not required, harmless
    let new_clicks = clicks - clicks_seen;
    let cmd = clamp(commanded + CLICK * new_clicks, lo: -10.0 m/s, hi: 1.0 m/s);

    if not radar_ok {
        alarm(ALM_RADAR_DATA_BAD);             // record, keep flying on the last command
    }

    // a = (cmd - measured) / tau + g;  thrust = mass × a
    let err: Rate  = saturating_sub(cmd, altitude_rate);
    let a:   Accel = err / TAU + $nav::lunar_g();        // division guarded: TAU ≠ 0, proved
    let thr = clamp(($nav::mass() * a) as Thrust, lo: THR_MIN, hi: THR_MAX);
    $dps::set_thrust(value: thr);              // idempotent: absolute command

    yield after 200ms;
    goto rod_hold(rate: cmd, seen: clicks);
}

program P66 "rate of descent" {
    start: [rod_guidance],
    tasks: [read_radar, rod_switch],
    @load_limit(85%),
    @background(15%),                          // counter increments, DAP, downlink
}
```

What the compiler checks in this program:
- Every quantity's unit: `CLICK * new_clicks` is m/s, `err / TAU` is m/s², `mass * a` is N.
- `clamp` gives the range analysis exact bounds, so the `as Thrust` narrowing needs no runtime
  check.
- `rod_clicks` has one writer (`rod_switch`), and it's one word, so the job can read it without
  tearing.
- `read_radar` and `rod_switch` fit their budgets. `rod_hold`'s segment between yields gets a WCET.
  The program's load is (150 MCT / 100 ms) + (60 MCT per switch event, declared worst-case rate)
  + (`rod_hold` WCET / 200 ms) + runtime interrupts + 15%, checked against 85%.
- A restart while sleeping resumes after the `yield` with the values `commanded` and `clicks_seen`
  and the promoted locals `cmd` and `clicks`. The throttle command is re-issued, which is safe
  because it's idempotent.

### 16.6 Testing restarts

Test programs gain a header that forces a hardware restart (GOJAM) at a named point, through the
yaAGC debugger, and then checks the final values:

```moonshot
// expect: ASSRTVAL = 10
// restart-at: countdown.yield#1, hit 3    # GOJAM the third time the job sleeps at the yield
// restart-at: countdown.body,    hit 5    # and just after the fifth increment, before it commits
// restart-at: countdown.commit,  hit 7    # and in the middle of the seventh goto's commit

shared protected ticks_seen: int = 0;

state countdown (from: int) [ remaining: int = from ] {
    ticks_seen = ticks_seen + 1;               // transactional (rule 3)
    if remaining == 0 {
        $tests::exit_with(value: ticks_seen - 1);
        done;
    }
    yield after 10ms;
    goto countdown(from: remaining - 1);
}

job t { priority: 10, group: 4, start: countdown(from: 10), on_error: restart }
```

The body is entered 11 times (for `remaining` = 10 down to 0), so the right answer is 10 whatever
the restarts did. Each restart point exercises a different rule:
- At the yield: resuming after a checkpoint (rule 2).
- After the uncommitted increment: discarding the working copy (rule 3). Without rule 3 the test
  reads 11.
- In the middle of the commit: the journal roll-forward (rule 4).

The harness gets the addresses of the named points from the compiler's listing.

### 16.7 What one `goto` becomes

`goto countdown(from: remaining - 1)` from 16.2, in the generated assembly. The phase parameter word,
the labels and the omitted `tick_at` initialiser (a double-precision add) are illustrative.

```
                # 1. stage (interruptible; may read the old values)
                CA      CDWN.REMAINING
                AD      NEGONE
                TS      G4.STAGE+0             # TS skips the next instruction on overflow
                TCF     +2                     # no overflow: continue
                TC      ALM.OVERFLOW           # dropped: range analysis proves remaining > 0
                ...                            # tick_at = now + 1s  ->  G4.STAGE+1, +2

                # 2. commit (journaled)
                INHINT
                CAF     CDWN.COMMIT            # what to copy and which phase to set
                TS      G4.PENDING             # from here, a restart rolls the commit forward
                CA      G4.STAGE+0
                TS      CDWN.REMAINING
                DCA     G4.STAGE+1             # two-word load into A and L
                DXCH    CDWN.TICKAT
                TC      PHASCHNG
                OCT     04024                  # group 4, phase 2 = countdown entry
                CAF     ZERO
                TS      G4.PENDING             # commit done
                RELINT

                # 3. enter the body
                TCF     CDWN.BODY
```

The restart table entry for (group 4, phase 2) points at `CDWN.BODY`, not at the staging code, so
a restart never re-runs the initialisers (rule 2). On restart, before anything else, the runtime
checks `G4.PENDING`. If it's set, the runtime redoes the copy and the `PHASCHNG` that
`CDWN.COMMIT` describes, then restarts group 4 at its new phase (rule 4).

## 17. Open questions

1. **Values on self-`goto`.** Section 16.3 shows the trap: a self-`goto` re-runs every initialiser,
   so a counter declared `[n: int = 0]` resets. Two possible fixes:
   - keep the rule and warn (as above), so counters pass themselves as parameters; or
   - allow `goto S(args) with [value: expr]`, which overrides chosen values for that one transition.
     It's explicit, but it's a second way to pass data. 16.5 passes `seen` as a parameter instead.
2. **Effect classes.** Are `idempotent` and `once` enough? Some effects are "safe to repeat
   once", such as re-issuing a radar read command.
3. **Interrupt-level DAP.** Luminary's DAP runs from T5RUPT, not the Waitlist. Should Moonshot
   express it as a third kind (`rupt T5`), or leave it inside the runtime for now?
4. **How much of pinball is in the language.** Nouns and verbs as above, or a thinner layer over
   Luminary's own tables.
5. **Default error policy.** `restart` everywhere, or required on every job?
6. **Units in the type system.** A full unit algebra, or a fixed list (`m`, `s`, `cs`, `kg`, `N`,
   `rad`, and their products)?
7. **Exact loop-bound semantics.** Is an exceeded `bound` an alarm, or should `while … bound N`
   be required to prove the bound statically?
