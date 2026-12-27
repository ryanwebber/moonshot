# Moonshot language semantics (draft)

Status: **design draft, for discussion**. Almost nothing here is implemented yet. Today's compiler
handles `state` and `sub` bodies, `let`, `+`, named-argument calls, `return`, `$tests::` and `@asm`,
with one type, `WORD`. Section 15 lists what exists. The examples use the proposed syntax and won't
compile until the features they use land.

The goal is a language for writing an LM guidance computer program: P63 through P66 and the
routines under them. It runs on the real Block II AGC through yaYUL and yaAGC, alongside a runtime
adapted from Luminary (Executive, Waitlist, restart, interpreter, pinball). Every construct below
has a direct lowering to something the AGC and Luminary actually do. Section 14 maps them.

Claims about Luminary's internals marked *(to confirm)* come from memory. They need checking
against the Virtual AGC sources (pinned at tag 20221005) before anything is built on them.

## Contents

1. [Principles](#1-principles)
2. [Types and scaling](#2-types-and-scaling)
3. [Arithmetic and safety](#3-arithmetic-and-safety)
4. [Control flow and locals](#4-control-flow-and-locals)
5. [Subroutines and intrinsics](#5-subroutines-and-intrinsics)
6. [States, values and restarts](#6-states-values-and-restarts)
7. [Suspension: `yield` and `checkpoint`](#7-suspension-yield-and-checkpoint)
8. [Jobs, tasks and shared data](#8-jobs-tasks-and-shared-data)
9. [Programs, nouns and verbs (the DSKY)](#9-programs-nouns-and-verbs-the-dsky)
10. [Alarms and error policy](#10-alarms-and-error-policy)
11. [Memory model](#11-memory-model)
12. [Timing, load and capacity analysis](#12-timing-load-and-capacity-analysis)
13. [Hardware access and `@asm`](#13-hardware-access-and-asm)
14. [Lowering summary](#14-lowering-summary)
15. [Implementation status and order of work](#15-implementation-status-and-order-of-work)
16. [Complete examples](#16-complete-examples)
17. [Open questions](#17-open-questions)
18. [Appendix: runtime modules used in this document](#18-appendix-runtime-modules-used-in-this-document)

---

## 1. Principles

1. **Honest to the hardware.** There's no stack, no heap and no recursion. Memory is static and
   computed at compile time. A construct that can't be lowered to fixed AGC code and erasable
   memory doesn't belong in the language.
2. **Safe by default, unsafe by declaration.** Arithmetic is checked. Scales and units are
   checked. Shared data has one writer and atomic reads. Loops are bounded. Each relaxation is
   spelled out at the point of use (`wrapping_add`, `@asm unsafe`).
3. **Restarts are part of the language.** A program has to survive a hardware restart in the
   middle of anything, as Luminary did. States, values and checkpoints say what survives. The
   compiler generates the phase bookkeeping that Luminary's programmers wrote by hand.
4. **Static answers to "does it fit?"** The compiler reports fixed memory, erasable memory,
   worst-case time, CPU load and runtime capacity (job slots, Waitlist slots, restart groups). You
   don't find out by flying.
5. **Ergonomics that cost nothing at runtime.** Named arguments, type inference for locals, and
   `yield` in straight-line code are all resolved at compile time.

## 2. Types and scaling

### 2.1 Fixed point with the scale in the type

The AGC has no floating point. Every word holds a fraction strictly between −1 and +1: 14 bits
plus a sign, in ones' complement. To store a real quantity, the programmer picks a power of two,
2^k, and stores `value / 2^k`. This is "scaled B*k*" in Apollo programmers' notation: the binary
point sits *k* bits to the right of the word's leading bit. Luminary records the scale of every
variable in a comment ("SCALED B-7"). Moonshot makes it part of the type.

`B` followed by an integer is that scale, written `Bk`. `k` can be any integer, positive or
negative. **There is no fixed list.** Each quantity's scale is a design choice: large enough that
the value can't overflow, small enough to keep resolution.

| Type | Storage | Range | Resolution |
|---|---|---|---|
| `sp<Bk>` | 1 word | ±2^k (exclusive) | 2^k / 2^14 |
| `dp<Bk>` | 2 words | ±2^k (exclusive) | 2^k / 2^28 |

For example:

| Type | Range | Resolution |
|---|---|---|
| `sp<B0>` | ±1 | 1/16384 ≈ 0.00006 |
| `sp<B-3>` | ±1/8 | 1/131072 |
| `sp<B9, m/s>` | ±512 m/s | 1/32 m/s |
| `sp<B14>` = `int` | ±16384 | 1, so whole numbers |
| `sp<B16, N>` | ±65536 N | 4 N |
| `dp<B24, m>` | ±16,777 km | ≈ 0.06 m |
| `dp<B28, cs>` = `time` | ±31 days in centiseconds | 1 cs |

The other types:

| Type | Storage | Meaning |
|---|---|---|
| `vec<T>` | 3 or 6 words | a 3-vector of `sp` or `dp`. `vec<dp<Bk>>` is the interpreter's native vector. |
| `mat<dp<Bk>>` | 18 words | a 3×3 matrix of `dp` |
| `int` | 1 word | an alias for `sp<B14>`: whole numbers −16383 to 16383. This is today's `WORD`. |
| `bool` | 1 word | the result of comparisons. Only local variables and parameters can have this type. |
| `flag` | 1 bit | a stored boolean, packed into flagwords (section 8.3) |
| `enum E { … }` | 1 word | a closed set of named values |
| `time` | 2 words | an alias for `dp<B28, cs>`: mission time, as in TIME2/TIME1 |
| `Option<T>` | T plus 1 word | a value that may be missing, such as a stale radar reading. `match` must handle `None`. |

Declarations at module level (types, constants, subs, states, jobs, tasks) are order-independent.

### 2.2 Units

A type may carry a unit as a second parameter: `dp<B24, m>`, `sp<B9, m/s>`, `sp<B14, cs>`. Units
combine under `*` and `/`. They must match under `+`, `-` and comparison. A type with no unit is
dimensionless. Units are a compile-time check and generate no code. A conversion between units of
the same dimension (section 2.4) generates a multiply by a constant.

The dimensions and units are a fixed set for now (open question 6): length (`m`, `ft`), time
(`cs`, `ms`, `s`), mass (`kg`), force (`N`), angle (`rad`), and their products and quotients
(`m/s`, `m/s2`, `1/s`).

Type aliases keep signatures readable:

```moonshot
type Altitude  = dp<B24, m>;
type Rate      = sp<B9, m/s>;      // ±512 m/s, 1/32 m/s resolution
type Accel     = sp<B4, m/s2>;     // ±16 m/s², about 0.001 m/s² resolution
```

### 2.3 Literals

A numeric literal is an exact decimal until it gets a type. It gets its type from context: the
declared type of what it's assigned to, or the other operand of `+`, `-` or a comparison, or the
parameter it's passed to. In `*` and `/`, a literal with no type from context is given the smallest
single-precision scale that holds it.

The compiler rounds a literal to the nearest representable value. It rejects one that doesn't
fit, and warns when rounding changes the value by more than 0.1%.

```moonshot
let h: Altitude = 15_000.0 m;     // stored as 15000 / 2^24
let r: Rate     = -1.0 m/s;
let bad: Rate   = 600.0 m/s;      // error: 600 m/s does not fit sp<B9, m/s> (max 511.97)
let c: Rate     = 0.3048 m/s;     // warning: rounds to 0.3125 m/s (2.5% error); use a finer scale
```

Durations are written with `cs`, `ms` or `s`. Time units convert at compile time: in a `cs`
context, `2s` is 200 cs. A duration that doesn't land on a whole number of the target type's
resolution is an error.

### 2.4 Conversions

- **Implicit conversion** happens only when range can't be lost, for example `sp<B9>` to
  `sp<B12>`, or `sp` to `dp` of the same or a larger scale. Low-order bits may be lost; that's the
  nature of fixed point. A lint, off by default, flags precision loss.
- **`x as T`** is needed whenever range could be lost. It's checked at runtime: a value that doesn't
  fit raises the overflow alarm (section 10). It costs nothing when the compiler can prove the
  value fits.
- `as` also converts between units of the same dimension, such as `x as dp<B24, ft>` or `t as
  sp<B14, s>` from `cs`. It inserts a multiply by the constant factor, and a range check if the
  result could overflow. It never converts between dimensions: `m` to `m/s` is a compile error.
- `as` may drop a unit when the target has none, as in `t as int`. The scale must hold the range.

## 3. Arithmetic and safety

### 3.1 Result types

S and D below stand for single and double precision. "Basic" means ordinary AGC instructions.
"Interp" means Luminary's interpreter (section 3.4).

| Expression | Result | Lowering |
|---|---|---|
| `a + b`, `a - b` | Operands must have the same unit. The result has the larger operand's scale, and is D if either operand is D. The other operand is shifted to match. | S: `AD`/`SU`. D: `DAS` or `DCA`/`DXCH` sequences. Basic. |
| S `*` S | `dp<B(a+b)>`; units multiply | `MP`, which gives the double-length product. Basic. |
| D `*` S | `dp<B(a+b)>` | two `MP`s and an add, through a small runtime routine. Basic. |
| D `*` D | `dp<B(a+b)>` | `DMP`. Interp. |
| S `/` S, D `/` S | `sp<B(a−b)>`; units divide | `DV` divides a double-length dividend in A and L by a single-length divisor, giving a single-length quotient. Basic. |
| D `/` D | `dp<B(a−b)>` | `DDV`. Interp. |
| `-a`, `abs(a)` | the same type | `CS`, or `CCS`-based. Can't overflow. Basic. |
| `a < b` and the other comparisons | `bool`. The operands must have the same unit. `−0` and `+0` compare equal. | basic |
| `vec` and `mat` operations: `v * s`, `dot`, `cross`, `unit`, `m * v`, `abs(v)` | per operation; scales add as for `*` | Interp |

Scalar `sp` and `dp` arithmetic is all basic except `D * D` and `D / D`.

### 3.2 Checked by default

Each of these raises the overflow alarm `ALM_OVERFLOW` unless the compiler proves it can't happen:

- **Overflow of `+` and `-`.** It's detected with `TS`, which skips the next instruction when A
  holds an overflow. The check costs two words (`TCF +2`, then `TC ALM`) and one instruction (one
  MCT) on the no-overflow path.
- **Division whose quotient wouldn't fit.** The AGC's `DV` silently returns garbage when
  |dividend| ≥ |divisor| after scaling. The compiler compares the magnitudes before the `DV`.
- **Division by zero** (±0).
- **A narrowing `as`** that loses range.

The unchecked forms are explicit intrinsics (section 5.2): `wrapping_add`, `saturating_add`,
`saturating_sub`, `saturating_div`, `saturate(x, to: T)` and `clamp`. The saturating forms are the
normal choice in control laws and match what Luminary's DAP does by hand.

**Range analysis.** The compiler tracks the range of every expression. It starts from:
- the ranges of types;
- literals and constants;
- `clamp` and `saturate` results;
- conditions on the current path (inside `if remaining > 0`, `remaining` is at least 1).

It omits checks it can prove unnecessary, so safety doesn't cost fixed memory where it isn't
needed. A check that can be proved always to fail is a compile error. Variables (`var`) and values
lose what's known about them when they're assigned.

### 3.3 Minus zero

Ones' complement has a −0. All comparisons treat ±0 as equal, so `x == 0` is true for both. Values
read from hardware are normalised to +0 when they're stored. Only `@asm` can observe −0.

### 3.4 The interpreter

`vec` and `mat` operations, `D * D` and `D / D` compile to Luminary's interpreter: `TC INTPRET`,
packed opcode pairs, `STORE`/`STODL`, the push-down list and `EXIT`. The developer doesn't choose
which code runs where; the compiler does, from the types. Interpretive code runs only in a job that
has a VAC area (section 8.1). Using an interpretive operation in a `task`, an extended verb or an
`atomic` block is a compile error. Basic `sp` and `dp` arithmetic is allowed in all of them.

```moonshot
let g: vec<dp<B2, m/s2>> = unit(r) * (-GM_MOON / dot(r, r));
```

## 4. Control flow and locals

```moonshot
let a = 3;                         // immutable local; the type is inferred or written
var n: int = 0;                    // mutable local
n = n + 1;

if h < 150.0 m { … } else if h < 1_000.0 m { … } else { … }

match mode {
    Mode::Auto     => …,
    Mode::Attitude => …,
}                                  // must be exhaustive

for i in 0..3 { … }                // the bound must be a compile-time constant

while not converged bound 8 { … }  // at most 8 iterations
```

- A `while` either declares `bound N`, or has a `yield` on **every** path from the top of its body
  to its back-edge (section 7). A loop that always suspends can run forever. One that doesn't can't.
- If a `bound` is reached while the condition still holds, `ALM_LOOP_BOUND` is raised (section 10).
- There's no `break`-with-value, no early `return` from a state, and no `goto` inside a `sub`.
- There's no recursion, direct or mutual. It's already rejected today.

## 5. Subroutines and intrinsics

### 5.1 Subroutines

```moonshot
sub clamp_rate(r: Rate, limit: Rate) -> Rate {
    if r > limit { return limit; }
    if r < -limit { return -limit; }
    return r;
}
```

- Arguments are named at the call site: `clamp_rate(r: x, limit: 3.0 m/s)`. Order doesn't matter.
  Every argument is required. All arguments are evaluated left to right, as written, before the
  call. That's already true today.
- A `sub` runs to completion. It can't `yield`, `checkpoint`, `goto` or `start`.
- A `sub`'s workspace (return address, parameters, locals and temporaries) is static erasable.
  **The compiler makes one copy per context that can reach the sub** (section 8.4). A sub called
  from two jobs, or from a job and a task, therefore can't corrupt itself, even if a job switch
  happens in the middle of a call. Copies that can never be live together share memory (section
  11).
- A sub is **pure** if it makes no runtime calls other than pure ones, and writes no values and no
  shared data. Section 6.1 relies on this.

### 5.2 Intrinsics

Intrinsics are built into the compiler. They take their first operand positionally, like an
operator, and any further arguments by name:

| Intrinsic | Meaning |
|---|---|
| `abs(x)`, `dot(a, b)`, `cross(a, b)`, `unit(v)` | math; `dot` and `cross` take both operands positionally |
| `wrapping_add(a, b)` | ones' complement add, ignoring overflow |
| `saturating_add(a, b)`, `saturating_sub(a, b)` | the result saturates at the type's limits |
| `saturating_div(a, b)` | the quotient saturates instead of the division alarming; `b = 0` gives ± the maximum |
| `saturate(x, to: T)` | convert to `T`, saturating at `T`'s range |
| `clamp(x, lo: a, hi: b)` | the result has the type of `x`, with its range narrowed to [a, b]. Literal bounds take the type of `x`. |
| `alarm(code)`, `check(cond, alarm: code)` | section 10 |

## 6. States, values and restarts

A state is one restartable step of a job. It's the language's unit of "what survives a restart".

```moonshot
state countdown (from: int) [
    remaining: int = from,       // initialised from the parameter
    tick_at:   time = $clock::now() + 1s,  // initialised from something else
] {
    …
}
```

### 6.1 The rules

1. **Parameters are the message, and `[values]` are the memory.** Parameters can be read only in
   the `[values]` initialisers. The body reads and writes values and its own locals. The shorthand
   `[remaining]` means `[remaining: T = remaining]`, a value that keeps a parameter of the same
   name and type.
2. **Initialisers run on `goto` entry, never on restart.** Initialisers may call only pure subs and
   `pure` runtime functions (section 6.4), because a restart during staging runs them again.
3. **Changes to values are transactional between checkpoints.** Checkpoints are `yield`,
   `checkpoint`, `goto` and `done`.
   - The body works on a **working copy** of each value it assigns. It reads its own writes.
   - At the next checkpoint the working copies are committed.
   - A restart discards uncommitted changes, and the working copies are reloaded from the committed
     values.

   This makes `samples = samples + 1` safe: a restart can't apply it twice. Writes from a job's
   state body to `shared protected` data (section 8.3) are committed the same way. The compiler
   makes working copies only for values the body actually assigns.
4. **Every commit is journaled.** `goto S(args)` lowers to three steps, and `yield` and
   `checkpoint` use the same commit:
   1. **Stage.** Evaluate the arguments, then every initialiser of S, into the job's staging
      area. This step may read the current state's values freely, so `goto
      countdown(from: remaining - 1)` works. It's interruptible. A restart here resumes the old
      state.
   2. **Commit.** `INHINT`. Set the group's *commit-pending* word. Copy staging and the working
      copies into the committed values. `PHASCHNG` to (the job's group, S's entry phase). Clear
      commit-pending. `RELINT`.
   3. **Enter.** Jump to S's body.

   GOJAM ignores `INHINT`, so a restart can land in the middle of the copy. The restart path checks
   each group's commit-pending word before anything else. If it's set, staging was complete,
   because it's filled before the word is set. The restart path redoes the copy and the
   `PHASCHNG`, which are both idempotent, then restarts the group. A restart therefore sees either
   the old state whole or the new state whole.

   This is a write-ahead journal with a single entry. It costs one word per restart group plus a
   staging area per job, which all the job's states share. If Luminary's `PHASCHNG` does its own
   `INHINT`/`RELINT` *(to confirm)*, the journal still covers the gap. The adapted runtime gets a
   variant that leaves interrupts alone.

### 6.2 Values are typed and initialised

Every value has a declared type and an initialiser, so it's always initialised on entry. Reading
one is always safe.

### 6.3 Ending

- `goto S(…)` moves to another state of the same job, or to the same state.
- `done` commits, ends the job (`ENDOFJOB`), and deactivates its restart group. The memory of its
  values can then be reused.
- A path through a state body that reaches the end with no `goto` or `done` is a compile error.

### 6.4 Effects

Runtime functions declare one of three effect classes (section 18 lists them):

- `pure`: reads only, such as the clock or a sensor's last sample. Allowed anywhere, including
  initialisers.
- `idempotent`: repeating it is harmless, such as setting the throttle to an absolute value or
  selecting a display. Allowed in bodies, but not in initialisers.
- `once`: repeating it isn't harmless, such as firing a pyro.

After a restart, code between the last checkpoint and the restart point runs again, so effects in
that stretch can repeat. **A `once` effect must be followed immediately by a checkpoint, or be the
last thing before a `goto` or `done`.** The compiler enforces this. It narrows the window to a few
instructions, but it can't close it: an effect on the outside world can't be part of an erasable
commit. Each restart in the window can repeat the effect once, and a burst of restarts can repeat
it several times. So `once` functions in the runtime are designed to tolerate repeats. For
example, firing a pyro that has already fired does nothing.

The common runtime operations aren't `once`, because the runtime records them as part of the
commit:
- `$waitlist::schedule` from a job;
- `start`;
- `yield` timers.

The restart path re-establishes them (sections 7.1 and 8.1). That's how Luminary's restart tables
re-create waitlist tasks and jobs.

## 7. Suspension: `yield` and `checkpoint`

### 7.1 `yield`

`yield` commits a checkpoint and suspends the job until something happens:

```moonshot
yield after 2s;                                     // a delay
yield at tick_at;                                   // an absolute time
let key = yield $dsky::flash(verb: 99, noun: N62);  // a crew response
yield until radar_lock;                             // an event flag
```

`yield` may appear anywhere in a state body, including inside `if`, `match` and loops. It's not
allowed in a `sub`, a `task` or an extended verb. The compiler **splits the state at each yield**
into internal phases:

- Each `yield` becomes a checkpoint: a new restart phase of the same group.
- Each local that's live across the yield is promoted into a hidden extension of the state's
  `[values]`, and committed with the rest.
- **The restart point of a `yield` is the yield itself.** A restart while the job is suspended
  re-arms the same wait, then continues after the yield when the wait completes. A timer doesn't
  restart from zero, and a crew dialogue is shown again rather than skipped.

| Form | Committed with the checkpoint | Lowering | On restart |
|---|---|---|---|
| `yield after d` | the deadline, `now + d` | the same as `yield at` | the same as `yield at` |
| `yield at t` | `t` | a Waitlist wake task, then `JOBSLEEP`; the task does `JOBWAKE`. Luminary's `DELAYJOB` may be the better fit *(to confirm)*. | re-arm for the remaining time, or wake at once if `t` has passed |
| `yield $dsky::flash(…)` | the request | pinball's flash-and-wait | flash the same request again |
| `yield until f` | the flag being waited on | `INHINT`; test `f`; if it's clear, register as the waiter and `JOBSLEEP` (the test and the sleep are atomic); `RELINT` on wakeup | test `f` again |

**Event flags.** `f` is a `shared flag` declared `event`. `signal f` sets it and wakes the waiting
job, if one is waiting. `yield until f` returns when `f` is set, and clears it: the event is
consumed. Each event flag has one waiting job, which the compiler checks. So a `signal` that
happens before the job waits isn't lost, and two signals before a wait count as one.

### 7.2 `checkpoint`

`checkpoint;` commits without suspending. It records a restart point in the middle of a long
computation, so a restart doesn't repeat the expensive part. It also satisfies the rule in section
6.4 that a `once` effect must be followed by a checkpoint.

## 8. Jobs, tasks and shared data

### 8.1 Jobs

A job is a state machine run by the Executive. It's a Luminary job with a priority and a restart
group.

```moonshot
job rod_guidance {
    priority: 22,
    group:    3,                           // restart group; the compiler assigns phases
    start:    rod_hold(rate: -1.0 m/s, seen: 0),
    on_error: restart,                     // section 10
}
```

- A job is a singleton. `start rod_guidance` creates it, using `start:` for its first state. A job
  may also be started with explicit arguments: `start rod_guidance with rod_hold(rate: r, seen: 0)`.
- **`start` is journaled like a `goto`:**
  1. it stages the first state's initialisers;
  2. under `INHINT` and commit-pending, it copies them in and activates the job's group with
     `PHASCHNG`;
  3. it creates the job, with `NOVAC`, or with `FINDVAC` if the job uses the interpreter (the
     compiler infers which).

  If a restart lands after step 2, the restart path creates the job from the group's phase, even
  if the `NOVAC` never happened. That's how Luminary's restart tables re-create jobs.
- Starting a job that's already running raises `ALM_JOB_RUNNING`. Overload is an alarm, not a
  silent duplicate.
- A higher-priority job pre-empts at the next priority check. In Luminary that's `CCS NEWJOB` then
  `TC CHANG1` *(to confirm)*, or at `ENDOFJOB` and `JOBSLEEP`. The compiler inserts priority checks
  at suspension points and at the back-edges of long loops, including loops inside subs, according
  to the timing analysis (section 12).
- A file with `state main` and no `job` or `program` declarations is a test program. The compiler
  wraps it in `job main { priority: 1, group: 1, start: main(), on_error: abort }`.

### 8.2 Tasks

A task is a Waitlist task. It runs at interrupt level, from T3RUPT, with interrupts inhibited, and
must be short.

```moonshot
@period(100ms)
@budget(150 mct)
task read_radar() {
    altitude_rate = $lr::velocity_z();
}
```

The compiler restricts tasks:
- no `yield`, `checkpoint`, `goto`, interpretive operations, or `once` effects;
- every loop has a constant bound;
- the worst case fits the task's `@budget`, or 1 ms (about 85 MCT) if there isn't one;
- a task may `start` a job, `signal` an event flag, `$waitlist::schedule` a task, and write shared
  data it owns.

**Scheduling.**
- `@period(t)` makes a task recurring: the task reschedules itself at its end, and the period
  feeds the load analysis.
- A task can also be scheduled from a job, with `$waitlist::schedule(task: …, after: …)`. That's
  committed with the job's next checkpoint (section 6.4).
- A task can also be scheduled by the runtime on an event, such as a switch change.

**Restarts.** A restart empties the Waitlist. The restart path re-establishes:
- every `@period` task of the selected program;
- every task a job had scheduled and committed;
- every job's pending `yield` timer.

A task's own writes take effect at once; they aren't transactional. A GOJAM in the middle of a
task's few instructions is the one window the language doesn't close. So tasks are written
**read, compute, store**: the stored result depends only on things the task read, never on a
half-updated earlier store. Then a re-run after a restart is harmless. Section 16.4 shows the
pattern with the accelerometer counters.

### 8.3 Shared data

Data shared between jobs and tasks is declared at module level:

```moonshot
shared altitude_rate: Rate = 0.0 m/s;            // plain: kept across restarts, not transactional
shared protected velocity: vec<dp<B13, m/s>> = …; // protected: committed with the writer's checkpoints
shared event flag radar_lock;                    // an event flag (section 7.1)
```

- **One writer.** Every shared variable has exactly one writer context: one job, or the task
  context. A write from anywhere else is a compile error.
- **Plain `shared`** is initialised when its program is entered. It keeps its value across a
  restart, and writes to it take effect at once. Use it for data a task produces.
- **`shared protected`** isn't overlaid with anything (section 11), so it survives program
  changes. When the writer is a job, writes are transactional: they go into the job's working copy
  and are committed at its checkpoints (rule 3). Readers always see the committed value.
- **Torn reads.** A multi-word shared value, read from a context that its writer can interrupt,
  must be read inside `atomic { … }`. Otherwise a `dp` can be torn, with the high word old and the
  low word new. This was a real AGC hazard. A one-word read needs no `atomic`.
- **`atomic { e }`** is an expression. It evaluates `e` with interrupts inhibited (`INHINT` …
  `RELINT`) and yields the result: `let dv = atomic { delta_v };`. It must be bounded, short (a
  default budget of 100 MCT) and free of interpretive operations. It must not write a transactional
  value; there's nothing to protect, because the writer is the only one writing.
- **Flags.** The compiler packs flags into flagwords, but only flags with the same writer context
  share a word. Setting a bit is a read-modify-write of the whole word, so a flagword written from
  two contexts could lose a bit.

### 8.4 Contexts

The contexts are:
- each job;
- the interrupt context, shared by all tasks and extended verbs, which can't pre-empt each other;
- the restart path.

For every `sub`, the compiler works out which contexts can reach it and gives it one workspace copy
for each. That's what makes static workspaces safe with concurrency. It holds even when a job
switch happens in the middle of a call, because the other job has its own copy.

## 9. Programs, nouns and verbs (the DSKY)

### 9.1 Programs (major modes)

```moonshot
program P66 "rate of descent" {
    jobs:     [rod_guidance],
    tasks:    [read_radar],
    on_error: restart,             // for its tasks and extended verbs (section 10)
    @load_limit(85%),
}
```

- A program is selected with `V37 E 66 E`, or from code with `change_program(P66)`, which is how
  Luminary moves from P63 to P64 automatically.
- **Entering** a program starts its jobs and its `@period` tasks, and initialises its plain
  `shared` data. **Leaving** it stops all of them; the runtime enforces this. That's what lets the
  compiler overlap the memory of different programs.
- `change_program(P)` doesn't return. It's journaled: one commit records the new major mode and
  activates the new program's groups. The old program's jobs, including the caller, are ended. A
  restart before the commit continues in the old program; a restart after it starts the new one.
- The PROG display shows the current program.

### 9.2 Nouns

A noun is a display or load descriptor: which values appear in R1 to R3, and how they're formatted.

```moonshot
noun N60 {
    r1: horizontal_velocity as display(fmt: "xxxx.x", unit: ft/s),
    r2: altitude_rate       as display(fmt: "xxxx.x", unit: ft/s),
    r3: altitude            as display(fmt: "xxxxx",  unit: ft),
}
```

- The compiler generates Luminary's noun tables, the scale and format codes pinball reads *(to
  confirm the table format)*. It converts units for display: the crew saw feet, the guidance works
  in metres.
- A noun may name only `shared protected` data, which is never overlaid and is always valid.
  Plain shared data that a noun should show must be declared `protected`.
- Pinball runs at job level, so the generated tables read multi-word values under `INHINT`.

### 9.3 Verbs

The standard verbs come from pinball: V06 display, V16 monitor, V21 to V25 load, V37 change
program, and so on. Programs can define extended verbs:

```moonshot
verb V58 "enable/disable R2 radar" {
    radar_r2_enabled = not radar_r2_enabled;
}
```

An extended verb runs in the interrupt context, under the same restrictions as a task: no `yield`,
bounded, and it writes only data that the interrupt context owns.

### 9.4 Crew dialogue

Flashing a verb and noun and waiting for a response is a `yield` (section 7.1). After a restart, the
same request is flashed again:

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
alarm(ALM_RADAR_DATA_BAD);              // record it, light PROG, continue
check(h > 0.0 m, alarm: ALM_NEG_ALT);   // a failed safety check if the condition is false
```

Alarm codes are octal constants, as on the DSKY. V05 N09 shows the first alarm, the second, and the
most recent. The runtime raises the Executive overflow alarms 1201 and 1202 itself.

### 10.2 Policy

A failed safety check is handled according to a policy. The failed checks are: overflow, a
division guard, a loop bound, a narrowing `as`, and `check`. The policy is the job's `on_error` for
code in a job, and the program's `on_error` for its tasks and extended verbs.

| `on_error` | Lowering | Effect |
|---|---|---|
| `restart` | `BAILOUT` | a software restart: every active group resumes from its last checkpoint. That's what happened at the 1202s on Apollo 11. |
| `abort` | `POODOO` | end the program's jobs and go to P00, with the alarm on the PROG light |
| `continue` | `ALARM` | record the alarm and carry on with a defined substitute (below) |

The substitutes under `continue`:
- overflow and a narrowing `as` give the result saturated at the type's limit;
- a failed division guard gives the saturated quotient;
- division by zero gives ± the maximum, with the dividend's sign;
- a loop bound exits the loop;
- `check` just continues.

`restart` is the default, because it's the one Luminary relied on. `continue` must be chosen
explicitly, job by job or program by program.

### 10.3 Restart loop protection

If the same group restarts more than N times in a window, the runtime escalates to `abort`, so a
deterministic bug can't loop forever. N is a runtime setting.

## 11. Memory model

| Class | Lives in | Lifetime | Overlap |
|---|---|---|---|
| Code, constants, noun tables | fixed memory (36 banks) | forever | none |
| `shared protected` | erasable, unswitched when possible | forever | none |
| plain `shared` | erasable | while its program is selected | across programs |
| Job values (all its states, plus yield-promoted locals) | erasable | while the job runs | **one union across the job's states**; across programs |
| The job's staging area | erasable | during a `goto` or `start` | shared by all the job's states |
| Working copies (values and `shared protected` that a body assigns) | erasable | between two checkpoints | can share with the staging area when they're never needed at the same time |
| Commit-pending words | erasable | forever | none (one per restart group) |
| `sub` workspaces | erasable, one copy per context | during a call | **overlaid by call graph** |
| Runtime (core sets, VAC areas, restart words, pinball) | Luminary's erasable layout | forever | none |

- A job's states are never live together, so they share one region, sized for the largest state.
  The staging area is what makes this safe: the new state's values are computed before the old
  ones are overwritten.
- Two `sub` workspace copies can share memory when the call graph shows they're never active
  together in the same context.
- Code placement, cross-bank calls (`BANKCALL`/`POSTJUMP`) and `EBANK=` are entirely the compiler's
  job. The developer never writes them.
- Every build writes a **memory report**: fixed memory per bank, erasable by class, and the overlap
  savings. A build that doesn't fit fails, listing the largest contributors.

## 12. Timing, load and capacity analysis

Static analysis answers "is there time?", with annotations for what the compiler can't know.

### 12.1 What the compiler counts

- Every basic instruction has a fixed cost in memory cycle times (MCT, 11.72 µs). Every
  interpreter operation has a cost, measured once from Luminary's interpreter and kept in a table.
- Worst-case execution time (WCET) is computed per path:
  - for every task and extended verb;
  - for every job segment between two suspension points;
  - for every `atomic` block;
  - for every interrupt handler in the runtime.
- Loop bounds come from `for` ranges and `while … bound N`.

### 12.2 Annotations

| Annotation | On | Meaning |
|---|---|---|
| `@budget(t)` | task, verb, sub, `atomic`, state | WCET must be ≤ t (in `mct`, `ms` or `cs`); otherwise it's an error. On a state, it applies to each segment. |
| `@period(t)` | task, job | the activation period, for the load analysis |
| `@deadline(t)` | job, state | each segment must finish within `t` of the job waking, including pre-emption by higher priorities |
| `@rate(n per t)` | task scheduled by events | the worst-case event rate, for the load analysis |
| `@load_limit(p)` | program | the total CPU load must be ≤ p |
| `@background(p)` | program | load the program can't see, such as cycle stealing by PIPA and CDU counter increments, a DAP owned by the runtime, and downlink |

### 12.3 The load check

For each program, the compiler adds up:
- WCET / period for each periodic task and job;
- WCET × rate for each event task;
- the runtime's interrupt handlers;
- `@background`.

It compares the total with `@load_limit`. For deadlines it runs a standard response-time analysis
over the priorities. The report shows the margin per program.

On Apollo 11 the 1202s came from radar cycle stealing that nobody had planned for. With the
background declared honestly, that would show up here as "load 103%" at compile time.

### 12.4 Capacity

The runtime has fixed tables. The compiler checks the worst case against each:
- **restart groups**, one per job (Luminary has 6 *(to confirm)*);
- **core sets and VAC areas**, the jobs that can exist at once (Luminary's counts *(to confirm)*);
- **Waitlist slots**: periodic tasks, scheduled tasks and `yield` timers that can be pending at
  once (Luminary has 8 or 9 *(to confirm)*).

Running out of any of these at runtime is the 1201/1202 class of alarm. Here it's a compile error,
unless a program declares that it accepts the risk.

### 12.5 Checking the analysis

WCET is conservative, and any analysis can be wrong. The test harness measures real cycle counts on
yaAGC for each task and segment, and fails a test if a measurement exceeds the static bound. The
analysis is never trusted alone.

## 13. Hardware access and `@asm`

- Hardware is reached only through typed runtime modules (section 18): `$imu`, `$pipa`, `$lr`
  (landing radar), `$dps` (descent engine), `$dsky`, `$clock` and `$lm` (switches). They wrap
  counters such as `THRUST`, `CDUX` and `PIPAX`, and the I/O channels. They return scaled, typed
  values, for example `$lr::velocity_z() -> Option<Rate>`, and declare their effect class and cost.
- **Radar readings arrive asynchronously.** The landing radar is sampled over RADARUPT across tens
  of milliseconds *(to confirm)*. `$lr::…` functions return the runtime's last sample, or `None`
  when it's stale. They're `pure`.
- **Outputs and restarts.** GOJAM resets output channels *(to confirm which)*, possibly including
  engine and throttle discretes. So the runtime latches the last commanded value of every
  `idempotent` output (throttle, engine on, displays) in protected erasable. The restart path
  re-issues those values at once, instead of waiting up to a cycle for the job to issue them again.
- **`@asm` is unsafe** and needs a declaration:

  ```moonshot
  @asm unsafe(writes: [KEY], clobbers: [A, L]) {
      CAE  p
      XCH  KEY
  }
  ```

  Nothing inside `@asm` is checked. The block must declare what it writes and what it clobbers.
  Writing anything undeclared is the author's problem. A block needs a `@budget` before it can be
  used in a task. Today's single-instruction form, `@asm INSTR (operand)`, becomes this block form.

## 14. Lowering summary

| Construct | AGC / Luminary mechanism |
|---|---|
| `sp`/`dp` arithmetic | `AD`, `SU`, `MP`, `DV`, `DAS`, `DCA`, `DXCH`, with the `TS` overflow skip |
| `vec`/`mat` and `D*D`, `D/D` | interpretive: `TC INTPRET`, `VXM`, `MXV`, `DOT`, `UNIT`, `VXSC`, `DMP`, `DDV`, `STORE`, `EXIT` |
| `state` | one restart phase for its entry and for each checkpoint, in the job's group. Restart table entries point at the body, not the initialisers. |
| `goto`, `checkpoint`, commits | stage, then `INHINT`, commit-pending, copy, `PHASCHNG`, clear, `RELINT` |
| `yield at`/`after` | a committed deadline, then a Waitlist wake task and `JOBSLEEP`/`JOBWAKE` (or `DELAYJOB`) |
| `yield $dsky::flash` | pinball flash-and-wait |
| `yield until` / `signal` | `INHINT`-guarded test and `JOBSLEEP` / setting the flag and `JOBWAKE` |
| `done` | commit, `ENDOFJOB`, deactivate the group |
| `job` / `start` | a journaled group activation, then `NOVAC`/`FINDVAC`; restart table entries |
| `task` / `schedule` | `WAITLIST` / `LONGCALL`, `TASKOVER` |
| `atomic` | `INHINT` … `RELINT` |
| `program` / `change_program` | a major mode: `V37` dispatch, the PROG display, a journaled start and stop of its jobs |
| `noun`, `verb` | pinball noun tables and extended-verb dispatch |
| `alarm` and the error policies | `ALARM`, `BAILOUT`, `POODOO` |
| A cross-bank call | `BANKCALL`/`POSTJUMP`, chosen by the placement pass |

## 15. Implementation status and order of work

Today the compiler has:
- `state` and `sub` bodies, `let`, `+`, named-argument calls and `return`;
- `$tests::`, single-instruction `@asm`, and the type `WORD`;
- checks for recursion, for unknown, duplicate and missing arguments, for a missing or duplicate
  `main`, and for literal range.

`prog`, `inc` and `[values]` parse but are ignored or unimplemented.

The order of work. Each step lands with test programs (`// expect:` headers, run on yaAGC).

1. **An expression IR and control flow:** comparisons, `-`, `var`, `if`, `match`, `for`, bounded
   `while`. Every later step needs the IR.
2. **Types and checked arithmetic:** `sp`/`dp` with scales and units, literals, conversions,
   intrinsics, the overflow and division checks, and range analysis.
3. **States properly:** `[values]`, staging, working copies, the journaled commit, `goto`, `done`
   and restart phases. The harness gains **restart tests** (section 16.6), which force a GOJAM at
   chosen points in yaAGC and check that the program resumes correctly.
4. **A first real measurement:** port one Luminary routine, such as the P66 rate-of-descent loop,
   and compare its fixed-memory size and cycle count with the original on the same inputs.
5. **The runtime from Luminary:** the Executive, Waitlist, restart and alarms. Then `job`, `task`,
   `start`, `yield`, `checkpoint`, `shared`, `atomic`, and per-context workspace copies.
6. **The interpreter:** lowering `vec`, `mat`, `D*D` and `D/D` onto Luminary's interpreter.
7. **The DSKY:** `program`, `noun`, `verb`, pinball, and flash dialogues.
8. **Memory overlap, code banking, and the memory, timing and capacity reports.**

## 16. Complete examples

All in the proposed syntax. The runtime functions they use are listed in section 18.

### 16.1 Types, checked arithmetic and control flow

```moonshot
// A pure calculation: scales and units are checked; overflow is impossible, saturated or alarmed.

type Altitude = dp<B24, m>;
type Rate     = sp<B9, m/s>;
type Seconds  = sp<B14, s>;

enum Phase { Braking, Approach, Terminal }

// Time to reach the ground at the current rate, saturated at 16383 s.
sub time_to_ground(h: Altitude, hdot: Rate) -> Seconds {
    if hdot >= 0.0 m/s {
        return 16_383.0 s;                    // climbing or level: "never"
    }
    // D / S gives an sp quotient: B24 - B9 = B15, unit m / (m/s) = s.
    // saturating_div: a quotient over 2^15 s saturates instead of alarming.
    let t = saturating_div(h, -hdot);         // sp<B15, s>
    return saturate(t, to: Seconds);          // B15 -> B14 can overflow: saturate
}

sub classify(h: Altitude) -> Phase {
    if h > 2_000.0 m    { return Phase::Braking; }
    else if h > 150.0 m { return Phase::Approach; }
    else                { return Phase::Terminal; }
}

state main () [] {                            // test program: wrapped in `job main` (8.1)
    let t = time_to_ground(h: 1_200.0 m, hdot: -20.0 m/s);   // 60 s
    match classify(h: 1_200.0 m) {
        Phase::Approach => $tests::exit_with(value: t as int),
        _               => $tests::exit_with(value: -1),
    }
    done;
}

// expect: ASSRTVAL = 60
```

Compile errors and checks these rules produce (illustrative diagnostics):

```moonshot
sub demo(a: Altitude, r: Rate) {
    let x = a + r;
    //      ^^^^^ error: cannot add m and m/s

    let y: Rate = a as Rate;
    //            ^^^^^^^^^ error: cannot convert m to m/s (different dimensions)

    let z: Rate = r + r;
    //            ^^^^^ ok: r's range is the whole Rate type, so an overflow check
    //                  (a TS skip) is inserted. Use saturating_add to avoid the alarm.

    let k: Rate = 0.3048 m/s;
    //            ^^^^^^^^^^ warning: rounds to 0.3125 m/s (2.5% error)
}

state spin () [] {
    while true { $dsky::show(verb: 6, noun: N60); }
    // error: loop has no bound and no yield on every path
}
```

### 16.2 States: values, self-goto and done

```moonshot
// Count down on the DSKY once a second, then finish.
//   - `from` is a parameter: readable only in the initialisers.
//   - `remaining` is initialised from it. `tick_at` comes from no parameter: it's computed afresh
//     on every entry, which is what a self-goto wants here. $clock::now is pure, so it may be
//     used in an initialiser.
//   - The state goes to itself: staging reads the old values, then the commit replaces them.

shared protected display_value: int = 0;      // written only by job `counter`

noun N91 { r1: display_value as display(fmt: "xxxxx") }

state start_countdown () [] {
    $dsky::show(verb: 16, noun: N91);         // monitor N91; idempotent
    goto countdown(from: 10);
}

state countdown (from: int) [
    remaining: int  = from,
    tick_at:   time = $clock::now() + 1s,
] {
    display_value = remaining;                // transactional: committed at the yield (rule 3)
    if remaining <= 0 {
        done;
    }
    yield at tick_at;                         // a fixed deadline: restarts don't stretch the second
    goto countdown(from: remaining - 1);      // range analysis: remaining >= 1 here, so no check
}

job counter { priority: 10, group: 4, start: start_countdown(), on_error: abort }
```

On a restart while suspended at the `yield`, the job re-arms the wait for what's left of the
second, then goes on with `remaining` and `tick_at` intact. The display isn't re-requested, and
the count doesn't skip or repeat. On a restart during the `goto` staging, it resumes at the yield:
the deadline has passed, so it continues at once and re-runs the `goto`. A restart during the
commit is covered by rule 4.

### 16.3 What `yield` splits into

Source:

```moonshot
state settle (n: int) [ samples: int = n ] {
    let start = $clock::now();
    yield after 50ms;
    let elapsed = $clock::now() - start;      // `start` is live across the yield
    $tests::record(value: elapsed as int);
    if samples < 4 { goto settle(n: samples + 1); }
    done;
}
```

What the compiler builds (not written by hand; shown for the semantics):

```moonshot
state settle (n: int) [
    samples:    int  = n,
    __start:    time = 0cs,                   // promoted: live across the yield
    __deadline: time = 0cs,                   // the yield's committed deadline
] {
    __start = $clock::now();                  // working copy
    __deadline = $clock::now() + 50ms;        // working copy
    // ── commit: working copies → values; PHASCHNG to phase settle.1 ──
    // ── phase settle.1: the restart point. Re-arm and wait until __deadline. ──
    $runtime::sleep_until(__deadline);
    let elapsed = $clock::now() - __start;
    $tests::record(value: elapsed as int);
    if samples < 4 { goto settle(n: samples + 1); }
    done;
}
```

The trap this avoids: written as `state settle () [ samples: int = 0 ]` with `goto settle()`, the
self-`goto` would re-run the initialiser, so `samples` would reset to 0 every time and the loop
would never end. The compiler warns when a self-`goto` re-initialises a value that the loop's
condition depends on (section 17, question 1).

### 16.4 Jobs, tasks, shared data and atomic

```moonshot
// A task samples the accelerometers every 2 s and starts a job to integrate them.
//
// The task follows "read, compute, store". It reads the PIPA counters without zeroing them, and
// the change since the last sample is current − last. If a restart repeats the task before `last`
// is stored, the next run computes the same change again: nothing is lost or counted twice.

shared pipa_last: vec<int> = [0, 0, 0];                 // task context only
shared delta_v:   vec<dp<B10, m/s>> = [0.0, 0.0, 0.0] m/s;  // written by the task
shared protected velocity: vec<dp<B13, m/s>> = [0.0, 0.0, 0.0] m/s;  // ±8192 m/s; servicer only

const PIPA_SCALE: sp<B-4, m/s> = 0.01 m/s;     // velocity per LM PIPA pulse (to confirm)

@period(2s)
@budget(200 mct)
task read_accs() {
    let now = $pipa::counts();                           // pure: vec<int>, the counters as they are
    let pulses = wrapping_sub(now, pipa_last);           // the counters wrap; deltas are small
    delta_v = pulses * PIPA_SCALE;                       // basic: three S×S products, B14+B-4 = B10
    pipa_last = now;
    start servicer;                                      // journaled; alarms if still running
}

job servicer { priority: 20, group: 2, start: integrate(), on_error: restart }

@deadline(1500ms)
state integrate () [] {
    let dv = atomic { delta_v };                         // 6 words: must not tear against read_accs
    let g  = $nav::gravity(at: $nav::position());        // interpretive → servicer uses FINDVAC
    velocity = velocity + dv + g * 2s;                   // m/s + m/s + (m/s² × s); transactional
    checkpoint;                                          // committed: a restart won't add dv twice
    $dsky::refresh();                                    // idempotent
    done;
}
```

The compiler reports for this example:
- `servicer` uses interpretive math, so it's started with `FINDVAC` and needs a VAC area.
- Reading `delta_v` without `atomic` would be an error: `read_accs` runs at interrupt level and
  can interrupt `servicer` in the middle of the 6-word read.
- A second writer to `velocity`, or a write to `pipa_last` from a job, would be an error.
- Load: (`read_accs` 200 MCT + `servicer` WCET) / 2 s is added to the program's total.

`wrapping_sub` is used on a vector here, element by element. Section 5.2 needs to list the vector
forms of the intrinsics.

### 16.5 A small P66: rate of descent, crew input, throttle

```moonshot
// P66 holds a commanded descent rate. Each click of the ROD switch changes it by 1 ft/s.
// The throttle is commanded from the error between commanded and measured rate.
// The guidance law is illustrative: the real P66 law has more terms.

type Rate   = sp<B9, m/s>;
type Accel  = sp<B4, m/s2>;
type Thrust = sp<B16, N>;                     // ±65536 N, 4 N resolution

const CLICK:   sp<B0, m/s> = 0.3048 m/s;      // 1 ft/s; B0 resolves it to 0.002%
const INV_TAU: sp<B0, 1/s> = 0.6667 /s;       // 1 / 1.5 s response time: multiply, don't divide
const THR_MIN: Thrust = 4_500.0 N;            // about 10% of the DPS's ~45,000 N
const THR_MAX: Thrust = 27_000.0 N;           // about 60%: the top of the throttling range

shared rod_clicks:              int  = 0;     // task context only
shared protected altitude_rate: Rate = 0.0 m/s;   // task context only; protected so N60 can show it
shared radar_ok:                flag = false; // task context only

noun N60 {
    r2: altitude_rate as display(fmt: "xxxx.x", unit: ft/s),
}

// ── Interrupt level ─────────────────────────────────────────────────────────

@period(100ms)
@budget(150 mct)
task read_radar() {
    match $lr::velocity_z() {                 // pure: the last RADARUPT sample, None if stale
        Some(v) => { altitude_rate = v; radar_ok = true; }
        None    => { radar_ok = false; }
    }
}

@rate(10 per 1s)
@budget(60 mct)
task rod_switch() {                           // the runtime schedules it once per click
    rod_clicks = saturating_add(rod_clicks, $lm::rod_click());   // pure: +1 or −1
}

// ── The guidance job ────────────────────────────────────────────────────────

job rod_guidance { priority: 22, group: 3, start: rod_hold(rate: -1.0 m/s, seen: 0), on_error: restart }

@deadline(150ms)
state rod_hold (rate: Rate, seen: int) [
    commanded:   Rate = rate,
    clicks_seen: int  = seen,
] {
    // Apply the switch clicks since the last cycle. A one-word read: no atomic needed.
    let clicks = rod_clicks;
    let new_clicks = clicks - clicks_seen;    // can overflow in principle: check inserted

    // dp<B14, m/s> after the multiply. The clamp narrows its range, so `as Rate` is free.
    let cmd = clamp(commanded + CLICK * new_clicks, lo: -10.0 m/s, hi: 1.0 m/s) as Rate;

    if not radar_ok {
        alarm(ALM_RADAR_DATA_BAD);            // record it, keep flying on the last measurement
    }

    // a = (cmd − measured) / τ + g;  thrust = mass × a
    let err = saturating_sub(cmd, altitude_rate);                  // Rate
    let a   = saturate(err * INV_TAU, to: Accel) + $nav::lunar_g(); // B9 → B4: saturate
    let thr = clamp(saturate($nav::mass() * a, to: Thrust), lo: THR_MIN, hi: THR_MAX);
    $dps::set_thrust(value: thr);             // idempotent: absolute; latched for restarts (13)

    yield after 200ms;
    goto rod_hold(rate: cmd, seen: clicks);
}

program P66 "rate of descent" {
    jobs:     [rod_guidance],
    tasks:    [read_radar, rod_switch],
    on_error: restart,
    @load_limit(85%),
    @background(15%),                         // counter increments, DAP, downlink
}
```

What the compiler checks in this program:
- **Units.** `CLICK * new_clicks` is m/s, `err * INV_TAU` is m/s², and `mass * a` is N.
- **Ranges.** `clamp` bounds `cmd` to [−10, 1] m/s, inside `Rate`, so the `as Rate` costs nothing.
  Every possible narrowing is either free or a `saturate`. Two runtime overflow checks remain:
  `clicks - clicks_seen`, and adding `$nav::lunar_g()` to the saturated acceleration.
- **One writer per shared variable.** `rod_clicks`, `altitude_rate` and `radar_ok` are written only
  in the interrupt context. They're one word each, so the job can read them without `atomic`.
  `radar_ok` gets a flagword of its own, or shares one only with other interrupt-context flags.
- **Time.** `read_radar` and `rod_switch` must fit their budgets, and `rod_hold`'s segment must
  meet its deadline. The program's load adds up to:
  - `read_radar`: 150 MCT every 100 ms;
  - `rod_switch`: 60 MCT × 10 per second;
  - `rod_hold`'s WCET every 200 ms;
  - the runtime's interrupt handlers;
  - the 15% background.

  That total is checked against 85%.
- **Capacity.** One restart group, one core set, and Waitlist slots for the two tasks and one
  `yield` timer.

On a restart while the job is sleeping, the wait is re-armed with `commanded`, `clicks_seen` and the
promoted locals `cmd` and `clicks` intact. The restart path re-issues the latched throttle command
at once.

### 16.6 Testing restarts

Test programs gain a header that forces a hardware restart (GOJAM) at a named point, through the
yaAGC debugger, and then checks the final values:

```moonshot
// expect: ASSRTVAL = 10
// restart-at: countdown.yield#1, hit 3    # GOJAM the third time the job sleeps at the yield
// restart-at: countdown.body,    hit 5    # just after the fifth increment, before it commits
// restart-at: countdown.commit,  hit 7    # in the middle of the seventh goto's commit

shared protected ticks_seen: int = 0;          // written only by job t

state countdown (from: int) [ remaining: int = from ] {
    ticks_seen = ticks_seen + 1;               // transactional (rule 3); the body reads its own write
    if remaining <= 0 {
        $tests::exit_with(value: ticks_seen - 1);
        done;
    }
    yield after 10ms;
    goto countdown(from: remaining - 1);
}

job t { priority: 10, group: 4, start: countdown(from: 10), on_error: restart }
```

The body runs to completion 11 times, for `remaining` from 10 down to 0, so the right answer is 10
whatever the restarts did. Each restart point exercises a different rule:
- At the yield: the restart point is the yield itself, and the wait is re-armed (section 7.1).
- After the uncommitted increment: the working copy is thrown away (rule 3). Without rule 3 the
  test reads 11.
- In the middle of the commit: the journal rolls the commit forward (rule 4).

The harness gets the addresses of the named points from the compiler's listing.

### 16.7 What one `goto` becomes

`goto countdown(from: remaining - 1)` from 16.2, in generated assembly. The phase parameter word,
the labels and the `tick_at` initialiser (left out) are illustrative.

```
                # 1. stage (interruptible; may read the old values)
                CA      CDWN.REMAINING
                AD      NEGONE
                TS      G4.STAGE+0             # TS skips the next instruction on overflow
                TCF     +2                     # no overflow: continue
                TC      ALM.OVERFLOW           # dropped here: range analysis proves remaining >= 1
                ...                            # tick_at = now + 1s  ->  G4.STAGE+1, +2

                # 2. commit (journaled)
                INHINT
                CAF     CDWN.COMMIT            # describes what to copy and the phase to set
                TS      G4.PENDING             # from here on, a restart rolls the commit forward
                CA      G4.STAGE+0
                TS      CDWN.REMAINING
                DCA     G4.STAGE+1             # two-word load into A and L
                DXCH    CDWN.TICKAT
                TC      PHASCHNG               # (a variant that leaves interrupts inhibited)
                OCT     04024                  # group 4, phase 2 = countdown entry (encoding to confirm)
                CAF     ZERO
                TS      G4.PENDING             # commit done
                RELINT

                # 3. enter the body
                TCF     CDWN.BODY
```

The restart table entry for (group 4, phase 2) points at `CDWN.BODY`, not at the staging code, so a
restart never re-runs the initialisers (rule 2). On a restart, before anything else, the runtime
checks `G4.PENDING`. If it's set, the runtime redoes the copy and the `PHASCHNG` that
`CDWN.COMMIT` describes, then restarts group 4 at its new phase (rule 4).

## 17. Open questions

1. **Values on a self-`goto`.** A self-`goto` re-runs every initialiser (16.3), so a counter
   declared `[n: int = 0]` resets. There are two options:
   - Keep the rule and warn, so counters are passed as parameters. That's what this document does.
   - Allow `goto S(args) with [value: expr]`, which overrides chosen values for one transition. It's
     explicit, but it's a second way to pass data.
2. **Ranged types.** `int<0..10>` or `Rate in -10.0..1.0`. These would give the range analysis
   declared bounds for values and parameters, and remove more runtime checks.
3. **The interrupt-level DAP.** Luminary's DAP runs from T5RUPT, not the Waitlist. Should Moonshot
   express it as a third kind of code (`rupt T5`), or leave it inside the runtime for now?
4. **How much of pinball the language owns.** Nouns and verbs as above, or a thinner layer over
   Luminary's own tables.
5. **The default error policy.** `restart` everywhere, or required on every job and program?
6. **Units.** A full unit algebra, or the fixed set in section 2.2?
7. **Loop bounds.** Is reaching a `bound` an alarm, as now, or must the compiler prove the bound
   statically?
8. **Vector intrinsics.** The element-wise forms (`wrapping_sub` on `vec<int>` in 16.4) need
   defining.
9. **Luminary facts to confirm** before building on them: `PHASCHNG`'s interrupt handling and
   parameter encoding; the restart group, core set, VAC area and Waitlist counts; `DELAYJOB`;
   which output channels GOJAM resets; RADARUPT timing; the noun table format; the PIPA scale.

## 18. Appendix: runtime modules used in this document

These signatures are illustrative. The real set comes from the runtime work.

| Function | Effect | Notes |
|---|---|---|
| `$clock::now() -> time` | pure | TIME2/TIME1 |
| `$dsky::show(verb: int, noun: Noun)` | idempotent | select a display or monitor verb and noun |
| `$dsky::refresh()` | idempotent | update the current display |
| `yield $dsky::flash(verb: int, noun: Noun) -> Key` | (a yield) | flash and wait. `Key` is `Proceed`, `Enter` or `Terminate`. |
| `$pipa::counts() -> vec<int>` | pure | the PIPA counters, unzeroed |
| `$lr::velocity_z() -> Option<Rate>` | pure | the last landing radar sample, or `None` if stale |
| `$lm::rod_click() -> int` | pure | +1 or −1 for the click that scheduled the task |
| `$dps::set_thrust(value: Thrust)` | idempotent | the throttle command, latched for restarts |
| `$nav::position() -> vec<dp<B24, m>>` | pure | the navigation state |
| `$nav::gravity(at: vec<dp<B24, m>>) -> vec<dp<B2, m/s2>>` | pure | interpretive |
| `$nav::lunar_g() -> Accel` | pure | local vertical gravity |
| `$nav::mass() -> sp<B15, kg>` | pure | the current LM mass estimate |
| `$waitlist::schedule(task: Task, after: time)` | committed | section 6.4 |
| `$runtime::sleep_until(t: time)` | (internal) | used by the compiler's `yield` lowering |
| `$tests::exit_with(value: int)`, `$tests::record(value: int)` | idempotent | test harness |
| `start J`, `signal f`, `change_program(P)` | statements | sections 8.1, 7.1, 9.1 |
