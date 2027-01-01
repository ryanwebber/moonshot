# Moonshot language semantics (draft)

Status: **design draft, for discussion**. Almost nothing here is implemented yet. Today's compiler
handles `state` and `sub` bodies, `let`, `+`, named-argument calls, `return`, `$tests::` and `@asm`,
with one type, `WORD`. Section 15 lists what exists. The examples use the proposed syntax and won't
compile until the features they use land.

The goal is a language for writing an LM guidance computer program: P63 through P66 and the
routines under them. It runs on the real Block II AGC through yaYUL and yaAGC, alongside a runtime
of its own (a scheduler for jobs and timers, and the restart path) and Luminary's interrupts,
alarms, interpreter and pinball, adapted (docs/runtime.md). Every construct below
has a direct lowering to something the AGC and Luminary actually do. Section 14 maps them.

Facts about Luminary's internals were checked against the source in [luminary-notes.md](luminary-notes.md)
(Virtual AGC 20221005, Luminary099), which gives the file and line for each.

## Contents

1. [Principles](#1-principles)
2. [Types and scaling](#2-types-and-scaling)
3. [Arithmetic and safety](#3-arithmetic-and-safety)
4. [Control flow and locals](#4-control-flow-and-locals)
5. [Subroutines and intrinsics](#5-subroutines-and-intrinsics)
6. [States and restarts](#6-states-and-restarts)
7. [Waiting: `wait` and `wait_until`](#7-waiting-wait-and-wait_until)
8. [Jobs, tasks and shared data](#8-jobs-tasks-and-shared-data)
9. [Programs, nouns and verbs (the DSKY)](#9-programs-nouns-and-verbs-the-dsky)
10. [Alarms and error policy](#10-alarms-and-error-policy)
11. [Memory model](#11-memory-model)
12. [Timing, load and capacity analysis](#12-timing-load-and-capacity-analysis)
13. [Hardware access and `@asm`](#13-hardware-access-and-asm)
14. [Lowering summary](#14-lowering-summary)
15. [Implementation status and order of work](#15-implementation-status-and-order-of-work)
16. [Complete examples](#16-complete-examples)
17. [Decisions and open questions](#17-decisions-and-open-questions)
18. [Appendix: runtime modules used in this document](#18-appendix-runtime-modules-used-in-this-document)

---

## 1. Principles

1. **Honest to the hardware.** There's no stack, no heap and no recursion. Memory is static and
   computed at compile time. A construct that can't be lowered to fixed AGC code and erasable
   memory doesn't belong in the language.
2. **Safe by default, unsafe by declaration.** Arithmetic is checked. Scales and units are
   checked. Shared data and hardware outputs have one writer, and reads are never torn. Loops are
   bounded. Each relaxation is
   spelled out where it applies: `saturate` and `wrap` at the operation, `on_error: OnError::Continue` on
   the job or program, and `@asm` blocks, which nothing checks.
3. **Restarts are part of the language.** A program has to survive a hardware restart in the
   middle of anything, as Luminary did. States and their parameters say what survives. The
   compiler generates the restart bookkeeping that Luminary's programmers wrote by hand as phase
   tables.
4. **Static answers to "does it fit?"** The compiler reports fixed memory, erasable memory,
   worst-case time, CPU load and runtime capacity (job slots, timer entries, restart points). You
   don't find out by flying.
5. **Ergonomics that cost nothing at runtime.** Named arguments, type inference for locals, and
   `goto S(a: x, ..)` are all resolved at compile time.
6. **Small, and only for the AGC.** This isn't a general-purpose language. Its only target is the
   Block II AGC, and its only programs are the kind that made sense to run there: guidance,
   navigation, control, the DSKY. A feature earns its place by being needed for those programs,
   or by making their errors easier to reason about. When the compiler can work something out
   (which reads need interrupts inhibited, which jobs need a VAC area, where priority checks go),
   the programmer doesn't write it.
7. **A small runtime, and the flight software is the program.** The runtime is only what every
   AGC program needs and no program should have to write in assembly: the scheduler (jobs and
   timers), the restart path, alarms, the interpreter, pinball's keyboard and display handling
   with the standard verbs, and typed access to the hardware. The scheduler and restart path are
   its own (docs/proposals/jobs-and-scheduler.md, 4.1); the rest is adapted from Luminary.
   Everything that flies is the program's: guidance, navigation, the autopilot, the major modes
   and the extended verbs the crew calls from the DSKY.

### 1.1 Keywords

The whole list:

| Kind | Keywords |
|---|---|
| Declarations | `type` `enum` `const` `shared` `pad` `sub` `state` `requires` `job` `task` `program` `downlist` |
| Statements | `let` `var` `if` `else` `match` `for` `in` `while` `bound` `return` `goto` `done` `start` |
| Expressions | `as` `not` `and` `or` `true` `false` |

Everything else is a name: intrinsics such as `saturate` and `clamp`, runtime functions such as
`$clock::now`, and `Some` and `None`. `_` is the wildcard pattern in `match`.

The one annotation, `@budget` (section 12.2), is written before the sub or state it applies to:
`@budget(10ms)`.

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
| `vec<T>` | 3 or 6 words | a 3-vector of `sp` or `dp`. `vec<dp<Bk>>` is the interpreter's native vector. `v[i]` is a component; `i` must be in 0..2. |
| `mat<dp<Bk>>` | 18 words | a 3×3 matrix of `dp`: three `vec<dp<Bk>>` rows, row by row, as Luminary lays out REFSMMAT. `m[i]` is a row and `m[i][j]` an element; both can be assigned. A literal is three rows of one type, `[[a, b, c], r1, r2]`. There is no `mat<sp>`. |
| `int` | 1 word | an alias for `sp<B14>`: whole numbers −16383 to 16383. This is today's `WORD`. |
| `bool` | 1 bit when stored | `true` or `false`. Stored `bool`s (values and shared data) are packed into flagwords (section 8.3); locals and parameters take a word. |
| `enum E { … }` | 1 word | a closed set of named values |
| `time` | 2 words | an alias for `dp<B28, cs>`: mission time, as in TIME2/TIME1 |
| `Option<T>` | T plus 1 word, or T alone when T is an enum or `bool`, whose spare value is `None` | a value that may be missing, such as a stale radar reading. `match` must handle `None`. |

There are no user-defined generic types, arrays (beyond `vec` and `mat`), strings or pointers.
`vec`, `mat` and `Option` are built in. So are three types that name declarations: `Task` (a
declared `task`, for `$core::arm`), `Noun` (a declared `noun`) and `Key` (the crew's
response to a flash: `Key::Proceed`, `Key::Enter` or `Key::Terminate`).

### 2.1.1 Records

A record groups values that belong together, such as a navigation state. It's declared with
`type`, so it needs no keyword of its own:

```moonshot
type NavState = {
    position: vec<dp<B24, m>>,
    velocity: vec<dp<B13, m/s>>,
    at:       time,
};

let s = NavState { position: p, velocity: v, at: t };   // every field, named, any order
let h = s.position[2];
```

- Fields can be of any type, and a `bool` field takes a whole word rather than a flagword bit. Records can
  contain records. The size is fixed, and the fields are laid out in order, so a `vec<dp>` field is
  the six contiguous words the interpreter loads.
- A record is built with every field named, like a call's arguments. A field is read with `.`.
- A record is written whole, or one field at a time. Either way the usual rules apply: one writer
  for shared data, and stores that take effect at the writer's save.
- **Reads of a shared record are untorn as a whole** (section 8.3). That's what records are for:
  values that must agree, such as a position, a velocity and the time they're valid at, can't be
  seen half-updated.
- There are no methods, no generic records, no equality, and no recursive records.

Declarations at module level (types, constants, subs, states, jobs, tasks) are order-independent.

A type another module declares is named with the module's name, as its subs are: `$pinball::Key`
as a type (also inside `Option<…>` or after `as`), and `$pinball::Key::Enter` as a value or a
pattern.

### 2.2 Units

A type may carry a unit as a second parameter: `dp<B24, m>`, `sp<B9, m/s>`, `sp<B14, cs>`. Units
combine under `*` and `/`. They must match under `+`, `-` and comparison. A type with no unit is
dimensionless. Units are a compile-time check and generate no code. A conversion between units of
the same dimension (section 2.4) generates a multiply by a constant.

There are three dimensions: length, time and mass. A unit's dimension is a product of their
powers, so `m/s2`, `1/s` and the Moon's `GM` in `m3/s2` all work without being listed. The named
units are fixed, and limited to what AGC programs need:

| Dimension | Units | Why |
|---|---|---|
| length | `m`, `ft`, `nmi` | guidance works in metres; the crew saw feet and nautical miles |
| time | `cs`, `ms`, `s`, `mct` | the AGC clock counts centiseconds; budgets count memory cycles (1 mct = 11.72 µs) |
| mass | `kg` | |
| length × mass / time² | `N` (= `kg·m/s2`) | thrust |
| 1 / time | `Hz` | rates and gains (`1/s` in a type) |
| none | `rev`, `rad`, `deg` | angles |

Angles are dimensionless, as in physics, so `rad/s` is a rate and `m * rad` is a length. But they
keep their name, so an angle in `deg` can't be added to one in `rev` without an `as`, which
multiplies by the factor. CDU and IMU angles are fractions of a revolution; displays use degrees.

Programs can't define new units. A power from 2 to 9 is written straight after its unit, with
no `^`: `m/s2`, `m3/s2`. `*` and `/` read left to right, so `kg*m/s2` is a force.

A literal with no unit is a plain number, even `0`: comparing a value in `m` with `100.0` is an
error, whose help says to write `100.0m`.

**How units are written.** `m/s` mustn't be read as `m` divided by `s`, and that needs no
special syntax, just two rules the grammar can tell apart without knowing which names are units:
- **In a type**, a unit goes in the type's second parameter, `sp<B9, m/s>`, and in a noun's
  `unit:` field. Both slots take only a unit, so `/` there can't be division.
- **On a literal**, the unit is written straight after the number, with no space: `15_000.0m`,
  `-1.0m/s`, `2s`, `0.6667Hz`. The lexer reads the number and its unit as one token, the way
  `10px` does in CSS. `2.0 / s` with spaces divides by a variable `s`, and `2.0m/t` is an error
  because `t` isn't a unit. A unit starts with a letter, so `1/s` on a literal is written `Hz`.
  A vector literal puts the unit on each component: `[0.0m, 0.0m, 0.0m]`.

So the grammar stays context-free (and LALRPOP's LR(1) is enough), and unit names stay free for
variables: `m` can still be a mass.

Type aliases keep signatures readable:

```moonshot
type Altitude  = dp<B24, m>;
type Rate      = sp<B9, m/s>;      // ±512 m/s, 1/32 m/s resolution
type Accel     = sp<B4, m/s2>;     // ±16 m/s², about 0.001 m/s² resolution
```

### 2.3 Literals

A numeric literal is an exact decimal until it gets a type. It gets its type from context: the
declared type of what it's assigned to, or the other operand of `+`, `-` or a comparison, or the
parameter it's passed to. Against a ranged type (section 2.5), a literal takes the base type, so
`commanded + 1.0m/s` type-checks and range analysis decides whether it fits. In `*` and `/`, a
literal with no type from context is given the smallest single-precision scale that holds it. A
`let` with no type and only a literal, such as `let a = 3`, is an `int` if the literal is a whole
number, and an error otherwise.

A whole number can be written in octal, as the AGC's documents write words and alarm codes: `0o`
and the digits 0 to 7, such as `0o1202` (642). It has no fraction and no unit.

A literal must be exactly a value of its type. One that doesn't fit is an error, and so is one
that falls between two values: the message names both. Writing `~` in front of the literal
accepts the nearer of the two (halves round away from zero), so the rounding is always visible
where it happens. `~` goes on a literal only, and before or after its minus: `~-0.1m/s` and
`-~0.1m/s` are the same. A `~` on a literal its type holds exactly does nothing, and warns
(W0003). It doesn't turn a literal that doesn't fit into one that does.
`0.1` is a value of no scale, since it isn't a sum of halves, quarters and so on: it always
needs a `~`, in `x * ~0.1` too.

```moonshot
let h: Altitude = 15_000.0m;     // stored as 15000 / 2^24
let r: Rate     = -1.0m/s;
let bad: Rate   = 600.0m/s;      // error: 600 m/s does not fit sp<B9, m/s> (max 511.97)
let c: Rate     = 0.3048m/s;     // error: between 0.28125 and 0.3125 m/s; use a finer scale, or
let d: Rate     = ~0.3048m/s;    //   accept 0.3125 m/s with a ~
let e: Rate     = ~0.5m/s;       // warning: 0.5 m/s is exact, so the ~ isn't needed
```

Durations are written with `cs`, `ms`, `s` or `mct`. They're literals like any other: in a `cs`
context, `2s` is exactly 200 cs. `15ms` is 1.5 cs, which a `cs` type with whole steps can't hold:
it's an error, and `~15ms` is 2 cs. A literal converted from another unit of its dimension follows
the same rule, whatever the conversion: `1ft` as an `sp<B0, m>` is 0.3048 m, so it needs a `~`.

### 2.4 Conversions

- **Implicit conversion** happens only when the target type's range holds the source type's
  range, for example `sp<B9>` to `sp<B12>`, `sp` to `dp` of the same or a larger scale, or a
  ranged type (section 2.5) into any type that holds its range. `dp` to `sp` never is, whatever
  the scales: dropping a word is always written. Otherwise low-order bits may be lost; that's
  the nature of fixed point. A lint, off by default, flags precision loss. The decision depends
  only on the types, never on what range analysis manages to prove, so whether code compiles
  doesn't change between compiler versions.
- **`x as T`** is needed whenever range could be lost. It's checked at runtime: a value that doesn't
  fit fails the check (section 10). It costs nothing when the compiler can prove the value fits.
- `as` also converts between units of the same dimension, such as `x as dp<B24, ft>` or `t as
  sp<B7, s>` from `cs`. It never converts between dimensions: `m` to `m/s` is a compile error.
  A factor of exactly 1 (`m*rad` to `m`) takes no code. Any other is one multiply by the factor,
  as a constant: the `sp` with the smallest scale that holds it, rounded to the nearest. 1/100,
  for `cs` to `s`, is 10486 at B-6; 100, for `s` to `cs`, is exact. The product, a `dp` at the
  summed scale, then converts to `T` as any `as` does: truncated, and checked (or saturated) if
  the range could be lost. Range analysis bounds it with the rounded factor, the one the code
  multiplies by. So `250cs` held in a `cs` word is 2.5 s, and `100.0m` is 328 ft in an
  `sp<B14, ft>`. **The error** is the factor's rounding, at most 1 part in 2^14 of the value,
  and then the truncation into `T`, as for any product. A factor no `sp` holds, which takes units
  with powers like `mct8`, is E0140. A literal converts to its place's unit exactly, at compile
  time, so `let t: sp<B14, cs> = 2s;` is 200 cs.
- The product of a `dp` and the factor keeps only a `dp`'s bits, so it counts coarser than the
  value did: a `dp<B28, cs>` times 0.01 is a `dp<B22, s>`, whose last bit is 1/64 s, where the
  value's was 1 cs. When it's also more than one bit coarser than `T`, that's W0009, whose help
  narrows the value first, in its own unit: `(t as sp<B9, cs>) as sp<B2, s>`.

```moonshot
// The time between two clock readings, in seconds: one multiply by ~0.01.
sub seconds(from: sp<B14, cs>, to: sp<B14, cs>) -> sp<B7, s> {
    return (to - from) as sp<B7, s>;
}
```

- `as` may drop a unit when the target has none, as in `t as int`, and attach one to a value
  that has none, as in `n as sp<B14, cs>`: a word read from hardware, or a constant computed
  without units. Either is an ordinary `as`: checked if the range could be lost, free if not.

### 2.5 Ranged types

A numeric type can declare a narrower range than its scale allows, with `in lo..hi`. Ranges are
inclusive, here and in `for`.

```moonshot
type Cmd    = sp<B9, m/s> in -10.0m/s .. 1.0m/s;   // the P66 commanded descent rate
type Thrust = sp<B16, N>  in 4_500.0N .. 27_000.0N;  // the DPS throttling range
type Slot   = int in 0..7;
```

- The range doesn't change the storage. The scale does that.
- A range can be written in an `as`, without naming the type: `saturate(x as int in 0..7)`. Its
  ends are literals, as in a `type`, and what follows them applies to the cast: `x as int in 0..7
  * 2` is `(x as int in 0..7) * 2`.
- Getting a value into a ranged type follows section 2.4: implicit if the source's range fits,
  `as` (checked) if it might not, or `clamp` and `saturate`, whose results carry the bounds they
  were given. A `clamp` carries them when they are constants; with bounds computed as the program
  runs, its result has the type of `x`.
- The point is the range analysis. Without declared ranges, it knows nothing about a parameter or
  value beyond its scale, so every boundary between states and subs puts checks back in. With
  them, a check is paid once, where the value enters the range, and is free everywhere after.
- `for i in 0..2` gives `i` the type `int in 0..2`, so `v[i]` on a `vec` needs no index check. An
  index must have a type in `0..2`; anything else needs a `clamp` or an `as` first.
- A range's ends are literals in the type's unit, and `lo <= hi`.
- **Arithmetic forgets ranges.** `a + b` on two `Cmd`s is a `Rate` (the base type), and range
  analysis knows its range. Getting it back into `Cmd` follows the rules above. The arms of an
  `if` or `match` used as a value unify the same way: each arm converts implicitly to the first
  arm's type, or it's an error.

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
| S `/` S, D `/` S | `sp`, or `dp` where a `dp` goes (`let q: dp<B28> = x / y`, `(x / y) as Seconds` of a `dp` type); units divide. The scale comes from context (below). A `dp` quotient is the exact one truncated toward zero. | `DV` divides a double-length dividend in A and L by a single-length divisor, giving a single-length quotient and its remainder in L; a `dp` quotient is two `DV`s, the second dividing the first's remainder and the dividend's next word. Basic, so it runs anywhere. |
| S `/` D, D `/` D | `dp`, scaled the same way: within a few units of its last bit of the exact quotient (`agc::interp::DDV_ERROR`) | `DDV`. Interp. |
| `-a`, `abs(a)` | the same type | `CS`, or `CCS`-based. Can't overflow. Basic. |
| `a < b` and the other comparisons | `bool`. The operands must have the same unit. `−0` and `+0` compare equal. | basic |
| element by element on a `vec`: `a + b`, `a - b`, `-v`, `v * s`, `v / s` | as for the scalar operation, per component, except for two whole-vector forms. A checked `+` or `-` of two `vec<dp>`s with no declared range is the interpreter's `VAD` or `VSU`: a component that overflows fails with 03001, and under `continue` is what `VAD` left, its exact sum less one, wrapped, as for `cross`. A `vec<dp>` times a `dp` is `VXSC`: each component's product rounded to the nearest `dp` (within a unit of its last bit, `agc::interp::SCALE_ERROR`); it can't overflow. | the whole-vector forms are `VLOAD`, `VAD`/`VSU`/`VXSC`, `STORE`, then `AGREE` on each component of a sum (interp); where interpretive code can't run (a task, an abort program's job, after a committed action) the sum is basic code, a component at a time, with the same result. The rest: three of the scalar's, basic, or interp for a `dp * dp` or a `/` by a `dp`. |
| `transpose(m)` of a `mat` | the same type, its columns as rows | an 18-word move, basic |
| `m * v`, `transpose(m) * v` of a `mat` and a `vec` | `vec<dp>` at B(m+v), units multiplied: each component the `dot` of a row of `m` (of `transpose(m)`, a column of `m`) with `v`, rounded as `dot`'s. A `vec<sp>` is widened first. Checked: a component whose sum, or first two products' sum, overflows fails with 03001; under `continue` it is what the interpreter left, wrapped. A `mat` times anything but a `vec` is E0110. | `VLOAD`, `MXV` (`VXM` for the transpose, which is never built), `STORE`. Interp. |
| `dot(a, b)` of two `vec`s | `dp<B(a+b)>`, units multiplied, as the interpreter's `DOT` gives it: the three products summed with no shift, each truncated as `DMP`'s is, so within 2 units of its last bit below the exact sum (`agc::interp::DOT_ERROR`). A `vec<sp>` is widened to `vec<dp>` first. Checked: an overflow of the first two products' sum or of the whole sum (the interpreter's OVFIND) gives the largest `dp` of its sign, even when the third product would bring the sum back in range. | `VLOAD`, `DOT`, `STORE`. Interp. |
| `cross(a, b)` of two `vec`s | `vec<dp>` at B(a+b), units multiplied, as the interpreter's `VXV` gives it: each component two products differenced. A `vec<sp>` is widened to `vec<dp>` first. Checked: a component that overflows fails with 03001; under `continue` the result is what `VXV` left, the overflowed component's exact difference less one, wrapped. `saturate` doesn't apply to `dot` or `cross` (E0601). | `VLOAD`, `VXV`, `STORE`. Interp. |
| `abs(v)` of a `vec`, its length | `dp` at the vector's scale, in its unit, as the interpreter's `ABVAL` gives it: the square root of the sum of the truncated squares, within `agc::interp::ABS_ERROR` units of its last bit of the exact length (a vector so small that its squares all truncate to zero has length 0). A `vec<sp>` is widened to `vec<dp>` first. Checked: a length of 1 or more at the scale (the squares' sum overflows) fails with 03001 and gives the largest `dp`. `saturate` doesn't apply (E0601). | `VLOAD`, `RTB VAGREE`, `ABVAL`, `STORE`. Interp. |
| `unit(v)` of a `vec`, its direction | `vec<dp<B1>>`, dimensionless, as the interpreter's `UNIT` gives it: each component divided by the length, within `agc::interp::UNIT_ERROR` units of its last bit of the exact one for a vector of a fair size. A short vector is less accurate, as its squares' truncation is a larger part of their sum (a vector of a few hundred units of its last bit can be off in the third digit). A `vec<sp>` is widened to `vec<dp>` first. Checked: a length of 1 or more at the scale (the squares' sum overflows), or a vector too short to divide by (zero, or one whose squares sum to under 3·2^14 units of the sum's last bit), fails with 03001 and gives a zero vector. `saturate` doesn't apply (E0601). | `VLOAD`, `UNIT`, `RTB VAGREE`, `STORE`. Interp. |
| `sin(x)`, `cos(x)` of an `sp<B-1, rev>` | `sp<B0>`, dimensionless: Luminary's single-precision sine and cosine, within 2 units of its last bit of the exact one (`sin_and_cos_match_known_angles`), and ±1 as 16383/16384. Another scale, a number without `rev`, or a `vec` is E0110; convert it with `as`. | `TC SPSIN` or `TC SPCOS`, under `INHINT` in a job, as the routine keeps its state in TEMK and SQ; the program has the 32-word routine, in bank 03, and the two words only when it calls them. Basic, so it runs anywhere. |
| `sqrt(x)`, `asin(x)`, `acos(x)` | `sqrt` of B2k is Bk, and a negative argument is a check failure (the interpreter's 1302). `asin` and `acos` take B1 and give `rev`. | Interp |

**The scale of a quotient** is the scale of what it's assigned or converted to: `let t: Seconds =
h / v` divides straight into `Seconds`, and so does `(h / v) as Seconds`. That's how Luminary
programmers chose their quotients, by shifting the dividend first. With no type from context it's
B(a−b). Either way, a quotient that doesn't fit its scale is a failed division guard (section 3.2).

Scalar `sp` and `dp` arithmetic is all basic except `D * D` and `D / D`.

### 3.2 Checked by default

Each of these is a **failed check**, handled by the error policy (section 10), unless the compiler
proves it can't happen:

- **Overflow of `+` and `-`.** It's detected with `TS`, which skips the next instruction when A
  holds an overflow. The check costs two words (`TCF +2`, then `TC ALM`) and one instruction (one
  MCT) on the no-overflow path.
- **Division whose quotient wouldn't fit.** The AGC's `DV` silently returns garbage when
  |dividend| ≥ |divisor| after scaling. The compiler compares the magnitudes before the `DV`.
  The interpreter's `DDV`, for a `dp` divisor, finds it itself and sets OVFIND.
- **Division by zero** (±0).
- **A narrowing `as`** that loses range.

There are two ways to say what should happen instead, and both are written where the arithmetic
is (section 5.2):
- **`saturate(e)`**: the outermost operation of `e` saturates instead of failing. It saturates at
  the limits of its result type, which for a ranged type are the declared range. `saturate(a +
  b)`, `saturate(h / v)`, `saturate(x as Accel)`. Division by zero gives ± the maximum, with the
  dividend's sign. A product can't fail, but converting it into a place can, so `saturate(a * b)`
  converts the product into the type of the place it goes, as a quotient is scaled into it, and
  saturates there: `let thr: Thrust = saturate(lm_mass * a)`. With no such type, as for a
  `set_raw` value or an operand, it's an error (E0601): write `saturate((a * b) as T)`. This is the normal choice in control laws, and it's what Luminary's DAP does by
  hand.
- **`wrap(e)`**: the outermost `+` or `-` of `e` wraps, as ones' complement does. For counters
  that are meant to wrap, such as the PIPA counters.

Only the outermost operation changes. In `saturate(a + b + c)`, the inner `a + b` is still
checked. `clamp(x, lo: a, hi: b)` is an ordinary bound, not a failure handler.

**Range analysis.** The compiler tracks the range of every expression. It starts from:
- the ranges of types, including declared ranges (section 2.5);
- literals and constants;
- `clamp` and `saturate` results;
- conditions on the current path (inside `if remaining > 0`, `remaining` is at least 1).

The ranges are intervals, one per value, and nothing relational: inside `if a < b`, `a` is below
`b`'s largest value and `b` above `a`'s smallest, but `b - a` is still anything their intervals
allow. A value that keeps growing round a loop widens, after two rounds, to the next of 0, its
type's declared range and its scale's limits. That keeps what the compiler proves predictable.

It omits checks it can prove unnecessary, so safety doesn't cost fixed memory where it isn't
needed. A check that can be proved always to fail is a warning, because the code may be on a path
that never runs, and the check stays in. A `var` or value is known
only by its type's range after it's assigned. The build's report lists every check that remains,
so the programmer can see where failures can still happen.

### 3.3 Minus zero

Ones' complement has a −0. It arises from arithmetic (adding a number to its negative gives −0, and so does negating +0) and in a `dp` whose two words have different signs. All comparisons treat ±0 as equal, so
`x == 0` is true for both, and the compiler normalises a `dp`'s signs where it matters. Values
read from hardware are normalised to +0 when they're stored. Only `@asm` can observe −0.

### 3.4 The interpreter

`D * D` and `D / D` (on their own or a component of a `vec`), `mat` operations, `dot`, `cross` and the math functions compile to Luminary's
interpreter: `TC INTPRET`, packed opcode pairs, `STORE`/`STODL`, the push-down list and `EXIT`.
The developer doesn't choose which code runs where; the compiler does, from the types.
Interpretive code runs only in a job that has a VAC area (section 8.1). Using an interpretive
operation in a `task` or an extended verb is a compile error; a verb that needs one starts a job.
Basic `sp` and `dp` arithmetic, including element-by-element `vec<sp>`, is allowed everywhere.

The interpreter keeps intermediate results on the push-down list in the job's VAC area, which is
small: the VAC area is 43 words, but the interpreter keeps its index and result registers in the top 9, so 34 are usable, and Luminary never checks. The compiler works out how deep each interpretive
expression goes. One that doesn't fit is a compile error that names it; splitting it with a `let`
fixes it.

```moonshot
let g: vec<dp<B2, m/s2>> = unit(r) * (-GM_MOON / dot(r, r));
```

## 4. Control flow and locals

```moonshot
let a = 3;                         // immutable local; the type is inferred or written
var n: int = 0;                    // mutable local
n = n + 1;

if h < 150.0m { … } else if h < 1_000.0m { … } else { … }

match mode {
    Mode::Auto     => …,
    Mode::Attitude => …,
}                                  // must be exhaustive

for i in 0..2 { … }                // 0, 1 and 2: ranges are inclusive; the bounds are constants

while not converged bound 8 {      // at most 8 iterations
    …
} else {                           // optional: runs if the 8 run out while `not converged` holds
    …
}

let limit = if heavy { 2.0m/s } else { 3.0m/s };   // `if` and `match` are expressions
```

- Every `while` declares `bound N`, a constant. A loop that should run forever (a guidance cycle)
  is a state that goes to itself (section 6), not a `while`.
- When the bound runs out while the condition still holds, the `else` block runs if there is one.
  Otherwise it's a failed check, handled by the error policy (section 10). So running out is always
  caught, and can be handled where the loop is.
- A block's value is its last expression, written without a semicolon. Both arms of an `if` used
  as a value must have the same type, and the `else` is required.
- There's no `break`, no `continue`, no early `return` from a state, and no `goto` inside a `sub`.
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

- Arguments are named at the call site: `clamp_rate(r: x, limit: 3.0m/s)`. Order doesn't matter.
  Every argument is required. All arguments are evaluated left to right, as written, before the
  call. That's already true today.
- A `sub` runs to completion. It can't `goto` or `start`.
- A `sub`'s workspace (return address, parameters, locals and temporaries) is static erasable.
  **The compiler makes one copy per context that can reach the sub** (section 8.4), unless the
  sub is yield-free: neither it nor anything it calls can yield or switch jobs. A sub called from
  two jobs, or from a job and a task, therefore can't corrupt itself, even if a job switch
  happens in the middle of a call. A yield-free sub's workspace is only live between its call and
  its return, with no job switch between, so every job context shares one copy of it, code and
  workspace, when its code would come out the same in each (it reads no job's own words); the
  interrupt context keeps its own (section 11). The AGC's basic instructions have no base
  register, so they name a workspace's addresses directly, and each other copy of the workspace
  needs its own copy of the code. That costs fixed memory, which the memory report shows per sub.
- A sub's effect (section 6.4) is inferred from what it calls.

### 5.2 Intrinsics

Intrinsics are built into the compiler. They take their first operand positionally, like an
operator, and any further arguments by name:

| Intrinsic | Meaning |
|---|---|
| `abs(x)`, `dot(a, b)`, `cross(a, b)`, `unit(v)` | math; `dot` and `cross` take both operands positionally |
| `sin(x)`, `cos(x)` | single-precision sine and cosine, basic code (section 3.1) |
| `sqrt(x)`, `asin(x)`, `acos(x)` | interpretive math (section 3.1) |
| `saturate(e)` | the outermost operation of `e` saturates instead of failing (section 3.2) |
| `wrap(e)` | the outermost `+` or `-` of `e` wraps (section 3.2) |
| `clamp(x, lo: a, hi: b)` | the result has the type of `x`, with its range narrowed to [a, b] (section 2.5). Literal bounds take the type of `x`. Constant bounds out of order are an error; bounds out of order as the program runs give `b`. |
| `alarm(code)`, `check(cond, alarm: code)` | section 10 |

On a `vec`, every operation and intrinsic that makes sense element by element works element by
element: `wrap(a - b)` on two `vec<int>` wraps each component.

## 6. States and restarts

A state is one restartable step of a job. It's the language's unit of "what survives a restart".

> **A state is its parameters. A restart runs the state the job is in again, from the top, with
> the arguments it was given.**

```moonshot
state countdown (remaining: int, tick_at: time) {
    …
}
```

### 6.1 The rules

1. **A state has parameters and a body.** There's no other memory of the state: what survives a
   restart is exactly its parameter list. A state that takes nothing is `state main () { … }`.
2. **Parameters are read-only in the body** (E0111). They change only by `goto`. Locals (`let`,
   `var`) are scratch: they last one run of the body and are rebuilt after a restart.
3. **The body runs top to bottom, and a restart runs it again from the top.** A state has one
   restart point, its entry. A restart throws away everything the body did since, so a half-run
   body leaves no trace in erasable memory. A job's writes to `shared` data (section 8.3) are
   kept the same way: they take effect only when they're saved with its `goto`.
   Each restart point is a row of the job's resume table, and the job's resume word holds the
   point it's at: its start, each state's entry (arms and waits too), and the abort state if a
   `goto abort` enters it. A job has at most 511 (E0817): its resume table, a `2CADR` a point,
   is in one bank (docs/runtime.md, section 2).
4. **Every save is journaled.** `goto S(args)` lowers to three steps:
   1. **Stage.** Evaluate the arguments into the job's staging area. This may read the current state's parameters freely, so `goto
      countdown(remaining: remaining - 1)` works. It's interruptible, and it can fail: a restart
      here runs the old state again, and nothing has been saved.
   2. **Save.** The compiler emits the copy and the phase change as a *save routine*: copy the
      staged arguments into S's parameters, and the working copies of shared
      data into the shared data, then write S's entry point in the job's resume word. The job
      then saves under one `INHINT`, through the runtime's `SAVE`, in three steps:
      1. **set** the job's *save-pending* word to the routine's CADR, in one `TS`, after
         staging is complete;
      2. **call** the routine;
      3. **clear** the word.

      Then `RELINT`.
   3. **Enter.** Jump to S's entry.

   GOJAM ignores `INHINT`, so a restart can land in the middle of the copy. The restart path checks
   each job's save-pending word before it resumes any job. If the word is set, staging was
   complete, because it's filled before the word is set. The restart path calls the routine
   again, so it redoes the very copy and resume-word write that were interrupted.
   A restart therefore sees either the old state whole or the new state whole. The routine copies
   so that running it twice does what running it once did: it reads only staging words, so in a
   `goto` of a state to itself an argument that reads another parameter is staged in a word of its
   own first.

   This is a write-ahead journal with a single entry. It costs one word per job plus a staging
   area per job, which all the job's states share. A save routine writes the resume word with one
   `TS`, so it needs no temporaries and leaves interrupts as it found them.

### 6.2 Moving on: `goto`

| Form | Meaning |
|---|---|
| `goto S(a: x, b: y)` | Save `S` and its arguments, then run `S`. |
| `goto S(a: x, ..)` | The same, with every argument not named unchanged. Only for a `goto` to the same state (E0808). |
| `goto wait(for: d) then goto S(…);` | Wait `d`, then run `S`: `wait` is a state, and the arm goes on (section 7). |
| `goto wait_until(time: t) then goto S(…);` | Wait until the mission time `t`, then run `S`. |
| `goto S(…) else { … }` | Check `S`'s `requires` on the arguments first, and run the block instead if they don't meet it (section 6.5). |
| `goto abort(alarm: c)` | stage `FAILREG` with the code and the program to select (`ABTSTAGE`), then `ABTGO`: set the abort path's word to the root, and the path copies `FAILREG` in, lights PROG (`ABTCOMIT`), ends the root and selects the abort program (`SELECTP`); a restart finishes it |
| `goto restart(alarm: c)` | Record the alarm and restart the computer: the state runs again from its entry (section 6.6). |
| `goto $tests::pass` | A test program has passed: record it and end, as `done` does (section 6.6). |
| `goto $tests::fail(code: n)` | A test program has failed, with the constant code `n`: record it and end. |
| `done` | End the job. |

`goto S;`, with no parentheses, is `goto S()`, for any state: the program's own, the runtime's
or a test's (`goto $tests::pass;`). It takes `else` and `then` as any `goto` does
(`goto ask then { … }`, `… then goto check;`). To a state with parameters it gives none, so it's
the usual missing-argument error (E0203), whose help says to write them in parentheses.

- `goto` moves to another state of the same job, or to the same state. Every parameter gets an
  argument, by name, or kept by `..`. In a self-`goto` a kept argument is already in place, so
  the save copies nothing for it.
- **The arguments are worked out first, in the old state.** That can fail. If it does, a restart
  runs the old state again, and nothing has been saved.
- **A wait is a state of its own** (section 7): `goto wait(for: d) then goto S(…)` saves the
  due time, and once it has passed `wait` exits and its arm goes to `S`.
- **Repeating is a `goto` to the same state.** There's no loop-with-a-wait construct. A cycle that
  runs for ever, a counted sequence and a guidance loop are all a self-`goto`:

  ```moonshot
  state countdown (remaining: int, tick_at: time) {
      display_value = remaining;
      if remaining <= 0 {
          done;
      }
      goto wait_until(time: tick_at) then goto countdown(
          remaining: remaining - 1,
          tick_at: tick_at + 1s,
      );
  }
  ```

  Passing `tick_at + 1s` gives a fixed one-second cadence that restarts don't stretch.
- **Loops inside a body are still allowed** (`for`, `while … bound N`), but they can't wait.
  Waiting is always between runs of a state.
- `done` ends the job (`ENDOFJOB`), which writes 0 in its resume word with one `TS`, under
  `INHINT`, so a restart sees either the job still in its last state or the job gone, never a
  finished job that runs again. The memory of its parameters can then be reused. The runtime
  ends the program when no job is left (docs/ir.md, `Done`).
- A path through a state body that reaches the end with no `goto` or `done` is a
  compile error.

### 6.3 Procedures in phases

A procedure with several stages is one state with a phase parameter, or several states. `match`
must be exhaustive, so the compiler checks that every phase is handled. This is the shape of
Luminary's own restart tables, where a job's progress is a phase number in its restart group.
examples/phases.moon runs this one:

```moonshot
enum Phase { Ullage, Ignite, Thrust, Shutdown }

state descent_burn (phase: Phase, left: int, lit: time, impulse: int) {
    match phase {
        Phase::Ullage => {
            set_ullage(on: true);                         // a discrete: repeatable
            goto wait(for: 1s) then goto descent_burn(phase: Phase::Ignite, ..);
        }
        Phase::Ignite => {
            set_engine(on: true);
            set_ullage(on: false);
            goto descent_burn(phase: Phase::Thrust, lit: $clock::now(), ..);
        }
        Phase::Thrust => {
            if left <= 0 {
                goto descent_burn(phase: Phase::Shutdown, ..);
            }
            let pulses = trim_pulses(left: left);
            let next_left = left - 1;
            let next_impulse = impulse + 3;
            commit fire_trim(pulses: pulses);
            goto wait(for: 50cs) then goto descent_burn(
                phase: Phase::Thrust,
                left: next_left,
                impulse: next_impulse,
                ..
            );
        }
        Phase::Shutdown => {
            set_engine(on: false);
            done;
        }
    }
}
```

`left - 1` can come after the `commit`: `left` is at least 1 on that path, so range analysis proves
it can't overflow (6.4).

What a state needs on entry, the state that does the `goto` works out, or the body does on each
run: there are no initialisers.

### 6.4 Effects

An effect is what a call does to the world outside the program's erasable memory. For AGC programs
the question that matters is: **what happens if a restart makes it happen twice?** There are two
answers, so two classes:

- `repeatable`: doing it again is harmless. That covers reads (the clock, a sensor's last sample)
  and writes of an absolute value (the throttle command, an engine-on discrete, a display
  selection, an alarm). Allowed anywhere. The optimiser may drop a repeatable call whose result is
  unused, but never merges or moves one, because a read of the clock or a sensor gives a different
  answer at a different time.
- `once`: doing it again does more, because it's incremental or irreversible, such as gyro
  torquing pulses or CDU drive pulses.

`repeatable` covers both reads and absolute writes: the optimiser doesn't move reads, so
nothing in the language treats them differently.

**A sub declares its effect in its signature**, after the parameters and before the return type,
as Swift writes `async throws`. Repeatable is the default and isn't written:

```moonshot
sub fire_jets(pulses: int) once { … }
sub torque(axis: Axis, pulses: int) once -> int { … }
sub pulses_for(cycles: int) -> int { … }      // repeatable
```

- The effects are a list between `)` and `->`. Today `once` is the only one. Later ones (say,
  `interp` for a sub that uses the interpreter) go in the same list, space-separated, in a fixed
  order. An unknown word, a repeated one, or `repeatable` written out is an error (E0413).
- A runtime function declares its effect the same way in the runtime's interface (section 18,
  docs/runtime.md section 5), by whoever writes the binding. The compiler can't tell from
  Luminary's assembly whether a write to an output is absolute (the throttle) or incremental
  (gyro torquing pulses), so someone has to say.
- A plain `@asm` is `once`. `@asm(effect: repeatable)` says it isn't (section 13).
- **A sub that commits must say `once`** (E0411), so that its callers commit too. A sub declared
  `once` that never commits is a warning (W0004): the declaration may be deliberate, but it's
  probably stale.

Along with the effect, each runtime function declares what the analyses need and the compiler
can't see inside it: its worst-case cost, whether it uses the interpreter, and which contexts may
call it. For code written in Moonshot the compiler works all three out itself.

**Calling a `once` function, or running a plain `@asm`, takes `commit`** (E0410). `commit` means
*I am committing to this critical action*. It's the call-site half of the declaration, as
`unsafe { }` is to `unsafe fn`:

```moonshot
commit fire_jets(pulses: n);

let sent = commit torque(axis: Axis::Y, pulses: n);   // the single form is an expression

commit {
    fire_jets(pulses: n);
    torque(axis: Axis::Z, pulses: m);
}
```

- `commit f(…)` is an expression: its value is the call's.
- `commit { … }` is a statement with no value. To get a value out, assign a `var` declared before
  it. It can hold any statements, including `if` and `match`: `commit` is permission, not
  protection, and the rule below applies inside the block as much as after it. Names declared in
  it are local to it.
- `commit` is needed inside `once` subs too, like Rust 2024's `unsafe` blocks inside an
  `unsafe fn`: every action has `commit` where it happens.

  ```moonshot
  sub fire_jets(pulses: int) once {
      var n: int = pulses;
      commit {
          @asm CA (n);
          @asm TS (n);
      }
  }
  ```

- `commit` on a repeatable call, or around a block with nothing `once` in it, is a warning (W0005,
  "`commit` isn't needed"), like Rust's `unused_unsafe`. That keeps the keyword meaningful.
- `commit` adds no code. It's a checked marker.

**What the compiler proves: a committed action can't happen twice because of a failure in the
program.** After a restart, the state's body runs again from the top. So from a committed action to
the state's `goto` or `done`, nothing may fail (E0412, "`fire_jets` could fire twice"). That
covers the code after the action, the `goto`'s arguments included, later statements
in the same `commit` block, and, in a `once` sub, what follows its action up to its `return` (the
rule at the sub's caller covers the rest, where the call is the action).

- What can fail: a checked operation range analysis doesn't remove (overflow, divide by zero, a
  narrowing `as`, a `while` bound running out with no `else`), `check`, and a call to a sub that can
  fail.
- What can't: moves, comparisons, branches, arithmetic that range analysis proves safe, `saturate`
  and `wrap`, `alarm` (which never aborts), and calls to subs that can't fail. `wait(for: d)` can't fail (its
  due time wraps, as the mission clock does); `wait_until(time: t + 1s)` can.
- The rule runs after range analysis, so it sees what range analysis proved: a branch that always
  goes one way is followed that way only.

**What it can't promise.** A hardware restart (a power transient, a parity fail, the Night
Watchman) can land between the action and the save, and repeat the action. No language can prevent
that: an effect on the outside world can't be part of a save to erasable memory. The window is the
few instructions between the action and the save, and a burst of restarts can repeat it several
times. So `once` functions in the runtime are designed to tolerate repeats where they can, for
example by journaling a pulse count before issuing it.

A task can't `commit` (section 8.2, E0906): a restart in it runs its `run` again from the top, so
nothing could stop it repeating the action.

The common runtime operations aren't `once`, because the runtime records them as part of the
save:
- `$core::arm`, `$core::disarm` and `$task::schedule_at`;
- `$core::start` and `$core::stop`;
- the timer wake of a wait, `wait` or `wait_until`.

The restart path re-establishes them (sections 7 and 8.2) from each job's resume word and the
armed timer entries.

### 6.5 Preconditions: `requires`

A state can say what its parameters must meet, after its parameter list, as a braced list of
conditions:

```moonshot
sub descending(rate: Rate) -> bool {
    return rate < 0 cm/s;
}

state descent (alt: Altitude, rate: Rate, phase: Phase) requires { descending(rate: rate) } {
    …
}
```

- **Each condition is a `bool` expression over the state's parameters.** It sees nothing else,
  not even a module-level `var` (8.3), which can change before the state runs, and it may call
  only repeatable subs: no `commit`, no `once` call, no `var` read (E0810). `main` can't have a
  `requires`, since nothing goes to it (E0109). A condition that is false whatever the
  arguments, such as `false`, is a warning (W0006): no `goto` can enter the state.
- **The conditions must all hold**, as if joined by `and`. They go in one `requires { … }`,
  separated by commas, with the braces even for one; a bare `requires a`, or a second
  `requires`, is an error (E0814). A long header reads best with one parameter a line, one
  condition a line, each list with a trailing comma, and each closing bracket on the line of
  what follows it, as with `} else {`:

  ```moonshot
  state descent (
      alt: Altitude,
      rate: Rate,
      phase: Phase,
  ) requires {
      alt > 0 m,
      descending(rate: rate),
  } {
      …
  }
  ```

  Each condition is proven on its own (below), and the check runs only the ones that aren't.
- **It's checked at each `goto` into the state, on the arguments, before anything is saved.** The
  arguments are worked out, then the check runs, then the save. A failed check
  has saved nothing: the state the `goto` is in is still the current one.
- **`goto S(…) else { … }` says what happens when the check fails.** The `else` runs instead of the
  `goto`, and like Swift's `guard`, every path through it must leave the state, by `goto` (to a
  state, `abort` or `restart`, section 6.6) or `done` (E0812). `alarm(…)` isn't enough: it
  records the alarm and goes on (section 10.1).

  ```moonshot
  goto descent(alt: a, rate: r, phase: Phase::Brake) else {
      goto hold(alt: a);
  }
  ```

- **A `goto` with no `else` must be proven to meet each condition (E0811).** The compiler accepts
  two proofs, either one for each condition, and nothing that needs logical reasoning:
  1. range analysis shows the condition can't fail: from the types of the arguments, constants,
     or the branches around the `goto` (`if n > 1 { goto count(n: n - 1); }` into a state that
     `requires { n > 0 }`). It reads the condition with the arguments in its parameters' places,
     but doesn't look inside a sub it calls;
  2. an `if` around the `goto` tests the condition itself, with each parameter replaced by the
     `goto`'s argument for it, and nothing the test reads is assigned inside the `if`. The `else`
     of `if not test` counts too. `if descending(rate: r) { goto descent(…, rate: r, …); }`
     needs no `else`. Into a state that `requires { a, b }`, `if a { if b { goto … } }` proves
     both, but `if a and b` proves neither.

  An `else` the compiler proves can never run, either way, is a warning (W0007). An `else` on a
  `goto` into a state with no `requires` is an error (E0813).
- **Self-`goto`s follow the same rules.** `goto descent(rate: rate + 4, ..)` checks the new
  arguments; entering the state already proved the old ones, but the compiler doesn't use that.
- **A restart doesn't check again.** On a restart, the state runs again with its saved arguments,
  which met the `requires` when they were saved.
- **The check is code at the `goto`, and costs only there.** It's the conditions not proven,
  inlined at the `goto` with the arguments in the parameters' places. A proven check compiles to
  nothing. A check is a branch, not a failure (section 6.4): a `goto … else` after a committed
  action is fine, since both ways leave the state. What the check runs can still fail, such as
  an overflow in it that range analysis can't remove, and then E0412 applies as anywhere else.

### 6.6 Ending on purpose: `goto abort` and `goto restart`

Two states come with the runtime. Every program can name them without declaring them, and none
can define a state or sub of either name (E0101):

```moonshot
goto abort(alarm: ALM_NO_LOCK);        // record the alarm, light PROG, make the outputs safe, end
goto restart(alarm: ALM_SENSOR_HUNG);  // record the alarm and restart the computer on purpose
```

- **Each takes one argument, an alarm code,** with the same rules as `alarm(…)`: a program's own
  code, as a literal or an `int` `const`, not the compiler's checks or the runtime's (E0602,
  section 10.1). Neither takes `..` (E0808) or has a `requires`, so an `else` on
  either is E0813. Only a state can use them, like any `goto` (E0806).
- **`goto abort` ends the root that runs it and selects the program's abort program, and records
  its alarm once.** Under `INHINT` the state stages what `FAILREG` will hold with the code added,
  as `ALARM` adds one, and the program the abort selects: the selected program's `abort`, or the
  selection as it is while an abort program is selected (section 9.1). Then it sets the abort
  path's own save-pending word to the root and runs the path: it copies the staged words into
  `FAILREG`, lights PROG, ends the root, selects the staged program and clears the word. A
  restart before the word is set runs the state again, which stages the same words again; one
  after it finishes the path, so the alarm is recorded once and the program selected once,
  wherever a GOJAM comes. The select stops whatever the abort program doesn't list and starts
  its jobs, which make the outputs safe (section 10.2); jobs and tasks in no program go on.
- **`goto abort` is always safe after a `commit`.** Nothing after it runs the state again, so
  nothing committed fires twice.
- **`goto restart` is a software restart (`BAILOUT`).** It records the alarm and resumes every
  job at its restart point: the state runs again from its entry, with its saved
  arguments. That's what the 1202s did on Apollo 11, but on purpose, for a fault a fresh run of the
  state may clear. Since the state runs again, a `goto restart` after a `commit` is E0412, as any
  failure there is: the restart would run the action again. Abort instead.
- **A restart that comes back to the same `goto restart` loops,** so the state needs a condition
  that changes across restarts, such as the clock or an input. More than three restarts with no save
  between escalate to an abort with alarm 1110 (section 10.3).
- **Both end a path,** so a `goto … else` block (section 6.5) may end in either.

With no root running (a check failing in `PROGINIT`), an abort is of the whole program
(`ABTALL`): the restart finishes it by ending every job and task and selecting P00. A program
ends at `EXIT` once nothing is left to run, as after `done`: a test stops there, and the rope
selects P00 and idles with the DSKY live (docs/runtime.md, section 6).
`alarm(code)` and `check` stay what they were: they record an alarm and the state goes on (or not,
by the error policy), where `goto abort` and `goto restart` always leave the state.

**Tests end in a state too.** `goto $tests::pass;` ends a test program as passed, and
`goto $tests::fail(code: n);` as failed, where `n` is a constant from 1 to 16383 that says which
check failed (E0208 outside that, E0504 if it isn't a constant). Each records how the program
ended, in `TESTEND` and `TESTFAIL`, both words with one instruction, and then ends like `done`,
so a restart after it finds the program done and the words written. Like `done`, it ends only
its own job: the program reaches `EXIT` once every job has ended and no task is armed, so a test
with a periodic task disarms it (and stops its other jobs) before `goto $tests::pass`. A run that
went to `$tests::pass` but never reached `EXIT` says so. Neither has parameters to
keep or a `requires` or exits, so `..` (E0808), an `else` (E0813) or a `then` (E0420) after one
is an error, and only a state can use them (E0804). The test harness fails a run that ends in
`$tests::fail`, with its code, whatever the test's header expects, and `moonshot run` reports it
([testing.md](testing.md)). The same `then` check applies to `goto abort` and `goto restart`.

### 6.7 Exits and `goto … then`

A state can end in one of several named ways, and whoever went to it says what comes next on
each. docs/proposals/state-exits.md (sections 3–6) has the reasoning; examples/exits.moon shows
it running.

```moonshot
state await_lock(
    until: time,
    polls: int,
) exits {
    locked(alt: int),
    timed_out,
} {
    if radar_locked(polls: polls) {
        exit locked(alt: radar_altitude(polls: polls));
    }
    if $clock::now() >= until {
        exit timed_out;
    }
    goto wait(for: 10cs) then goto await_lock(polls: polls + 1, ..);
}

state main() {
    goto await_lock(until: $clock::now() + 1s, polls: 0) then {
        locked(alt) => { goto descent(alt: alt); },
        timed_out => { goto abort(alarm: ALM_NO_LOCK); },
    }
}
```

- **`exits { … }` declares the ways out,** each a name with optional typed values. It goes
  between the parameters and the body, before or after `requires`, once (E0814), and every list
  in the header takes a trailing comma. `main` has none (E0109), and a sub can't have them.
- **`exit name(values);` ends the state,** like `goto` and `done`, and only in a state that
  declares that exit (E0422). Its values are checked like a `goto`'s arguments. It is a save, so
  E0412 applies to it as to a `goto`.
- **A `goto` to a state with exits has `then { … }`,** with one arm per exit, each exactly once
  (E0421); one to a state without exits has none (E0420). `name(a, _)` binds or skips each value
  and `name(..)` skips them all. When the target has a single exit with no values,
  `then goto X(…);` is the one arm (E0426 otherwise). `else { … }`, if any, comes before `then`:
  it runs now, when the target refuses entry, and the arms run later, when it exits.
- **An arm is a state of its own,** named by place: `main.then.locked`, and
  `main.then.locked.then.settled` for one nested in it. A second `then` in the same state is
  `main.then2.…`. Those names appear in diagnostics, the build report and `restart-at:` lines. An
  arm sees the exit's values and the caller's parameters and locals it mentions, **taken when
  the `goto` ran**. `..` in an arm's `goto` fills the rest of the caller's parameters from those
  values. Every path ends in `goto`, `done`, `goto abort` or `goto restart` (E0423); it has no
  `commit` (E0424), so a restart in it simply runs it again. It has no exits of its own: an
  `exit` in an arm is an exit of the state it's written in, which must declare it (E0422), and
  the arm keeps that state's pending return to take it, as one that goes back to the state does
  (tests/programs/exits_from_arm.moon).
- **A state with exits can go to itself, or wait,** without losing them. `goto S(…, ..)` from S
  with no `then` hands the same pending return on, and so does an arm that goes back to its own
  state (E0420 if either writes a `then`), or exits it.
- **What's saved.** A `goto … then` saves, with the target's arguments, the site it came from:
  one word in the target. The caller's values its arms use stay where they are, in the caller's
  workspace, and the arms read them there, in place; so does the return an arm keeps, when the
  caller has exits of its own pending. Nothing writes the caller's workspace while the return
  is pending: only the caller's own body does, or a save into it. Going back into the caller
  with a `then` from the target, or from anything it goes to with one, is a cycle (E0425,
  below), and any other way on, a plain `goto` to another state (even the caller, which then runs
  afresh), `done`, `abort` or `restart`, drops the return, so none of its arms runs
  (tests/programs/restart/arm_caller_reentered.moon). The arm's own `goto` back into the caller,
  if any, is the first save that can write what it reads, so it copies an argument that reads
  another of the caller's parameters to a staging word first, as a `goto` to itself does
  (arm_swaps.moon). `exit` dispatches on the site word to that site's arm, saving the exit's
  values into the arm's parameters in one journaled save, and the return is used up. A cycle of
  `goto … then` through arms would need unbounded memory, so it's an error (E0425). `moonshot
  report` lists what each site saves.
- **Restarts.** A restart in the target runs the target again with its return; one in the exit's
  save runs the target again if the save hadn't finished and the arm if it had, with the same
  values, like any journaled `goto`; one in the arm runs the arm again. The programs in
  tests/programs/restart/exits_*.moon and exit_from_arm.moon force a GOJAM at each.

Lowering: arms are HIR states pushed after the declared ones; in MIR a state with exits takes a
hidden parameter after its own, `$site`, and `exit` is one `Exit` terminator on it, with a block
for each site, the `goto` to that site's arm. Lowering numbers the sites of each state in each
job or task that makes them, from 0, and an `exit` with more than one jumps through a table: it
indexes the `CADR`s of the sites' save routines by the site word, saves through the one it picks,
and goes on at the point that save committed (the runtime's `RESUMEGO`). So a site costs its table
word, its save routine and the constant of its point, five words, so stdlib `wait` with 200
callers fits a bank. An arm's parameters are the exit's values, then what it captures and the
`$site` it keeps, read in place (`Body.in_place`): each names the slot of the state the arm
is written in (or that state's own home, for a nested arm), no `goto` writes it, and it takes no
words of the arm's workspace.

## 7. Waiting: `wait` and `wait_until`

A job waits only between two runs of a state, in a state that waits: the runtime's `wait` and
`wait_until`, which every program can go to. Their arms go on when the time comes:

```moonshot
goto wait_until(time: tick_at) then goto countdown(remaining: remaining - 1, tick_at: tick_at + 1s);
goto wait(for: 50ms) then goto settle(samples: samples + 1);
```

They're states with one exit each, declared in the compiler's `<stdlib>/waits.moon`:

```moonshot
state wait (due: time) exits { elapsed, } { … }
state wait_until (time: time) exits { reached, } { … }
```

- `wait(for: d)` saves its due time, `$clock::now() + d`, not `d`. The sum wraps as the mission
  clock does, at 2^28 cs (about 31 days), so it can't fail; `d` is a time (E0118). `for` is the
  argument's name; inside, the parameter is `due`.
- `wait_until(time: t)` takes a `time` (E0118), and saves it as it is.
- **The due time is the wait's parameter**, saved by the `goto` into it like any argument, with
  the arm's site; the arm reads the caller's values in place (6.7). The wait's entry sleeps until
  it, through the scheduler's `SLEEPJOB`: it arms the job's own wake entry on the timer list for
  that time, and the job sleeps until T3RUPT wakes it. If the time has passed, the wait exits at
  once. Every job has its wake entry in its slot, so waits need no table of their own.
- **A restart while the job waits re-arms the same wait**, for the time that's left: a timer
  doesn't start from zero. **A restart after the wait exits runs the arm without waiting
  again**: the exit's save has moved the job on.
- The arm is a state like any other, so what it goes to after the wait has no wake time and no
  wait of its own: a state waits only by going to `wait` or `wait_until`. Range analysis knows
  what an arm captured as the caller knew it at its `goto`s, since the arm reads it in place, so
  a check removed before the wait stays removed in the arm (16.7).
- `wait` and `wait_until` are names a program can't use for its own states (E0101).

There's no "wait for a condition". A job that should react to something polls it on its own
cycle, or a periodic task that sees it `start`s a job (section 8.2), which is how Luminary does
it. Waiting for the crew is open (section 9.4). Higher-priority jobs run in the middle of a long
computation at the priority checks the timing analysis inserts inside long bodies (section 8.1),
and a long computation is split into phases (6.3).

## 8. Jobs, tasks and shared data

[docs/proposals/jobs-and-scheduler.md](proposals/jobs-and-scheduler.md) settles how jobs, tasks
and programs are declared, started and scheduled, and its section 10 the order they're built in.
Jobs (8.1), tasks (8.2) and the data they share (8.3) follow its steps 1 to 3, and programs
(9.1) its step 4. The `DSKY` job (8.4) follows docs/proposals/dsky.md.

### 8.1 Jobs

A job is a state machine the runtime's scheduler runs (docs/runtime.md, section 7): a row of the
job table with a priority, a resume word that says which of its restart points it's at, and a
slot for its registers. A `job` declaration makes one. Its header gives values for the fields of
the built-in type `Job`, and its block holds its states and subs:

```moonshot
const ROD_PRIORITY: int in 1..31 = 22;

job ROD(priority: ROD_PRIORITY, on_error: OnError::Restart) {
    state start () {
        goto hold(commanded: 0, seen: 0);
    }

    state hold (commanded: int, seen: int) {
        goto hold(commanded: step(rate: commanded), ..);
    }

    sub step(rate: int) -> int {
        return wrap(rate - 1);
    }
}
```

- **The header** is an argument list of constants: a literal, a `const`, minus either, or an
  enum's variant. `priority` is an `int in 1 .. 31`, higher first, and has no default (E0203);
  `on_error` is an `OnError` (`Restart`, `Abort` or `Continue`, section 10.2), `Abort` if it's left
  out. `period` and `deadline`, the times the load check reads, are left out unless the job
  needs them (section 12.2). A value out of its field's type is the usual range error (E0208),
  and a name that isn't a field is E0201.
- **The block** holds states and subs only (E0901), and a state called `start` with no
  parameters (E0902): the job's entry. The scheduler enters a job there when it starts, and a
  state in the block can `goto start` like any other. A job is a singleton, so `start` takes no
  arguments.
- **A block's states and subs are its own.** They see the block's items and their module's, and
  nothing outside the block can name them (E0805), nor the job itself in an expression (E0104):
  handles come with the intrinsics.
- **`MAIN`** is every program's first job, declared in the prelude (`<stdlib>/job.moon`) at
  priority 20. Its `start` goes to `main`, so a program's `state main` is where it runs (E0109).
  A test build (docs/testing.md) joins a test side to the entry module, and its `MAIN` goes to
  the test side's `state test` instead, which starts the test's jobs and goes to `main`.
  A fresh start selects P00 (section 9.1) and starts `MAIN` and nothing else.
- **Starting and stopping.** `$core::start(J)` and `$core::stop(J)` make their requests in the body
  and take effect in the next save, with the state's own (proposal, 3.2). Starting a job that's
  running does nothing. A module-level state or sub reached from two jobs gets a copy per job.
- **Yields.** A job gives way to a higher-priority one only where the compiler yields (`CCS
  NEWJOB` / `TC CHANG1`): at each state's entry and the head of each loop. Phase 5's timing
  analysis checks their spacing against the Night Watchman's 0.64 s, and the TC Trap and Rupt
  Lock limits; scratch words don't survive a yield. Every program has at least two jobs, its own
  and the DSKY job (9), so every program yields. In a job
  that another job can restart (its `on_error` is `Restart`, or its code reaches `goto
  restart`), no loop yields from a state's first committed action to its save, nor does any loop
  in a sub called there. Every restart resumes every job from its own last save, so a job that
  ran inside that stretch and restarted would run the action again: 6.4's once rule, across
  jobs. Each loop left without a yield gets W0008, since no job of lower priority runs while it
  does, and the build report lists them. The proposal's 2.4 has an example.

### 8.2 Tasks

A task is a short piece of code the timer runs when it's due: an entry on the scheduler's timer
list (docs/runtime.md, section 7), run from T3RUPT with interrupts inhibited, between whatever
instructions a job was running. A `task` declaration makes one. Its header gives values for the
fields of the built-in type `Task`, and its block holds subs, one of them `run`:

```moonshot
type Count = int in 0 .. 100;

var samples: Count = 0;     // SAMPLE's

task SAMPLE (every: 2cs) {
    sub run() {
        samples = saturate((samples + 1) as Count);
        if samples == 5 {
            $core::disarm(SAMPLE);
        }
    }
}
```

- **The header** is constants, as a job's (8.1). `every` is a `time`; a task without it is
  one-shot. `on_error` is `Abort` or `Continue`, `Abort` if it's left out: `Restart` would
  restart in whichever job the task interrupted (E0907).
- **The block** holds subs only (E0901), and a `sub run()` with no parameters and no result, which
  nothing but the timer calls (E0906). A task's name is a `Task` value, for the intrinsics.
- **Arming.** `$core::arm(T, at: t)` makes `T` due at `t`, and `$core::disarm(T)` takes that back.
  Both are requests: they take effect at the caller's next save, a job's `goto` or `done` or a
  task's end, with its other requests. A save applies them in one order: stops, disarms, starts,
  arms. So a disarm written after an arm of the same task before one save would be undone by the
  arm, and is E0910 (as starting and stopping one job is E0904); a disarm then an arm moves the
  task. Arming a task that's already armed does nothing: its time stays. A periodic task stays on
  its grid, `t` and then every `every` on from it, until it's disarmed, but never starts in the
  past: armed at a `t` before now, its grid starts at now. A one-shot one runs once, and its end
  disarms it. `$task::schedule_at(which: T, time: t)` (`<stdlib>/task.moon`) disarms then arms,
  so it runs a one-shot task once at `t`, moving it if it was already armed; naming a periodic
  task is E0908, since the scheduler re-arms that on its grid. A fresh start arms nothing: `MAIN`
  arms what the program needs.
- **Order.** Tasks due together run back to back in one T3RUPT, in order of due time, and those
  due at the same time in row order. T3 and the clock count whole centiseconds, so a task can read
  `$clock::now()` a centisecond or two past its due time, and a restart just before it adds about
  one more.
- **Interrupt code.** Everything a task reaches runs in the interrupt context, which all tasks
  share: they can't pre-empt each other, so a sub reached from several tasks has one workspace
  copy for them all, and another for each job that reaches it (8.4). A task has no states, so it
  has no `goto`, `wait` or `done`, and its `run` is repeatable: it can't be `once` or commit an
  action (E0906, section 6.4). `@asm` it reaches can't `RELINT` (E0909), since interrupts don't
  nest. Its `run` can have a `@budget` (section 12.2).

**A task's end is a save.** A restart mid-task finds its entry still armed and due, so the task
runs again, once, from the top. So its stores to module-level `var`s wait for its end, as a
job's do for its saves (8.3), and its end commits them, with the entry's next due time and its
requests, in one save routine the restart path redoes. A restart sees every store of the task's run or none of
them, and a task can keep its own state from run to run, such as a count, with `x = x + 1`.

**Restarts.** The restart path relinks every armed entry. A periodic task whose due time has
passed runs once at once, and is then due at the first point of its grid not before now: runs
missed beyond the first are lost, never bunched. Every job's pending wait is re-armed by the wait
itself (section 7).

Hardware events, such as a click of the ROD switch, aren't tasks. The runtime handles them, as
Luminary does, and exposes what a program needs as a repeatable read, such as the running total
`$lm::rod_clicks()`. A job compares it with the total it last saw, so no event is lost and none is
counted twice.

[examples/tasks.moon](../examples/tasks.moon) has a periodic and a one-shot task.

**The digital autopilot is a task too.** The DAP is the LM's attitude control: about ten
times a second it compares the LM's attitude with the commanded one, fires RCS jets, and trims the
descent engine's gimbal. Like the rest of the flight software, the program writes it. Luminary
runs it from its own timer interrupt (T5RUPT) rather than the Waitlist, its T3 timer list, so its
timing doesn't depend on what else is queued. In Moonshot it's a task like any other, with
`timer: Timer::T5` to run it from T5RUPT instead of the timer list:

```moonshot
task DAP (every: 10cs, timer: Timer::T5) {
    sub run() {
        let c     = $imu::cdus();                               // the gimbal angles, read together
        let error = wrap(attitude_target - [c.x, c.y, c.z]);    // CDU angles wrap; illustrative law
        let t     = torques(error: error);                      // a program sub: a $rcs::Torque an axis
        $rcs::fire(yaw: t.yaw, pitch: t.pitch, roll: t.roll);  // repeatable: sets the jet channels
    }
}
```

It follows every task rule, and its stores are all or nothing. `$core::arm` and `$core::disarm`
arm and disarm it, but no timer entry is linked: while it's armed, every T5RUPT runs it, whatever
T3 has due, from the next one on (its `at:` doesn't move that). Its `every` is T5's period, at
most 10 cs, since the Rupt Lock check counts on T5RUPT that often, and a build has one T5 task at
most (E0924): T5 has one period and one handler. The runtime
only owns the T5RUPT dispatch (runtime/adapted/t5disp.agc), which sets TIME5 again each time and
runs the task while its entry is armed. A restart keeps the entry armed and leaves it off the T3
list, and T5 comes back with the restart, so the task runs again from its next period. For the
load check it is an interrupt: its run and T5RUPT's are one handler run, under the Rupt Lock, and
its share comes every period. [examples/dap.moon](../examples/dap.moon) has one. Guidance commands
the DAP through shared data, such as `attitude_target`, which a job writes and the DAP reads
untorn.

### 8.3 Shared data

Data shared between jobs is a module-level `var`, which any state or sub in the module can read
and assign:

```moonshot
var count: int = 0;

job COUNTER (priority: 5) {
    state start () {
        goto tally(n: 1);
    }

    state tally (n: int) {
        count = count + 1;
        if n < 3 {
            goto tally(n: n + 1);
        }
        done;
    }
}
```

- **One writer in each program.** Every store to a `var` is in one job's or one task's code,
  reached from its root (8.1, 8.2), of the roots that can run together, and a second one that
  stores to it is an error (E0905). Each task is a writer of its own. The others only read it.
  Roots some program lists run only while one of those is selected (9.1), so two that no
  program lists both can each write the `var`, as Luminary's P64 and P66 both set HDOTDISP. A
  root in no program, `MAIN` among them, runs in every program. A `var`'s writers are all jobs
  or all tasks, and share its working copy: a select stops one program's writer in the save
  that starts the next's, which loads the copy from what the stopped one last committed
  (tests/programs/restart/var_across_select.moon).
- **Initialised once.** Its first value is a literal, a `const`, or minus either, or a record,
  `vec`, `mat`, `Some` or `None` built of them (E0125 otherwise). It is assigned whole: a
  field, component or row of one is read, never assigned (E0131). The fresh start gives it that value
  (`PROGINIT`, before `MAIN` starts). After that it keeps its value across
  restarts. A program that needs a fresh value sets it itself.
- **A pad var is the ground's.** `pad var TLAND: time;` has no first value: the ground loads its
  words (a scenario's `EMEM` lines; a test's `// pad:` lines), and the fresh start, `PROGINIT`
  and restarts leave them alone. It is made of numbers, `sp`, `dp`, `int` and `time`, and
  records, `vec`s and `mat`s of them, since the ground can load any word (E0141). Otherwise it
  is a `var`: one writer, stores at the save, a working copy loaded from it at each entry. A read
  of one is its type's full range, whatever its writer stores. Pad vars are the first of the
  program's erasable, at `END-UE` (0270), in declaration order, and the build report's Pad load
  section (`--json`'s `pad`) gives each number's address, E-bank, scale and unit. A constant the
  ground never changes is a `const` (docs/proposals/pad-load.md).
- **Writes are transactional.** A store to a `var` takes effect at the writer's next save (a
  `goto`'s, a `done`'s or a task's end), as rule 3 saves parameters. So a reader sees only what a
  save committed, and a restart, which resumes the writer at its last save, drops what the body
  stored since. Most stores just wait for the save, which writes the stored value into the
  `var`. Where one can't, because the body reads the `var` after storing to it, stores to it in a
  `sub`, stores a parameter, writes the value's slot again, or stores different values on paths
  that meet before the save, the writer works on a working copy of its own: each of its states'
  entries (or a task's start) loads it from the `var`, and each save copies it back, so a restart
  drops it when the entry loads it again. Each `var` costs its words in erasable, and a working
  copy as many again; both count toward E0818, and the build report says which `var`s have no
  copy.
- **Reads are never torn.** Jobs switch only at yields (8.1), and saves run with interrupts
  inhibited, so a job never reads a `var` halfway through a job's save, however long it is. A
  task's end save can come between any two instructions, so a job reads a `var` a task writes in
  one go: such a `var` is one or two words (E0919 otherwise), read with one `DCA`, which nothing
  interrupts. Split a longer record a task writes into `var`s of a word or two, or have a job
  write it.
- **A `requires` doesn't read one** (E0810, section 6.5): the `var` can change between the check
  and the state's run.
- **Range facts are per read.** A branch on a `var` refines only the value that branch read, not
  later reads, since another job's save can come between them at a yield. Code that needs the
  fact reads once into a `let`.
- **Values that must agree go in one variable.** Each read is consistent with itself, but two
  reads of two variables can straddle a save. So a reading and its validity are one
  `Option<Rate>`, not a `Rate` and a `bool`, and a navigation state is one record (section 2.1.1).

Not built yet: a select that sets a writerless
`Option` to `None`; and `bool`s packed into flagwords by writer. Outputs have one writer per
program too (section 13).

### 8.4 Contexts

The contexts are:
- each job;
- the interrupt context, shared by all tasks, which can't pre-empt each other;
- the `DSKY` job, pinball's, in which the program's nouns, loads and extended verbs run
  (section 9.2). It's a job like any other;
- the restart path, which finishes an abort: it ends the failing root and selects the abort
  program (section 10.2).

For every `sub`, the compiler works out which contexts can reach it and gives it one workspace copy
for each, except that job contexts share one copy of a yield-free sub (section 5.1). That's what
makes static workspaces safe with concurrency. It holds even when a job switch happens in the
middle of a call: a sub that can be switched out of has a copy for each job, and one that can't
is never in two jobs' calls at once.

## 9. Programs, nouns and verbs (the DSKY)

Programs (9.1) follow docs/proposals/jobs-and-scheduler.md, its step 4, and the DSKY (9.2 to
9.4) docs/proposals/dsky.md.

### 9.1 Programs (major modes)

A program is a major mode: a set of jobs and tasks that run only while it's selected.

```moonshot
program P63(number: 63, abort: SAFE) { BRAKING, GUIDE_TICK }
program SAFE(number: 70) { SAFING }

job BRAKING(priority: 20) {
    state start () {
        // … braking guidance …
        goto $program::select(next: P64);    // Luminary's P63 to P64, at a guidance pass
    }
}
```

- **The header** takes `number`, from 0 to 99 and unique (E0911), which `SELECTP` writes into
  `MODREG` for the PROG display, and `abort`, the program an abort in it selects, `P00` unless
  it names another (E0913). `load_limit` and `background` are percentages the load check
  reads (section 12.2). The body lists the module's jobs and tasks, each once (E0912). A build
  has at most 15 programs, `P00` among them (E0914). The name is a value of the built-in type
  `Program`, a handle code passes on and reads nothing from (section 8.1's handles).
- **`P00` is the idle program.** The prelude (`<stdlib>/job.moon`) declares it, with number 0
  and an empty list. A fresh start selects it; `MAIN`, in no program, then selects the first
  real one.
- **Selecting.** `goto $program::select(next: P)` (`<stdlib>/program.moon`) is a state that
  makes the `$core::select(P)` request and ends its job with `done`. The request takes effect in
  the save, after the state's own word, so a select is journaled like any other request (section
  8.1): a restart before the save stays in the old program, one after it is in the new. The save
  runs `SELECTP`, which writes the selected-program word, then stops each job and disarms each
  task that some program lists and `P` doesn't, then starts each job `P` lists and arms each
  periodic task it lists at now; a one-shot task waits for its arm. Stops come before starts. A
  job or task in both goes on undisturbed; one that had ended starts again. Jobs and tasks in no
  program, `MAIN` among them, are never stopped or started by a select. The selecting job ends,
  and starts again from its `start` if `P` lists it.
- **The selection survives a restart.** The selected-program word is kept, `MODREG` is rebuilt
  from it, and a restart mid-save redoes `SELECTP` from the top, which leaves what the first try
  left (tests/programs/restart/select_once.moon).
- **Starting what a program doesn't list.** `$core::start(J)` and `$core::arm(T)` of a job or
  task some program lists do nothing unless the selected program lists it, so the selection
  decides what runs. One the compiler sees refused every time is an error (E0918): a start or arm
  from a root some program lists, of a root none of the programs it runs in lists, where those
  are the ones listing it and the ones its code selects.
- **An abort is a select.** `goto abort`, a failed check under `OnError::Abort` and an escalation
  past the restart limit select the selected program's `abort` (sections 6.6 and 10.2). An abort
  while an abort program is selected records its alarm and keeps the selection.
- **Abort programs** are the ones some program's `abort` names. Their jobs make the outputs safe
  while nothing else runs, so each outranks every job in no abort program, `MAIN` included
  (E0915), and runs in one stretch: no wait, no committed action and no check range analysis
  leaves in (E0916), since a restart redoes it from its last save and a failure in it would have
  nowhere to go. The compiler doesn't check what values make an output safe; a test of the abort
  program does.
- **One writer per output, per program.** Of the roots a program lists, one commands each
  output (E0905), and a root in no program commands none (E0917): no abort program would make it
  safe. So an abort program's job is the output's writer while it's selected, like any other.
- **V37** asks the program's `change_program` state (section 9.2), which selects or lights OPR
  ERR. The PROG display shows the selected program's number.

### 9.2 The DSKY job and its hooks

Pinball, the runtime's copy of Luminary's, works the keys and the display: the standard verbs,
monitor, the lights test, and the runtime's nouns (N09, the alarm codes, and N36, the clock).
Where Luminary's pinball read its noun tables or fanned out to an extended verb, it hands the key
to the stdlib's `DSKY` job (`<stdlib>/job.moon`), which calls four hooks of the program's:

```moonshot
sub noun(number: $dsky::NounNumber) -> bool { … }        // V01-V06, V11-V16: set R1 to R3
sub load(number: $dsky::NounNumber) -> bool { … }        // V21-V25, after the crew's ENTERs
sub verb(number: $dsky::VerbNumber) -> bool { … }        // V40 and up
state change_program (number: $dsky::ProgramNumber) { … }  // V37
```

- **The hooks are named in the entry module**, as `MAIN` names `main`. A program that defines
  one of the four defines all four with these signatures (E0137); one that defines none gets
  `<stdlib>/dsky_hooks.moon`: the runtime's nouns, and OPR ERR for a load, an extended verb or
  V37. Every program has the `DSKY` job.
- **A hook that returns `false` lights OPR ERR**, as pinball does for a noun or verb it doesn't
  know. `change_program` lights it with `$dsky::oper_err()` and maps the numbers it accepts to
  `goto $program::select`.
- **`noun`** calls `$dsky::set(register:, value: Option<Digits>)` for each register it shows
  (`None` blanks it; a value is five decimal digits and a sign) or `$dsky::set_octal`, and
  `$dsky::standard(number:)` for the runtime's nouns. A monitor (V11-V16) calls it again each
  second.
- **`load`** reads `$dsky::keyed(register:)`, `None` for a register the load verb didn't ask
  for, and stores what it keeps. A decimal load is a sign and five digits. The writer of what it
  stores is the `DSKY` job, so nothing else may write it (section 8.3), and the type's range is
  checked as at any store.
- **`verb`** runs an extended verb: at job level, to completion, without waiting.

`DSKY` is a job like any other: it is in no program, at Luminary's `CHRPRIO` (24), with
`on_error: OnError::Continue`, so a failed check in a hook alarms and the crew carries on.
`KEYRUPT1` and the monitor's timer start it by its row; it takes the keys queued since, oldest
first, and ends. Its hooks' costs and workspaces are the program's, counted as any job's. The
PROG display shows `MODREG` once a select changes it; after a start or restart it is blank until
then, as Luminary's fresh start left it.

### 9.3 Verbs

The standard verbs are pinball's: V01-V06 display, V11-V16 monitor, V21-V25 load, V32-V34
(recycle, proceed, terminate), V35 the lights test, V37 change program. Any other verb from 40
up is the program's `verb` hook. examples/dsky.moon shows all four hooks.

### 9.4 Crew dialogue

A job asks the crew with `$dsky::flash` (`<stdlib>/dsky.moon`), a state with exits (section 7):

```moonshot
var target: Altitude = 0;    // BRAKING's

job BRAKING (priority: 25) {
    state start () {
        goto $dsky::flash(verb: 21, noun: 61) then {     // V21 N61 flashing: key R1
            entered(r1, r2, r3) => {
                match r1 {
                    Some(v) => { target = v; }
                    None => {}
                }
                goto confirm;
            },
            proceeded => { goto confirm; },              // V33: keep the old target
            terminated => { done; },                     // V34
        }
    }

    state confirm () {
        goto $dsky::flash(verb: 6, noun: 61) then {      // the target, through `noun`
            proceeded => {
                $dsky::display(verb: 6, noun: 61);       // shown, not flashing
                done;
            },
            terminated => { done; },
            entered(r1, r2, r3) => { done; },
        }
    }
}
```

- **`$dsky::flash(verb:, noun:)`**, with the exits `proceeded`, `terminated` and
  `entered(r1, r2, r3: Option<Digits>)`, flashes the verb and noun and puts the job to sleep, with
  no deadline, until the crew answers: V33 is `proceeded`, V34 `terminated`, and ENTER on a flashed load verb's data, V32 or a please
  verb (V50-V54, V97, V99) `entered`, with what the load verb asked for of each register (`None`
  for the rest). A load the crew keys for a flash answers it; the `load` hook isn't called. The
  job stores what it keeps in its own vars, at its own save.
- **One question at a time.** A flash while another is up raises alarm 01502 and aborts (section
  10.2), as a second flash does in Luminary; there is no queue. An abort stops only the jobs
  some program lists, so a job in no program stays asleep on its question, and the crew can still
  answer it. The `DSKY` job can't flash: its hooks are subs, and `change_program`'s flash is
  refused with 01502.
- **A restart asks again.** The flash is dropped, with a half-keyed verb or noun and a monitor,
  and the state runs again from the top, so it flashes again; an answer the crew gave after the
  last save is lost and they answer again (tests/programs/restart/dsky_flash.moon and
  dsky_flash_load.moon).
- **`$dsky::display(verb:, noun:)`** shows a verb and noun without flashing, as if the crew had
  keyed them (Luminary's `NVSUB`): a display verb's noun goes to `noun`, and V16 starts a
  monitor. It is a repeatable write. The `DSKY` job shows it after what is due before it; while a
  flash is up it is dropped, so that the crew sees the question.

examples/dsky.moon runs this dialogue.

### 9.5 The downlist

The runtime sends Luminary's LM descent list to the ground, a word pair each DOWNRUPT (every
20 ms, runtime/downlink.agc): the runtime's own words in their slots, and zeros in the slots a
program may fill. A `downlist` block fills them, each slot from a module-level `var` or `pad var`,
or a field of one:

```moonshot
downlist {
    RN: nav.r,          // slots 50-52: the state vector's position
    VN: nav.v,          // 53-55
    PIPTIME: nav.at,    // 56
    RLS: RLS,           // 22-24: a pad var
    TTF8: ttf,          // 20: guidance's time to go
}
```

- **The slots are the runtime's.** runtime/interface.moon's `extern downlist` names them, by
  Luminary's names with `/` dropped (`TTF/8` is `TTF8`), each with its first slot and its word
  pairs, or one word of a slot that packs two (CDUXD and CDUYD are slot 33's); a name it
  doesn't have is E0144.
- **A place sends its words whole, as they are.** It has as many words as its slot's pairs
  (E0142): a `dp` or `time` for one pair, a `vec` of `dp`s for three, one word for a single word.
  The ground knows the scale from the program's type.
- **One place a slot**, or a word of one, across every block of the program (E0143). A block goes in any module.
- **DOWNRUPT reads the `var`**, never a working copy: each value its writer committed at a save.
  A pair is never torn, since stores are saves', which run inhibited, as tasks do; the pairs of
  a longer value go out 20 ms apart and may straddle a save. A place is a reader only: the
  one-writer rule is unchanged, and a `var` only the downlist reads is kept.
- **It costs nothing at run time.** The compiler defines `DNSnnn`, for slot nnn, as the place's
  pair's address plus one (0 for a slot left empty), and DNTAB reads it; no code, no erasable.
  A slot's two single words that aren't one var's consecutive words go out through a 5-word
  stub the compiler puts in fixed memory, as fast as a pair.

examples/descent.moon puts its navigation state, the site, the mass, guidance's time to go and
the DAP's commanded CDUs on the list, and examples/p66.moon the DAP's CDUs and body rates; docs/proposals/downlist.md has the design.

## 10. Alarms and error policy

### 10.1 Raising

```moonshot
alarm(ALM_RADAR_DATA_BAD);              // record it, light PROG, continue
check(h > 0.0m, alarm: ALM_NEG_ALT);   // a failed safety check if the condition is false
```

Alarm codes are octal constants, as on the DSKY. V05 N09 shows the first alarm, the second, and the
most recent. The runtime raises its own alarms itself: 1107 for corrupt restart words and 1110 for
a restart loop (10.3).

A program can't raise a code the compiler's checks use (the 030 block, 03000 to 03077, below) or
the runtime does (the 011 and 012 blocks: Luminary's scheduling and restart alarms, kept clear for
the runtime), nor
0, which is an empty alarm word, nor one beyond 14 bits: `FAILREG` keeps bit 15 to mark more than
three alarms. A code is written as a literal, `alarm(0o4001)`, or as an `int` `const` whose value
is one, `alarm(ALM_LOW)`.

`alarm(code)` records the code and the program goes on, whatever the error policy. A `check` that
fails is a failed safety check like the compiler's own, so the error policy (10.2) decides what
happens next; under continue, the program goes on after the `check`.

A safety check that fails (section 10.2) raises its own code. These are provisional: they keep
clear of Luminary's codes, and can move when the real alarm list is drawn up.

| Code | Failed check |
|---|---|
| 03001 | overflow |
| 03002 | a division guard: the quotient doesn't fit |
| 03003 | division by zero |
| 03004 | a narrowing `as` |
| 03005 | a `while` bound ran out, with no `else` |
| 03077 | only under `--verify-analyses`: a check range analysis removed, or a branch it decided, was wrong (a compiler bug) |

The compiler has the one copy of this table (`compiler::alarm`). The runtime records the code in
`FAILREG`, three words as Luminary keeps them: the first code, the second, and the most recent.
A program test names the codes it expects with `// expect-alarm:` (docs/testing.md).

### 10.2 Policy

A failed safety check is handled according to a policy. The failed checks are: overflow, a
division guard, a narrowing `as`, a `while` bound running out with no `else`, and `check`. The
policy is the job's `on_error` for code in a job, the task's for code in a task (`Abort` or
`Continue`, section 8.2), and `Continue` for the DSKY hooks, which run in the `DSKY` job (section 9.2).

**`on_error` defaults to `OnError::Abort`.** Luminary chose case by case: a restart for Executive
overload (the 1202s), an abort for a failure that made going on unsafe, and an alarm and carry on
for bad radar data. Aborting is the choice that never carries on with a wrong value, so it's the
one a job gets when its header says nothing; a job that wants another says so where it's
declared. `MAIN`'s is `Abort`.

The compiled code is the same under every policy: each job's and task's `on_error` is a word of
the program's job and task tables, which the runtime's `CHKFAIL` reads for the job or task running
when the check fails (docs/runtime.md section 3).

| `on_error` | Lowering | Effect |
|---|---|---|
| `OnError::Restart` | `RSTCHK` | record the alarm and restart as a GOJAM in the job would: every job runs its state again from its entry, and the restart counts against the job (10.3), so a check that fails every time ends the job with 1110. A restart is what happened at the 1202s on Apollo 11. |
| `OnError::Abort` | `ABTSTGA`, `ABTGO` | end the root and select the program's `abort` program, which makes the outputs safe (below), with the alarm on the PROG light |
| `OnError::Continue` | `ALARM` | record the alarm and carry on with a defined substitute (below) |

The `Restart` and `Abort` policies are a failed check doing what `goto restart(alarm: code)` and
`goto abort(alarm: code)` do on purpose (section 6.6), with the check's code, except that a
failed check's restart is counted against its job and a `goto restart` isn't: the check would
fail again on every run, and the count is what stops it. `CHKFAIL` lowers both through the
same runtime path as the states, so a failed check under `Abort` ends its root and selects the
abort program as `goto abort` does. A failed check with no root running aborts the whole program
(section 6.6).

The substitutes under `Continue` are what `saturate` would have given:
- overflow, a narrowing `as` and a failed division guard give the result saturated at the type's
  limit;
- division by zero gives ± the maximum, with the dividend's sign;
- a `while` bound running out leaves the loop;
- `check` just continues.

To handle one particular failure differently from the job's policy, handle it where it happens:
`saturate`, `clamp`, a `while … else`, or an `if` before the operation.

**What an abort leaves behind.** Ending the failing root doesn't stop the hardware: the engine
would stay at its last throttle setting and the jets at their last selection. So an abort selects
the program's `abort` program (section 9.1), whose jobs command the outputs to what's safe in
that phase of flight. The select stops every other root a program lists, and the abort program's
jobs outrank every job in no program, so they run first and in one stretch. What's safe is the
author's choice, written as a job:

```moonshot
job SAFING(priority: 30) {
    state start () {
        $dps::engine_off();                    // repeatable: an absolute command (13)
        goto $program::select(next: P00);
    }
}

program SAFE(number: 70) { SAFING }
program P63(number: 63, abort: SAFE) { BRAKING }
```

A GOJAM in an abort program's job runs it again from its last save, so what it commands has to
come out the same however many times it starts: E0916 keeps it to repeatable calls, with no wait,
no committed action and no check that can fail. A failed task's staged writes are dropped: the
task ends with no save. A program whose roots command no output can keep the default `abort`,
`P00`, which lists nothing and so stops everything a program lists.

### 10.3 Restart loop protection

If a root restarts more than N times with no save in between (a job) or no complete run (a task),
the runtime escalates to an abort of that root with alarm 1110: it ends the root, drops its
pending save, and selects the program's `abort` program, as `goto abort` does. So a deterministic
bug can't loop forever. A save is progress only when a running job makes it: the save the restart
path redoes (section 6.1) doesn't reset the count, so a crash right after the redo still counts.
Restarts with saves in between, like Apollo 11's 1202s, never escalate, however many there are.
The counts live in erasable memory and only a fresh start zeroes them. N is a program EQUALS,
`RSTLIMIT`, 3 unless the program says otherwise. A fresh start that keeps failing is counted the
same way, before any root's count, and past `RSTLIMIT` aborts the whole program with 1110.

## 11. Memory model

| Class | Lives in | Lifetime | Overlap |
|---|---|---|---|
| Code, constants, noun tables | fixed memory (36 banks) | forever | none |
| `shared` | erasable, unswitched when possible | forever: initialised at a fresh start | none. Its writer works on a copy of its own (sections 8.2, 8.3) |
| `pad var` | unswitched erasable, first, at `END-UE` | forever: the ground loads it; nothing in the rope initialises it | none. Its writer's working copy as any `var`'s (section 8.3) |
| Job parameters (all its states, waits included) | erasable | while the job runs | **one union across the job's states**; across programs |
| The job's staging area | erasable | during a `goto` or `start` | shared by all the job's states |
| Working copies (`shared` data that a body assigns) | erasable | during one run of a body | can share with the staging area when they're never needed at the same time |
| Resume and save-pending words | erasable | forever | none (one of each per job) |
| `sub` workspaces | erasable, one copy per context; one for all jobs if yield-free | during a call | **overlaid by call graph** |
| Runtime (job slots, the timer list, restart counts, pinball) | the runtime's erasable layout (docs/runtime.md, section 2) | forever | none |

- A job's states are never live together, so they share one region, sized for the largest state,
  except where a save reads one state's word and writes another's. A save copies each `goto`
  argument straight from the old state's word into the target's parameter, and after a restart it
  runs again from the top, so a word it reads can't share an address with a word it writes.
- Two `sub` workspace copies can share memory when the call graph shows they're never active
  together in the same context.
- Code placement, cross-bank calls and `EBANK=` are entirely the compiler's job. The developer
  never writes them. Each state, `run` and sub goes whole in one bank with its constants, and the
  compiler fills banks 05 to 37, then what the runtime leaves of 04 and 01; a `goto` or call to
  another bank is a far transfer (`DXCH FBANK`), a sub reached from another bank returns the same
  way, and each job's resume table goes in a bank like any part (docs/runtime.md, section 2).
  Where code goes changes nothing it does: `--spread-banks` puts each part in the next bank in
  turn, and the tests run every program that way too.
- Every build writes a **memory report**: fixed memory per bank, erasable by class, and the overlap
  savings. A build that doesn't fit fails, listing the largest contributors (E0818 for erasable,
  E0819 for fixed).

## 12. Timing, load and capacity analysis

Static analysis answers "is there time?", with annotations for what the compiler can't know.

### 12.1 What the compiler counts

- Every basic instruction has a fixed cost in memory cycle times (MCT, 11.72 µs). Every
  interpreter operation has a cost, measured once from Luminary's interpreter and kept in a table
  (`agc::interp::cost`); one whose path depends on its operands, as `DDV`'s does, is counted from
  its code, and the measurements only check it.
- Worst-case execution time (WCET) is computed per path:
  - for every task and extended verb;
  - for every job segment: a run of a state's body, from its entry to its `goto` or `done`;
  - for every interrupt handler in the runtime;
  - for every stretch that runs with interrupts inhibited: tasks, saves, untorn reads, and the
    runtime's own `INHINT` sections, including pinball's.
- Loop bounds come from `for` ranges and `while … bound N`.

### 12.2 Budgets, periods, deadlines and load limits

A budget is an annotation; the rest are header fields.

| Written | On | Meaning |
|---|---|---|
| `@budget(t)` | sub, state, a task's `sub run()` among them | each run of the sub, each segment of the state in every job's copy, and each run of the task has a WCET ≤ t, or it's an error (E1002), which lists the runtime's calls on the worst path. `t` is one literal duration in `mct`, `ms`, `cs` or `s`, counted in thirds of an MCT (1 mct is 3, 1 ms 256, 1 cs 2560): a fraction of a third needs a `~`, which rounds it down. The WCET includes the runtime's per-program terms (`dispatch` grows with the jobs, `TASKARM` and `TASKDSRM` with the timers), so adding a job or task can break a budget that held. A `run` without one has no budget: the load check and the task's response time still bound it. |
| `period: t` | job header | a `time in 1cs .. 1_296_000s`: the least time between two of the job's releases, for a job whose releases the compiler can't time, such as one a crew verb starts. A task's period is its `every` (section 8.2). |
| `deadline: t` | job header | a `time in 1cs .. 1_296_000s`: each release of the job finishes within `t` of the release, pre-emption by higher priorities included |
| `load_limit: p` | program header | an `int in 1 .. 100`, 100 when left out: the program's load, in percent of the CPU, is ≤ p |
| `background: p` | program header | an `int in 0 .. 99`, 0 when left out: load in percent the compiler can't see, such as cycle stealing by PIPA and CDU counter increments, downlink and the radar. It must be below `load_limit`, or nothing else would fit (E1006). |

### 12.3 The load check

For each program, the compiler adds up:
- WCET / period for each periodic task;
- WCET / period for each job. A job's activation rate is worked out from what wakes it: its own
  cycle through `wait` or `wait_until`, or the rate of the task or job that starts it (a job's
  `period:` bounds how often it starts others, too). A state that isn't on every pass of the
  job's cycle counts once a release. Where the rate can't be worked out, such as a job started by
  a crew verb or a loop in `main`, the job needs `period:`, or it's an error (E1003); `main` comes
  from the prelude and can't declare one, so such a loop moves into a job that does. A job that
  can loop without sleeping starves every job below it (E1005), as does a task that can select
  again before its select's walk ends, since no job is dispatched during a walk;
- the runtime's interrupt handlers;
- `background`.

It compares the total with `load_limit` (E1006, which says by how much the load is over). For
deadlines it runs a standard response-time analysis over the priorities: a job that misses its
`deadline:` is E1007, and a task or a job with `period:` that can't finish within its period is
E1008. Each is an error. The report shows the load, the margin and each response time per
program.

**The hardware's alarms.** yaAGC restarts the computer on three alarms, and the load check holds
the program to two of them, each an error:
- the Rupt Lock (E1009), when 140 ms pass with no interrupt, or inside one. A stretch with
  interrupts off, the runtime's own included (its dispatch, its idle, a select's step), can start
  as T5RUPT comes due, up to 100 ms after the last interrupt, so it must end within 2464 mct (28.9
  ms), with the program's `background`. An interrupt's run must end within 139 ms: T3RUPT's with
  every task and wake that can come due while it runs. A stretch that never ends (a loop with
  interrupts off) is an error too. The T5 task's run, with its T5RUPT's, is one interrupt's run,
  and must end within 139 ms too;
- the Night Watchman (E1010), when 640 ms pass without a job reaching a switch point: a yield, a
  sleep or its end. Each job's longest run between them, with the interrupts that come in it
  and the `background`, must end within 639 ms. A loop has a yield, unless it runs after a
  committed action in a job another can restart (W0008), so that is where this check bites.

The verifier checks the TC Trap's 5 ms runs in every program, though not yet shortened by its
`background`, and an `@asm` that breaks them is E0308.
The report's Load section shows each alarm's margin.

**Time with interrupts off.** While interrupts are inhibited, nothing else runs: not T5RUPT and
the DAP, not T3RUPT's tasks, not RADARUPT or the keyboard. So the longest inhibited stretch anywhere
in the program or the runtime is added, as blocking time, to the response time of every interrupt
and every job, and the report shows each interrupt's worst latency. Every periodic task must
still finish within its period with that blocking included, or the build fails. The report lists
the longest stretches. A job's save is the one to watch, because its copy grows with the
state's parameters: the fix is fewer parameters per state, or a phase that splits the work (6.3).

On Apollo 11 the 1202s came from cycle stealing by the rendezvous radar's CDUs, which nobody had
planned for. With the background declared honestly, that would show up here as "load 103%" at
compile time.

### 12.4 Capacity

The runtime has fixed tables. The compiler checks the worst case against each:
- **restart points**, at most 511 per job, a bank of `2CADR`s (E0817);
- **the fixed-fixed tables**: the job, task and program tables share what bank 03 leaves, 171
  words (E0819);
- **fixed memory**: each part of the code fits in one bank, and all of it in the banks the
  runtime leaves (E0819).

Jobs and tasks have no other table to fill: each has its own row, slot and timer entry, so there
are no slots to run out of at runtime, Luminary's 1201, 1202 and 1203. The build fails when
erasable or fixed memory runs out (docs/proposals/jobs-and-scheduler.md, 4.2).

### 12.5 Checking the analysis

WCET is conservative, and any analysis can be wrong. The test harness measures real cycle counts on
yaAGC for each task and segment, and fails a test if a measurement exceeds the static bound. The
analysis is never trusted alone. A measurement covers only the paths the tests drive, so the
harness reports which segments no test reached.

**What's trusted.** Some facts the compiler can't check: the code copied from Luminary, each
runtime function's declared effect and cost (section 6.4), and what an `@asm` block declares
beyond what the compiler can see (section 13). Every build's report lists them, so the trusted
part of a program is always visible and stays small.

## 13. Hardware access and `@asm`

- Hardware is reached only through typed runtime modules (section 18): `$imu`, `$pipa`, `$lr`
  (landing radar), `$dps` (descent engine), `$rcs` (jets), `$fdai` (the error needles), `$dsky`, `$clock`, `$lm` (switches) and `$program`.
  They wrap counters such as `THRUST`, `CDUX` and `PIPAX`, and the I/O channels. They return
  scaled, typed values, for example `$lr::range() -> Option<$lr::Range>`, and declare their effect
  class and cost.
- **Radar readings arrive asynchronously.** A job asks for one beam with `$lr::request`, and
  about 90 ms later RADARUPT brings the reading, which the runtime keeps. `$lr::range` and
  `$lr::velocity` return it, or `None` when no reading of that kind is in or the radar said its
  data wasn't good. They're repeatable. A restart loses a reading in flight, and the job asks again.
- **One writer per output.** Each output has exactly one writer context in each program, as shared
  data does (section 8.3). An output is the throttle, an RCS jet channel, or a discrete. The
  compiler finds every call to an output function, and two contexts commanding the same output is
  a compile error. Otherwise a guidance job and the DAP could fight over the jets. It also keeps
  each output's journal, the last thrust sent or the latched discrete, with a single writer, so
  `set_thrust`'s read of what it last sent can't race another caller. The DSKY isn't one of these
  outputs: `$dsky::show` is a request to pinball, which arbitrates between programs and the crew
  as Luminary's did. An abort program's job is a writer like any other (section 9.1).
- **Outputs and restarts.** Programs command outputs as absolute values, so the commands are
  repeatable, even where the hardware is incremental:
  - The descent engine's throttle is driven through the `THRUST` counter, which takes a change in
    pulses, sent at about 3,200 a second while channel 14 bit 4 (THRUST DRIVE) is set. The
    hardware counts the counter down as it sends, and a new `TS THRUST` replaces whatever hadn't
    been sent yet. So `$dps::set_thrust` journals the commanded total in erasable that is never
    overlaid (`THRJRNL`), and writes the counter as what's still unsent plus the difference from
    the old total; the runtime keeps THRUST DRIVE on from every start and restart. Repeating it
    sends nothing more. It does this under INHINT in two steps with THRUST DRIVE off, so the
    counter holds still, and a restart between them finishes the second (`THRFIN`,
    runtime/hardware.agc): a GOJAM sends no pulse twice and loses none, even where the hardware
    drains the whole counter at once, as NASSP's does. This differs from Luminary, which
    works out the change from thrust *measured* by the accelerometers (`PIF = FC - FP`), and so
    also corrects for the engine's response (section 17.2).
  - GOJAM zeroes channels 5, 6 and 10 to 14: the RCS jets, the engine on/off discretes, and
    THRUST DRIVE. It doesn't clear the `THRUST` counter. The runtime latches the last commanded
    engine on/off in erasable that is never overlaid (`ENGONFLG`, set by `ENGINEON` and
    `ENGINOFF`), and the restart path re-issues it at once, with THRUST DRIVE, instead of waiting
    up to a cycle for the job to issue it again. Luminary does the same in `SETINFL`, but its
    software restart after a 1201/1202 skips that step and clears THRUST DRIVE; this runtime
    re-issues them on every restart. Another absolute discrete gets a latch of its own when the
    runtime interface adds it. The jets aren't latched: they're off until the DAP's next cycle
    writes them, as in Luminary.
- **`@asm`** needs a declaration:

  ```moonshot
  @asm(writes: [KEY], clobbers: [A, L], effect: repeatable) {
      CAE  p
      XCH  KEY
  }
  ```

  The block is the language's one unchecked construct: nothing checks that its code is right. It
  must declare what it writes and what it clobbers, and its effect is `once` unless it declares
  `effect: repeatable`, so a plain block takes `commit` (6.4). The compiler assembles the block, so it checks what it can see: a write to a named
  address or channel (`TS`, `XCH`, `DXCH`, `INCR`, `ADS`, `WRITE` and the like) that isn't in
  `writes`, or a register the block changes that isn't in `clobbers`, is a compile error. A write
  through `INDEX` can't be seen, so a block that has one must list everything it may reach, and
  the report marks the block as trusted (section 12.5). The compiler also counts the block's cost
  when it has no backward jumps; a block with a loop needs a `@budget`, which is trusted too. The
  effect class can't be checked at all: only the author knows whether a write is absolute or
  incremental. A skip out of the block must land on an instruction: what follows the block is
  the compiler's code, so a `TS` that can overflow (after an add, a call or a label) or a `CCS`
  whose skip would land on data or inside a two-word instruction is a compile error (E0305).
  Today's single-instruction form, `@asm INSTR (operand)`, becomes this block form.
  Until then it takes the effect alone, `@asm(effect: repeatable) INSTR (operand)`, and a run of
  consecutive `@asm` lines counts as one block for the rule in section 6.4.

## 14. Lowering summary

| Construct | AGC / Luminary mechanism |
|---|---|
| `sp`/`dp` arithmetic, element-by-element `vec<sp>` | `AD`, `SU`, `MP`, `DV`, `DAS`, `DCA`, `DXCH`, with the `TS` overflow skip |
| `vec<dp>`/`mat`, `D*D`, `D/D` and the math functions | interpretive: `TC INTPRET`, `VXM`, `MXV`, `DOT`, `UNIT`, `VXSC`, `DMP`, `DDV`, `SQRT`, `SIN`, `STORE`, `EXIT` |
| `state` | one restart point, for its entry, in the job's resume table (a `2CADR` of the entry) |
| `goto`: the save | stage, then `INHINT`, `OWNWORD`, `SAVE` (save-pending, copy, the resume word, clear), `OWNWORD`, `RELINT` |
| `wait`/`wait_until` | states: a saved due time, then at the entry `SLEEPJOB` (the job's wake entry on the timer list), then the exit |
| `done` | `ENDOFJOB`, which writes 0 in the job's resume word |
| `job` / `start` | a job table row (priority, slot, resume table) and a resume word; a start writes `JSNEW` there in a save |
| `task` / `schedule` | a task table row and a timer entry, armed in a save, and run from T3RUPT (`TASKNEXT`); an arm of a task some program lists does nothing unless the selected program lists it |
| a task's stores to shared data | committed by its end save, which `REDOSAVS` redoes after a restart in it (from the task's working copy, where it needs one) |
| a job's read of shared data written at interrupt level | one `DCA`: a `var` a task writes is at most two words |
| `program` / `$program::select` | a program table row (number, membership bit, abort row) and each root's membership mask; a select is `SELECTP` in the save: the selected-program word and `MODREG`, then stops and starts |
| the DSKY hooks | the `DSKY` job (row 2), which pinball starts for a key or a monitor and which calls them |
| `alarm` and the error policies | `ALARM`, `BAILOUT`, and on `abort` `ABTSTGA` and `ABTGO`, as `goto abort` |
| `goto abort(alarm: c)` | stage `FAILREG` with the code and the program to select (`ABTSTAGE`), then `ABTGO`: set the abort path's word to the root, and the path copies `FAILREG` in, lights PROG (`ABTCOMIT`), ends the root and selects the abort program (`SELECTP`); a restart finishes it |
| `goto restart(alarm: c)` | `TC BAILOUT` with the code after it |
| A cross-bank `goto` or call | `EXTEND; DCA FARSnn +k; DXCH FBANK`, a `2FCADR` of the target in the bank's table, chosen by the placement pass; a far sub returns with `DXCH FBANK` too |

## 15. Implementation status and order of work

Today the compiler has:
- `state` and `sub` bodies, `let`, `+`, named-argument calls and `return`;
- `$tests::`, single-instruction `@asm`, and the type `WORD`;
- checks for recursion, for unknown, duplicate and missing arguments, for a missing or duplicate
  `main`, and for literal range;
- `sp`, `dp` and `int` with scales, checked arithmetic, `clamp`, and units (section 2.2), except
  conversions between units by a factor other than 1.

It also has states with parameters, `goto`, waits, `done`, the journaled save and restarts
(phase 3), and the scheduler runtime with several jobs and tasks: `job` and `task` declarations,
`$core::start`, `$core::stop`, `$core::arm`, `$core::disarm` and `$task::schedule_at`, yields,
per-root `on_error`, and module-level `var` with one writer (phase 4 steps 1 to 3),
programs: `program` declarations, `goto $program::select`, abort programs and the abort path
(phase 4 step 4), and code banking: placement over the banks, far gotos and calls, and resume
tables in any bank (phase 4b).

The order of work, in outline. [implementation-plan.md](implementation-plan.md) has the full plan: phases, checkpoints and testing guidelines. Each step lands with test programs (`// expect:` headers, run on yaAGC).

1. **An expression IR and control flow:** comparisons, `-`, `var`, `if`, `match`, `for`, bounded
   `while`. Every later step needs the IR.
2. **Types and checked arithmetic:** `sp`/`dp` with scales and units, literals, conversions,
   intrinsics, the overflow and division checks, and range analysis.
3. **States properly:** parameters, staging, the journaled save, `goto` and its waits, `done`
   and restart phases. The harness gains **restart tests** (section 16.6), which force a GOJAM at
   chosen points in yaAGC and check that the program resumes correctly.
4. **A first real measurement:** port one Luminary routine, such as the P66 rate-of-descent loop,
   and compare its fixed-memory size and cycle count with the original on the same inputs.
5. **The runtime:** its own scheduler and restart path, and Luminary's alarms. Then `job`, `task`,
   `start`, `shared` with its working copies and untorn reads, and per-context workspace copies.
6. **The interpreter:** lowering `vec`, `mat`, `D*D` and `D/D` onto Luminary's interpreter.
7. **The DSKY:** pinball, the `DSKY` job and its hooks, V37, and flash dialogues (9.4).
8. **Memory overlap, code banking, and the memory, timing and capacity reports.**

## 16. Complete examples

All in the proposed syntax. The runtime functions they use are listed in section 18.

### 16.1 Types, checked arithmetic and control flow

This one runs today: it's [examples/time_to_ground.moon](../examples/time_to_ground.moon), and a
test keeps the two the same.

```moonshot
// A calculation: scales and units are checked; overflow is impossible, saturated or a
// failed check.

type Altitude = dp<B24, m>;
type Rate     = sp<B9, m/s>;
type Seconds  = sp<B14, s>;

enum Phase { Braking, Approach, Terminal }

const ALM_NO_CONVERGE: int = 0o4001;     // an alarm code (10.1)

// Time to reach the ground at the current rate, saturated at 16383 s.
sub time_to_ground(h: Altitude, hdot: Rate) -> Seconds {
    if hdot >= 0.0m/s {
        return 16_383.0s;                    // climbing or level: "never"
    }
    // m / (m/s) = s. The quotient is scaled straight into Seconds (3.1); too big saturates.
    return saturate(h / -hdot);
}

sub classify(h: Altitude) -> Phase {
    if h > 2_000.0m    { return Phase::Braking; }
    else if h > 150.0m { return Phase::Approach; }
    else                { return Phase::Terminal; }
}

// Halve an error until it's small: at most 8 times, and say so if that wasn't enough.
sub settle_error(e0: Rate) -> Rate {
    var e = e0;
    while abs(e) > ~0.1m/s bound 8 {
        e = (e * 0.5) as Rate;                // dp<B9>; range analysis proves it fits: the `as` is free
    } else {
        alarm(ALM_NO_CONVERGE);               // ran out: record it, return what there is
    }
    return e;
}

state main () {                            // test program: wrapped in `job main` (8.1)
    let t = time_to_ground(h: 1_200.0m, hdot: -20.0m/s);   // 60 s
    match classify(h: 1_200.0m) {
        Phase::Approach => $tests::exit_with(value: t as int),
        _               => $tests::exit_with(value: -1),
    }
    done;
}

// expect: ASSRTVAL = 60
```

Its build report (`moonshot report`, architecture 5.9) keeps one check and removes two:

- kept: the quotient in `saturate(h / -hdot)`, which saturates: `h / -hdot` can be far more than
  a `Seconds` holds.
- removed: the divide by zero in `h / -hdot`, since the `hdot >= 0.0m/s` early return means
  `-hdot` is never 0; and the `as` in `(e * 0.5) as Rate`, since half a `Rate` is always a
  `Rate`.

The `~` on `~0.1m/s` in `settle_error` is needed: a `Rate` has steps of 1/32 m/s, so 0.1 m/s is
between 0.09375 and 0.125 m/s, and the `~` accepts 0.09375. Without it, it's an error (E0209).

Compile errors and checks these rules produce (illustrative diagnostics):

```moonshot
sub demo(a: Altitude, r: Rate) {
    let x = a + r;
    //      ^^^^^ error: cannot add m and m/s

    let y: Rate = a as Rate;
    //            ^^^^^^^^^ error: cannot convert m to m/s (different dimensions)

    let z: Rate = r + r;
    //            ^^^^^ ok: r's range is the whole Rate type, so an overflow check
    //                  (a TS skip) is inserted. saturate(r + r) would saturate instead.

    let k: Rate = 0.3048m/s;
    //            ^^^^^^^^^ error: `0.3048m/s` isn't exact as an `sp<B9, m/s>`: the nearest
    //                      values are 0.28125m/s and 0.3125m/s. Write `~0.3048m/s` to accept
    //                      0.3125m/s, or use a type with a finer scale.
}

state spin () {
    while true { $dsky::show(verb: 6, noun: N60); }
    // error: `while` needs a `bound`. To repeat forever, `goto` the state itself.
}
```

### 16.2 States: parameters, a self-goto that waits, and done

Checkpoint D runs this in its phase-3 form, `tests/programs/restart/ex16_2.moon`: `MAIN` for its
job, no shared data and no DSKY, and a 2 cs tick; its header lists each change. The `noun` hook
and `$dsky::display` are section 9.2's.

```moonshot
// Count down on the DSKY once a second, then finish.
//   - The state is its parameters: `remaining`, and `tick_at`, when the next second is due.
//   - The state goes to itself: the arguments are worked out from the old parameters, then the
//     save replaces them.

var display_value: int = 0;               // written only by job `COUNTER`

// N91 shows the count in R1: the DSKY job calls this for V06 N91, and each second for V16 N91.
sub noun(number: $dsky::NounNumber) -> bool {
    if number == 91 {
        $dsky::set(register: 1, value: Some(display_value as $dsky::Digits));
        $dsky::set(register: 2, value: None);
        $dsky::set(register: 3, value: None);
        return true;
    }
    return $dsky::standard(number: number);
}

sub load(number: $dsky::NounNumber) -> bool { return false; }
sub verb(number: $dsky::VerbNumber) -> bool { return false; }
state change_program (number: $dsky::ProgramNumber) { $dsky::oper_err(); done; }

job COUNTER(priority: 10) {
    state start () {
        $dsky::display(verb: 16, noun: 91);   // monitor N91; repeatable
        goto countdown(remaining: 10, tick_at: $clock::now() + 1s);
    }
}

state countdown (remaining: int, tick_at: time) {
    display_value = remaining;                // a parameter, so a working copy, saved with the goto (rule 3)
    if remaining <= 0 {
        done;
    }
    // A fixed cadence: each wake time is the last one plus 1 s, so restarts don't stretch it.
    goto wait_until(time: tick_at) then goto countdown(
        remaining: remaining - 1,
        tick_at: tick_at + 1s,
    );
}

state main () {
    $core::start(COUNTER);
    done;
}
```

On a restart while the job waits in `wait_until`, its entry re-arms the wait for what's left of
the second, then the arm runs `countdown` with `remaining` and `tick_at` as the `goto` captured
them. The display isn't re-requested, and the count doesn't skip or repeat. On a restart before
the `goto`'s save, the job runs the body again from the top, with the same parameters, and works
out the same `goto`. A restart during the save is covered by
rule 4.

### 16.3 A wait across a restart

```moonshot
state settle (samples: int, start: time) {
    let elapsed = $clock::now() - start;      // the wait's length, as the clock saw it
    $tests::set(slot: samples, value: elapsed as int);
    if samples >= 4 {
        done;
    }
    let now = $clock::now();
    goto wait(for: 50ms) then goto settle(samples: samples + 1, start: now);
}
```

What lies between two runs of `settle`: the `goto` into `wait` works out its due time,
`$clock::now() + 50ms`, which wraps as the mission clock does and so can't fail. The save copies
it into `wait`'s frame, with the values the arm reads, `samples` and `now`, then writes `wait`'s
entry point in the job's resume word. The entry waits until the saved due time (`DCA` it,
`TC SLEEPJOB`), then exits
`elapsed`: a save into the arm, which goes to `settle` with `samples + 1` and `now`.

A restart at any point of the wait lands on `wait`'s entry, which waits again until the same saved
due time: the 50 ms aren't restarted from zero, so `elapsed` is still about 50 ms. A restart after
the exit's save lands in the arm, which doesn't wait. A count
that carries over is a parameter, as `samples` is: nothing else survives a restart (6.1).

### 16.4 A cycling job, shared data and a record

```moonshot
// The servicer integrates the accelerometers every 2 s.
//
// It reads the PIPA counters without zeroing them, and the change since the last cycle is
// current − last. `last` is passed to the next cycle by the self-goto, and the goto saves it
// together with the new navigation state. So whatever a restart does, every pulse is counted
// exactly once.

type NavState = {
    position: vec<dp<B24, m>>,                // ±16,777 km
    velocity: vec<dp<B13, m/s>>,              // ±8192 m/s
    at:       time,
};

var nav: NavState = NavState {             // written by SERVICER
    position: [0.0m, 0.0m, 0.0m],
    velocity: [0.0m/s, 0.0m/s, 0.0m/s],
    at:       0cs,
};

const PIPA_SCALE: sp<B-4, m/s> = ~0.01m/s;   // velocity per LM PIPA pulse

job SERVICER(priority: 20, deadline: 1500ms, on_error: OnError::Restart) {
    state start () {
        goto first_interval;
    }
}

state first_interval () {
    let due  = $clock::now() + 2s;
    let r    = $pipa::read();
    let last = [r.x, r.y, r.z];
    goto wait_until(time: due) then goto integrate(last: last, due: due);
}

state integrate (last: vec<int>, due: time) {           // runs at `due`, the end of a 2 s interval
    let r      = $pipa::read();                          // repeatable: the counters as they are
    let now    = [r.x, r.y, r.z];
    let pulses = wrap(now - last);                       // element by element; the counters wrap
    let dv     = pulses * PIPA_SCALE;                    // basic: three S×S products, B14+B-4 = B10
    let g      = gravity(at: nav.position);              // a program sub (3.4): interpretive → FINDVAC
    let v      = nav.velocity + dv + g * 2s;             // m/s + m/s + (m/s² × s)
    nav = NavState {                                     // one write: readers see the fields agree
        position: nav.position + (nav.velocity + v) * 1s,   // average velocity × 2 s
        velocity: v,
        at:       due,
    };
    let next = due + 2s;
    goto wait_until(time: next) then goto integrate(     // saves nav and the next cycle together
        last: now,
        due: next,
    );
}
```

On a restart before the `goto` saves, the job runs `integrate` again from the top. Its wait ended
at `due`, so it reads the counters again (they've counted a
little more since `last`, and those pulses are included now), and saves. On a restart after the
save, it waits for the next `due`. Passing `due + 2s` rather than reading the clock keeps the
cycle at exactly 2 s.

The compiler reports for this example:
- `SERVICER` uses interpretive math, so its slot has an interpreter area.
- `nav` is written only by `SERVICER`, at its saves, so its reads need no `INHINT`. A second
  writer would be an error.
- Load: `SERVICER`'s WCET every 2 s, a rate taken from its `wait_until` cycle.

### 16.5 A small P66: rate of descent, crew input, throttle

```moonshot
// P66 holds a commanded descent rate. Each click of the ROD switch changes it by 1 ft/s.
// The throttle is commanded from the error between commanded and measured rate.
// The guidance law is illustrative: the real P66 law has more terms.

type Rate   = sp<B9, m/s>;
type Cmd    = Rate in -10.0m/s .. 1.0m/s;           // the limits on the commanded rate
type Accel  = sp<B4, m/s2>;
type Thrust = sp<B16, N> in 4_500.0N .. 27_000.0N;  // about 10% to 60% of the DPS's ~45,000 N

const CLICK:   sp<B0, m/s> = ~0.3048m/s;     // 1 ft/s; B0 resolves it to about 0.003%
const INV_TAU: sp<B0, Hz>  = ~0.6667Hz;      // 1 / 1.5 s response time: multiply, don't divide
const LUNAR_G: Accel       = ~1.62m/s2;      // illustrative: the real law uses local gravity
const ALM_RADAR_DATA_BAD: int = 0o1520;      // illustrative: the alarm for a cycle with no radar data

var altitude_rate: Option<Rate> = None;    // written by the READ_RADAR task
var lm_mass: sp<B15, kg> = 15_000.0kg;     // written by a mass-estimation job (not shown)

// ── The crew's DSKY (section 9.2's hooks) ───────────────────────────────────

// V16 N60: the altitude rate in R2, in tenths of ft/s, blank when None.
sub noun(number: $dsky::NounNumber) -> bool {
    if number != 60 {
        return $dsky::standard(number: number);
    }
    $dsky::set(register: 1, value: None);
    match altitude_rate {
        Some(v) => { $dsky::set(register: 2, value: Some(saturate((v * 10 / CLICK) as $dsky::Digits))); }
        None => { $dsky::set(register: 2, value: None); }
    }
    $dsky::set(register: 3, value: None);
    return true;
}

// No loads, extended verbs or V37 here: each lights OPR ERR.
sub load(number: $dsky::NounNumber) -> bool { return false; }
sub verb(number: $dsky::VerbNumber) -> bool { return false; }
state change_program (number: $dsky::ProgramNumber) { $dsky::oper_err(); done; }

// ── Interrupt level ─────────────────────────────────────────────────────────

task READ_RADAR (every: 10cs) {
    @budget(15ms)
    sub run() {
        altitude_rate = velocity_z();    // repeatable: the last RADARUPT sample, None if stale
    }
}

// ── The guidance job ────────────────────────────────────────────────────────

// Above the DSKY job's 24, so the crew's display never holds up the throttle.
job ROD_GUIDANCE(priority: 25, deadline: 250ms, on_error: OnError::Restart) {
    state start () {
        goto rod_hold(commanded: -1.0m/s, clicks_seen: $lm::rod_clicks());   // read when it starts
    }
}

state rod_hold (commanded: Cmd, clicks_seen: int) {
    // Apply the switch clicks since the last cycle. The runtime counts them (8.2).
    let clicks = $lm::rod_clicks();           // repeatable: the running total, +1 or −1 per click
    let new_clicks = wrap(clicks - clicks_seen);   // the total may wrap; the difference is small

    // The sum is dp<B14, m/s>. Saturating into Cmd keeps it inside Cmd's range.
    let cmd = saturate((commanded + CLICK * new_clicks) as Cmd);

    // Two words written at interrupt level: the compiler reads them untorn, together.
    var measured: Rate = cmd;                 // no data: zero rate error, hold weight
    match altitude_rate {
        Some(v) => { measured = v; }
        None    => { alarm(ALM_RADAR_DATA_BAD); }
    }

    // a = (cmd − measured) / τ + g;  thrust = mass × a
    let err = saturate(cmd - measured);                         // Rate
    let a   = saturate((err * INV_TAU) as Accel) + LUNAR_G;    // B9 → B4: saturate
    let thr: Thrust = saturate(lm_mass * a);                   // into the throttling range
    $dps::set_thrust(value: thr);             // repeatable: an absolute command (13)

    goto wait(for: 200ms) then goto rod_hold(commanded: cmd, clicks_seen: clicks);
}

// What an abort leaves the engine at (10.2): the author's choice.
job P66_SAFING(priority: 30) {
    state start () {
        $dps::set_thrust(value: 4_500.0N);    // illustrative
        goto $program::select(next: P00);
    }
}

program P66_SAFE(number: 71) { P66_SAFING }

// 15% for counter increments and downlink
program P66(number: 66, abort: P66_SAFE, load_limit: 85, background: 15) { ROD_GUIDANCE, READ_RADAR }
```

The tests run it as it stands: `tests/programs/ex16_5.moon` with the crew's keys (V16 N60 ENTR and
ROD clicks, checking N60 on the display and the throttle), and `tests/programs/restart/ex16_5.moon`
with a restart at every instruction. Each adds `velocity_z`, standing in for the landing radar
(`$lr`, which `examples/landing_radar.moon` shows). The load check bounds `ROD_GUIDANCE`'s response to a wake at
about 150 ms and to its start at about 220 ms, within the 250 ms deadline: each release counts the
radar task's runs, T4RUPT, the 15% background and the DSKY job's run going on to its next switch
point, and the start, whose release is P66's select, the select's walk besides. Below the DSKY
job's priority, each release would count the DSKY job's keys and display rounds too, a round
some 60 ms.

What the compiler checks in this program:
- **Units.** `CLICK * new_clicks` is m/s, `err * INV_TAU` is m/s², and `mass * a` is N.
- **Ranges.** `cmd` is a `Cmd`, so `commanded` is known to lie in [−10, 1] m/s on every run,
  with no check at the `goto`. `thr` is a `Thrust`, so the throttle command is always inside the
  throttling range. One runtime check remains, and the build report lists it: adding
  `LUNAR_G` to the saturated acceleration.
- **One writer per shared variable.** `altitude_rate` is written only in the interrupt context.
  It's two words (the `Option` and the rate), so the job reads it with one `DCA`, and
  the task's store waits for its end save, which commits it whole (`REDOSAVS` redoes
  a save a restart cut short), so a restart can't leave it half written. The rate and its
  validity are one variable, so they can't disagree. When P66 ends and nothing in the next
  program writes it, it is to become `None` (8.3, not built yet).
- **One writer per output.** Of P66's roots only `ROD_GUIDANCE` commands the throttle, and
  of `P66_SAFE`'s only `P66_SAFING`.
- **Time.** `READ_RADAR` must fit its budget, and each release of `ROD_GUIDANCE` must finish within its 250 ms deadline.
  The program's load adds up to:
  - `READ_RADAR`'s WCET, within its 15 ms budget, every 100 ms;
  - `rod_hold`'s WCET every 200 ms, a rate taken from its `wait(for: 200ms)`;
  - the runtime's interrupt handlers;
  - the 15% background.

  That total is checked against 85%.
- **Capacity.** One job row and slot, and a timer entry for the task.

On a restart while the job is sleeping, the wait is re-armed, with `cmd` and `clicks` as the
`goto` captured them for the arm. Clicks that came during the restart are in the next
cycle's total, so none is lost. The throttle holds its last command, because `$dps::set_thrust`
sends only changes (section 13).

### 16.6 Testing restarts

Checkpoint D runs this in its phase-3 form, `tests/programs/restart/ex16_6.moon`: one implicit
job and no shared data, so the count is a value passed through the `goto`; its header lists each
change. The full form comes with phase 4 (jobs, shared data, programs).

Test programs gain a header that forces a hardware restart (GOJAM) at a named point, through the
yaAGC debugger, and then checks the final values:

```moonshot
// expect: ASSRTVAL = 10
// restart-at: wait.entry, hit 3, after 200 cycles    # while the job waits the third time
// restart-at: countdown.body,  hit 5    # the fifth goto's arguments worked out, not yet saved
// restart-at: countdown.save,  hit 7, after 5 cycles      # in the middle of a save into countdown

var ticks_seen: int = 0;                    // written only by job T

state countdown (remaining: int) {
    ticks_seen = ticks_seen + 1;               // a working copy (rule 3); the body reads its own write
    if remaining <= 0 {
        $tests::exit_with(value: ticks_seen - 1);
        done;
    }
    goto wait(for: 10ms) then goto countdown(remaining: remaining - 1);
}

job T(priority: 10, on_error: OnError::Restart) {
    state start () {
        goto countdown(remaining: 10);
    }
}
```

The body runs to completion 11 times, for `remaining` from 10 down to 0, so the right answer is 10
whatever the restarts did. Each restart point exercises a different rule:
- In the wait: its due time is saved, and the wait is re-armed for what's left (section 7).
- After the unsaved increment: the working copy is thrown away (rule 3). Without rule 3 the test
  reads 11.
- In the middle of the save: the journal rolls the save forward (rule 4).

Each `restart-at:` line is a run of its own, with one GOJAM; the program also runs once without.
The points are `state.entry` (the state's first instruction, where `wait` and `wait_until`
wait), `state.body` (each `goto` or `done` of the body, once its arguments are worked out and
before the save, counted together) and `state.save` (the save routines that enter the state, from
any state's `goto`, counted together); a label of the runtime, such as `WAKER`, names a point
there. `, after N cycles` puts the GOJAM that many MCTs after the hit: into the wait, or the
middle of a save. The harness gets the labels of the named points from the compiler
(docs/testing.md lists them).

### 16.7 What one `goto` becomes

`goto wait_until(time: tick_at) then goto countdown(remaining: remaining - 1, tick_at: tick_at +
1s)` from 16.2 is two gotos. The first, in `countdown`'s body, goes into `wait_until`: its save
copies `tick_at` into `wait_until`'s `time`, and the site's number into its site word.
`wait_until`'s entry is `DCA WAITUNTIL.TIME; TC SLEEPJOB`, and its `exit reached` enters the arm,
`countdown.then.reached`, which reads `remaining` and `tick_at` in place, from `countdown`'s
workspace: nothing writes it while the job waits (6.7). The second `goto`, in the arm, is the one
below, in generated assembly: what the compiler makes of tests/programs/restart/ex16_2.moon,
16.2's form (which adds 2 cs, not 1 s), with readable labels in place of its generated ones (a
test checks the two match, but for the labels). The job is `COUNTER`, row 3 of the job table;
the program has two others, `MAIN`, row 1, which starts it, and `DSKY`, row 2, which every
program has, so each state entry is a yield. The
`CA`/`TS` pair that copies `display_value` is 16.2's shared data, which ex16_2 doesn't have; the
test leaves those two lines out, by name.

```
                # 1. stage (interruptible; reads countdown's parameters, which the save
                #    routine writes): the arguments, each in its own staging word
ARM.ENTRY       CCS     NEWJOB                 # the yield at every state's entry: a higher
                TC      CHANG1                 #   priority job waiting? switch to it
                CAE     CDWN.REMAINING         # the arm reads countdown's own words
                AD      NEGONE                 # remaining - 1, unchecked: the arm knows
                TS      ARM.ARG.REMAINING      #   remaining >= 1, as countdown did (see below)
                EXTEND
                DCA     TWOCS
                DXCH    ARM.ARG.TICKAT
                EXTEND
                DCA     CDWN.TICKAT
                DAS     ARM.ARG.TICKAT         # tick_at + 2cs, checked: A is the overflow
                EXTEND
                BZF     ARM.AGREE
                TC      LIMIT
                DXCH    ARM.ARG.TICKAT
                TC      CHKFAIL
                OCT     03001
ARM.AGREE       EXTEND
                DCA     ARM.ARG.TICKAT
                TC      AGREE                  # give the two words one sign
                DXCH    ARM.ARG.TICKAT

                # 2. save (journaled): SAVE marks the job's save pending, runs the save
                #    routine below, then clears the mark
ARM.CHECK       INHINT                         # the goto's checkpoint (countdown.then.reached.body)
                TC      OWNWORD                # stopped or sent to start? then don't save
                OCT     00003                  # job row 3, COUNTER
                CAF     ARM.SAVCADR            # CADR ARM.SAVE
                TC      SAVE
                OCT     00003
                TC      OWNWORD                # again: did its own save stop it?
                OCT     00003
                RELINT

                # 3. enter the new state
                TCF     CDWN.ENTRY

                # the save routine: staging -> the new state's parameters, then the point
ARM.SAVE        CAE     ARM.ARG.REMAINING
                XCH     CDWN.REMAINING
                EXTEND
                DCA     ARM.ARG.TICKAT
                DXCH    CDWN.TICKAT
                CA      G1.WC.DISPVAL          # shared data's working copy -> display_value
                TS      DISPLAY_VALUE
                CAF     CDWN.POINT             # countdown's entry, a point of COUNTER's resume table
                TS      COUNTER.WORD           # COUNTER's resume word
                TCF     SWRETURN
```

`CDWN.ENTRY` is a point of `COUNTER`'s resume table. On a restart, before anything else, the runtime
checks each job's save-pending word, which `SAVE` set to `ARM.SAVE`'s `CADR`. If it's set, the
runtime runs the routine again, the copy and the resume word, then resumes `COUNTER` at the point
its word now holds (rule 4). The routine can run twice, and the second time does what the first
did: it reads only staging words and constants, never a word it writes. A restart while the job
sleeps lands on `wait_until`'s entry, whose point the first `goto`'s save set, and re-arms the
wait from the saved `time`: nothing the arm's save writes (tests/programs/restart/wake_kept.moon).

`remaining - 1` has no check here: in `countdown`'s body range analysis knows `remaining >= 1`
at the `goto`, and the arm reads `remaining` in place, where nothing changes it before the arm
runs, so the analysis starts the arm with what `countdown`'s slot held at its `goto`s. `tick_at +
2cs` keeps its check, since `tick_at` is known only by its type.

A job's points are numbered from 1, its start state's entry first. Its resume table is a `2CADR`
a point in one bank, so a job has at most 511 points (E0817).

## 17. Decisions and open questions

### 17.1 Decided

Each decision is reflected in the sections given.

1. **Self-`goto`** (6.2). Repeating is a `goto` to the same state, which passes what carries
   over as its arguments; `goto S(a: x, ..)` keeps the rest. A loop inside a body can't wait.
2. **Effects** (6.4). Two classes, `repeatable` and `once`, which answer the one question
   restarts ask: what if this happens twice? A sub declares `once` in its signature and its callers
   write `commit` (docs/proposals/restart-model.md part 2); `@asm` blocks and runtime functions
   declare it too. They feed restart safety. A "safe to
   repeat once" class was considered and dropped: restarts can come in bursts, so it would mean
   nothing. A separate `pure` class was dropped too: the optimiser doesn't move reads, so nothing
   needed it.
3. **The DAP** (8.2). Written by the program, like all flight software: an ordinary task, with
   `timer: Timer::T5` to run it from T5RUPT. The runtime owns only the T5RUPT dispatch. Principle 7 draws the line:
   the runtime is the scheduler, restarts, alarms, interpreter, pinball and hardware
   access; everything that flies is the program's.
4. **Pinball** (9). Pinball's code is Luminary's, with two small changes. The language declares
   nouns, for display and load, and the compiler writes the tables, because it has to write them
   anyway and declaring them lets it check them. Extended verbs and loads run in pinball's job,
   with transactional writes.
5. **Error policy** (10.2). `on_error` defaults to `OnError::Abort`, the only policy that cannot hide a fault;
   `Restart` and `Continue` are opted into on the job.
6. **Units** (2.2). Three dimensions, with algebra over them, angles as named dimensionless
   units, and a fixed list of named units needed by AGC programs. No user-defined units.
7. **Loop bounds** (4). Every `while` has a constant `bound`. Running out is a failed check, which
   the loop's optional `else` handles where the loop is.
8. **Ranged types** (2.5). `T in lo..hi`, inclusive. They let a check be paid once, where a value
   enters the range. Arithmetic gives the base type.
9. **Vector intrinsics** (5.2). Element by element.
10. **Records** (2.1.1). Declared with `type`, built with every field named, read untorn as a
    whole. For values that must agree.
11. **Tasks** (8.2). Periodic, or scheduled by a job or task. Hardware events aren't tasks: the
    runtime counts them and programs read the count.
12. **`start`** (8.1). Saved with the starting job's next `goto`. Starting a running job
    is an alarm, and the start is dropped.
13. **Program changes** (9.1). Jobs and tasks listed in both programs keep running; the select
    stops the others in its save.
14. **A state is its parameters** (6.1; docs/proposals/restart-model.md, part 1): a state has one
    restart point, its entry, and waits only in a `goto`.
15. **The safety review's fixes.** A review for safety found gaps where two contexts meet, or
    where something ends. Each is closed by a rule or a check, with no new syntax:
    - one writer per hardware output, per program, like shared data (13), and one writer per
      shared variable per program rather than for the whole build (8.3);
    - a select stops the jobs the new program doesn't list in its save, so none runs on memory
      the new program reuses (9.1);
    - a task's stores are all or nothing: its end save publishes its working copies (8.2);
    - a shared `Option` whose writer a select stops becomes `None` (8.3; not built yet);
    - an abort selects the program's abort program, whose jobs set the outputs it leaves behind
      (10.2);
    - time with interrupts inhibited counts as blocking in the timing analysis (12.3);
    - the compiler checks what it can of an `@asm` block, and the report lists what it trusts
      (13, 12.5);
    - interpretive expressions must fit the push-down list (3.4).

### 17.2 Decided after checking Luminary (Ryan, 26 Dec)

1. **The throttle command keeps the journal** (section 13): `$dps::set_thrust` sends the
   difference from the last command, so it doesn't depend on the accelerometer data. Luminary
   instead sends commanded minus *measured* thrust each pass, which also corrects for the
   engine's lag. A program that wants that can compute it itself.
2. **Landing radar in tests** is yaAGC patch 0028 (architecture.md 11.4).

Nothing is open now but 17.3.

The Luminary facts the design relied on were checked against the source; the answers, with file
and line, are in [luminary-notes.md](luminary-notes.md).

### 17.3 Open

1. **Calls deferred to the next save** (6.4, 8.2). A request (`$core::start`, `$core::arm` and the
   rest) takes effect only when its caller saves, so a restart before the save drops it and one
   after doesn't repeat it: it's safe anywhere a `repeatable` call is, without being one. The
   compiler models only the two classes of 6.4, and treats a request as repeatable; whether it
   should be an effect of its own is open.

## 18. Appendix: runtime modules used in this document

Most of these signatures are illustrative, and the real set comes from the runtime work. `$pipa`,
`$imu`, `$lm`, `$rcs`, `$att`, `$fdai`, `$dps::set_thrust` and `$dps::trim` are the stdlib's (crates/compiler/src/stdlib, designed in
docs/proposals/hardware.md). A `once` one is
declared with `once` in its signature, `extern fn $imu::torque(pulses: vec<int>) once`, and called
with `commit` (6.4).

| Function | Effect | Notes |
|---|---|---|
| `$clock::now() -> time` | repeatable | TIME2/TIME1 |
| `$dsky::show(verb: int, noun: Noun)` | repeatable | select a display or monitor verb and noun |
| `$dsky::refresh()` | repeatable | update the current display |
| `$dsky::flash(verb: int, noun: Noun) -> Key` | (open: 9.4) | flash and wait |
| `$pipa::read() -> Reading` | repeatable | the PIPA counters, unzeroed, and the time, read together: `{ x, y, z: int, at: time }` |
| `$lr::request(beam: Beam) -> bool` | output | ask the landing radar for one beam's reading; false while one is in flight |
| `$lr::range() -> Option<Range>`, `$lr::velocity() -> Option<Velocity>` | repeatable | the last reading of that kind, with its time, CDUs and antenna position, or `None` |
| `$lr::antenna() -> Option<Antenna>`, `$lr::move_antenna(to: Antenna)` | repeatable, output | the antenna's position from ch33, and the command to move it (ch12 bit 13) |
| `$lm::rod_clicks() -> int` | repeatable | the running total of ROD switch clicks, +1 or −1 each, which MARKRUPT counts; wraps |
| `$lm::att_hold() -> bool` | repeatable | the mode control switch is in ATT HOLD (channel 31 bit 13 clear) |
| `$lm::rhc_out() -> bool`, `$lm::rhc() -> Rhc` | repeatable | the rotational hand controller is out of detent (channel 31 bit 15 clear), and which way about each axis, `{ pitch, yaw, roll: int in -1 .. 1 }` from bits 1-6 |
| `$dps::set_thrust(value: Thrust)` | repeatable | the throttle command, absolute, 0 to 43 400 N. The runtime journals it and sends the change (section 13). |
| `$dps::trim(pitch, roll: Drive)` | repeatable | the DPS trim gimbal's drive each axis (`Minus`, `Hold`, `Plus`), channel 12 bits 9-12, 0.2 deg/s while set; keeps the channel's other bits. A restart stops the drive until the next call. |
| `$imu::torque(pulses: vec<int>)` | once | gyro torquing pulses: incremental, so repeating them torques twice |
| `$imu::cdus() -> Cdus` | repeatable | the gimbal angles, read together: `{ x, y, z: sp<B-1, rev> }` |
| `$rcs::fire(yaw, pitch, roll: Torque)` | repeatable | the RCS jets for a torque each axis (`Minus`, `None`, `Plus`), Luminary's selection, written to channels 5 and 6 whole: an absolute command. `$rcs::off()` turns them all off. A restart turns them off, and nothing fires them again until a state does. |
| `$rcs::open() -> Jets`, `$rcs::fire_axes(jets: Jets, p, u, v: Torque)` | repeatable | the jets channel 32's isolation valves leave, `{ ch5, ch6: int }` as channel words (a yaw couple only whole), and a firing about Luminary's P, U and V axes with only those jets |
| `$att::gimbal_to_body(cdus: Cdus) -> Gp` | repeatable | the DAP's gimbal-to-body elements, Luminary's GPMATRIX: `{ m11, m21, m31, m22, m32: sp<B0> }`, from four `sp` sines and cosines, about 300 MCT, basic |
| `$att::to_body(m: Gp, d: Cdus) -> Body` | repeatable | a CDU difference in body axes, `{ p, q, r: Angle }`, as DAPIDLER turns it; each sum saturates |
| `$att::smnb(cdus: Cdus) -> mat<dp<B1>>` | repeatable | the stable-member-to-navigation-base matrix, FLESHPOT's XNB, Rx(x) Rz(z) Ry(y) from the `sp` sines, built in basic code; `smnb * v` is CDU*SMNB |
| `$fdai::show(e: Body)` | repeatable | the FDAI's attitude error needles, as Luminary's NEEDLER drives them: each DAP cycle, the change from what they show goes to the CDU error counters (CDUXCMD-Z, channel 14 bits 13-15) in steps of 5 × 2^-14 rev, each error limited to ±384 steps. An output: one writer a program. Its first two calls enable the counters (channel 12 bit 6); a restart zeroes the needles, and the next two enable them again. |
| `$task::schedule_at(which: Task, time: time)` | (saved: 17.3) | run a one-shot task once at `time`, made at the caller's next save (section 8.2) |
| `$program::select(next: P)` | (a state: saved) | select `P`, in the caller's save (section 9.1) |
| `alarm(code)` | repeatable | an intrinsic (section 10), listed for its effect |
| `$runtime::sleep_until(t: time)` | (internal) | the wait at the entry of `wait` and `wait_until` (section 7) |
| `$tests::exit_with(value: int)`, `$tests::set(slot: int, value: int)` | repeatable | test harness: `set` stores into a numbered result slot |
| `goto $tests::pass`, `goto $tests::fail(code: n)` | (ends the state) | test harness: the test passed, or failed with the code (section 6.6) |
