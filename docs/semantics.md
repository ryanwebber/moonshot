# Moonshot language semantics (draft)

Status: **design draft, for discussion**. Almost nothing here is implemented yet. Today's compiler
handles `state` and `sub` bodies, `let`, `+`, named-argument calls, `return`, `$tests::` and `@asm`,
with one type, `WORD`. Section 15 lists what exists. The examples use the proposed syntax and won't
compile until the features they use land.

The goal is a language for writing an LM guidance computer program: P63 through P66 and the
routines under them. It runs on the real Block II AGC through yaYUL and yaAGC, alongside a runtime
adapted from Luminary (Executive, Waitlist, restart, interpreter, pinball). Every construct below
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
   spelled out where it applies: `saturate` and `wrap` at the operation, `on_error: continue` on
   the job or program, and `@asm` blocks, which nothing checks.
3. **Restarts are part of the language.** A program has to survive a hardware restart in the
   middle of anything, as Luminary did. States and their parameters say what survives. The
   compiler generates the phase bookkeeping that Luminary's programmers wrote by hand.
4. **Static answers to "does it fit?"** The compiler reports fixed memory, erasable memory,
   worst-case time, CPU load and runtime capacity (job slots, Waitlist slots, restart groups). You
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
   AGC program needs and no program should have to write in assembly: the Executive, the
   Waitlist, the restart path, alarms, the interpreter, pinball's keyboard and display handling
   with the standard verbs, and typed access to the hardware. All of it is adapted from Luminary.
   Everything that flies is the program's: guidance, navigation, the autopilot, the major modes
   and the extended verbs the crew calls from the DSKY.

### 1.1 Keywords

The whole list:

| Kind | Keywords |
|---|---|
| Declarations | `type` `enum` `const` `shared` `sub` `state` `requires` `job` `task` `program` `noun` `verb` |
| Statements | `let` `var` `if` `else` `match` `for` `in` `while` `bound` `return` `goto` `done` `start` |
| Expressions | `as` `not` `and` `or` `true` `false` |

Everything else is a name: intrinsics such as `saturate` and `clamp`, runtime functions such as
`$program::change`, and `Some` and `None`. `_` is the wildcard pattern in `match`.

Annotations (`@period`, `@budget` and the rest, section 12.2) are written before the declaration
they apply to.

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
| `mat<dp<Bk>>` | 18 words | a 3×3 matrix of `dp` |
| `int` | 1 word | an alias for `sp<B14>`: whole numbers −16383 to 16383. This is today's `WORD`. |
| `bool` | 1 bit when stored | `true` or `false`. Stored `bool`s (values and shared data) are packed into flagwords (section 8.3); locals and parameters take a word. |
| `enum E { … }` | 1 word | a closed set of named values |
| `time` | 2 words | an alias for `dp<B28, cs>`: mission time, as in TIME2/TIME1 |
| `Option<T>` | T plus 1 word, or T alone when T is an enum or `bool`, whose spare value is `None` | a value that may be missing, such as a stale radar reading. `match` must handle `None`. |

There are no user-defined generic types, arrays (beyond `vec` and `mat`), strings or pointers.
`vec`, `mat` and `Option` are built in. So are three types that name declarations: `Task` (a
declared `task`, for `$waitlist::schedule`), `Noun` (a declared `noun`) and `Key` (the crew's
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
  for shared data, working copies in a job.
- **Reads of a shared record are untorn as a whole** (section 8.3). That's what records are for:
  values that must agree, such as a position, a velocity and the time they're valid at, can't be
  seen half-updated.
- There are no methods, no generic records, no equality, and no recursive records.

Declarations at module level (types, constants, subs, states, jobs, tasks) are order-independent.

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
  sp<B14, s>` from `cs`. It inserts a multiply by the constant factor, and a range check if the
  result could overflow. It never converts between dimensions: `m` to `m/s` is a compile error.
  *Today* only a factor of exactly 1 converts (`m*rad` to `m`); any other is E0140, not
  supported yet (ir.md lists the deferral). A literal converts to its place's unit exactly, at
  compile time, so `let t: sp<B14, cs> = 2s;` is 200 cs.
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
| S `/` S, D `/` S | `sp`; units divide. The scale comes from context (below). | `DV` divides a double-length dividend in A and L by a single-length divisor, giving a single-length quotient. Basic. |
| D `/` D | `dp`, scaled the same way | `DDV`. Interp. |
| `-a`, `abs(a)` | the same type | `CS`, or `CCS`-based. Can't overflow. Basic. |
| `a < b` and the other comparisons | `bool`. The operands must have the same unit. `−0` and `+0` compare equal. | basic |
| element by element on `vec<sp>`: `a + b`, `a - b`, `v * s` | as for the scalar operation, per component | basic: three of each |
| `vec<dp>` and `mat`: the same, and `m * v` | as for `*`, at B(a+b), plus 2 for `m * v` (three terms summed) | Interp |
| `dot(a, b)` | B(a+b), as the interpreter's `DOT` gives it: three products summed with no shift. Checked: an overflow (the interpreter's OVFIND) raises the overflow alarm. | Interp |
| `cross(a, b)` | B(a+b+1): two products differenced | Interp |
| `abs(v)` (length), `unit(v)` | `abs` is Bk, as `ABVAL` gives it, and checked; `unit` is B1 (a half-unit vector) and dimensionless, and a zero vector raises the overflow alarm | Interp |
| `sqrt(x)`, `sin(x)`, `cos(x)`, `asin(x)`, `acos(x)` | `sqrt` of B2k is Bk, and a negative argument is a check failure (the interpreter's 1302). `sin` and `cos` take `rev` and give B1; `asin` and `acos` take B1 and give `rev`. | Interp |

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
- **Division by zero** (±0).
- **A narrowing `as`** that loses range.

There are two ways to say what should happen instead, and both are written where the arithmetic
is (section 5.2):
- **`saturate(e)`**: the outermost operation of `e` saturates instead of failing. It saturates at
  the limits of its result type, which for a ranged type are the declared range. `saturate(a +
  b)`, `saturate(h / v)`, `saturate(x as Accel)`. Division by zero gives ± the maximum, with the
  dividend's sign. This is the normal choice in control laws, and it's what Luminary's DAP does by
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

`vec<dp>` and `mat` operations, `D * D`, `D / D` and the math functions compile to Luminary's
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
  **The compiler makes one copy per context that can reach the sub** (section 8.4). A sub called
  from two jobs, or from a job and a task, therefore can't corrupt itself, even if a job switch
  happens in the middle of a call. Copies that can never be live together share memory (section
  11). The AGC has no base register, so a sub's instructions name its workspace's addresses
  directly, and each copy of the workspace needs its own copy of the code. That costs fixed
  memory, which the memory report shows per sub. Most subs are reached from one context and cost
  nothing extra.
- A sub's effect (section 6.4) is inferred from what it calls.

### 5.2 Intrinsics

Intrinsics are built into the compiler. They take their first operand positionally, like an
operator, and any further arguments by name:

| Intrinsic | Meaning |
|---|---|
| `abs(x)`, `dot(a, b)`, `cross(a, b)`, `unit(v)` | math; `dot` and `cross` take both operands positionally |
| `sqrt(x)`, `sin(x)`, `cos(x)`, `asin(x)`, `acos(x)` | interpretive math (section 3.1) |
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
   kept the same way: the body works on working copies, and they're saved with its `goto`.
4. **Every save is journaled.** `goto S(args)` lowers to three steps:
   1. **Stage.** Evaluate the arguments into the job's staging area. This may read the current state's parameters freely, so `goto
      countdown(remaining: remaining - 1)` works. It's interruptible, and it can fail: a restart
      here runs the old state again, and nothing has been saved.
   2. **Save.** The compiler emits the copy and the phase change as a *save routine*: copy the
      staged arguments into S's parameters, and the working copies of shared
      data into the shared data, then `PHSCHNGX` to (the job's group, S's entry phase). The job
      then saves under one `INHINT`, through the runtime's `SAVE`, in three steps:
      1. **set** the group's *save-pending* word to the routine's CADR, in one `TS`, after
         staging is complete;
      2. **call** the routine;
      3. **clear** the word.

      Then `RELINT`.
   3. **Enter.** Jump to S's entry.

   GOJAM ignores `INHINT`, so a restart can land in the middle of the copy. The restart path checks
   each group's save-pending word before anything else, including before Luminary's check that
   each `PHASE`/`-PHASE` pair matches. A GOJAM between those two writes would otherwise be alarm
   1107 and a fresh start, which loses every group. If the word is set, staging was complete,
   because it's filled before the word is set. The restart path calls the routine again, so it
   redoes the very copy and phase change that were interrupted, writing both words of the pair.
   A restart therefore sees either the old state whole or the new state whole. The routine copies
   so that running it twice does what running it once did: it reads only staging words, so in a
   `goto` of a state to itself an argument that reads another parameter is staged in a word of its
   own first.

   This is a write-ahead journal with a single entry. It costs one word per restart group plus a
   staging area per job, which all the job's states share. Luminary's `PHASCHNG` does its own
   `INHINT` and always ends with `RELINT`, whatever the caller's state, so the adapted runtime gets
   a variant, `PHSCHNGX`, that leaves interrupts alone. Like the original, it uses `ITEMP` and
   `RUPTREG` temporaries, so no interrupt handler may call it.

### 6.2 Moving on: `goto`

| Form | Meaning |
|---|---|
| `goto S(a: x, b: y)` | Save `S` and its arguments, then run `S`. |
| `goto S(a: x, ..)` | The same, with every argument not named unchanged. Only for a `goto` to the same state (E0808). |
| `goto wait(for: d) then goto S(…);` | Wait `d`, then run `S`: `wait` is a state, and the arm goes on (section 7). |
| `goto wait_until(time: t) then goto S(…);` | Wait until the mission time `t`, then run `S`. |
| `goto S(…) else { … }` | Check `S`'s `requires` on the arguments first, and run the block instead if they don't meet it (section 6.5). |
| `goto abort(alarm: c)` | Record the alarm, light PROG, make the outputs safe and end the program (section 6.6). |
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
  deadline, and once it has passed `wait` exits and its arm goes to `S`.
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
- `done` saves, ends the job (`ENDOFJOB`), and deactivates its restart group. The deactivation
  is part of the save (a `PHASCHNG` to phase 0 inside it), so a restart sees either the job
  still in its last state or the job gone, never a finished job that runs again. The memory of
  its parameters can then be reused. (Until phase 4 there's one job, and its end is the program's:
  `done` saves instead a phase whose restart goes to the test runtime's `EXIT`, so a restart
  after it ends the program again. docs/ir.md, `Done`.)
- `$program::change(to: P)` also ends a state (section 9.1).
- A path through a state body that reaches the end with no `goto`, `done` or program change is a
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

An earlier draft split `repeatable` into `pure` (reads) and `idempotent` (absolute writes). Nothing
in the language treated them differently once the optimiser stopped moving reads, so they're one
class.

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
  deadline wraps, as the mission clock does); `wait_until(time: t + 1s)` can.
- The rule runs after range analysis, so it sees what range analysis proved: a branch that always
  goes one way is followed that way only.

**What it can't promise.** A hardware restart (a power transient, a parity fail, the Night
Watchman) can land between the action and the save, and repeat the action. No language can prevent
that: an effect on the outside world can't be part of a save to erasable memory. The window is the
few instructions between the action and the save, and a burst of restarts can repeat it several
times. So `once` functions in the runtime are designed to tolerate repeats where they can, for
example by journaling a pulse count before issuing it.

A task can't `commit` (section 8.2): it has no saved state, so nothing could stop a restart from
repeating its action. (Tasks aren't built yet, so nothing checks this.)

The common runtime operations aren't `once`, because the runtime records them as part of the
save:
- `$waitlist::schedule` from a job;
- `start`;
- the Waitlist wake of a wait, `wait` or `wait_until`.

The restart path re-establishes them (sections 7 and 8.2). That's how Luminary's restart tables
re-create waitlist tasks and jobs.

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
  and it may call only repeatable subs: no `commit`, no `once` call (E0810). `main` can't have a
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
- **`goto abort` is a save into the runtime's abort state.** The state stages what `FAILREG` will
  hold with the code added, as `ALARM` adds one, then saves like any `goto`: the save routine
  copies the staged words into `FAILREG`, lights PROG, and changes the job's phase to the abort
  state's. That state runs the program's `safe:` sub (section 10.2) and ends the program. A
  restart before the save runs the state again, which stages the same words again; one after it
  runs only the abort state, so the alarm is recorded once, wherever a GOJAM comes.
- **`goto abort` is always safe after a `commit`.** Nothing after it runs the state again, so
  nothing committed fires twice.
- **`goto restart` is a software restart (`BAILOUT`).** It records the alarm and restarts every
  active group from its current phase: the state runs again from its entry, with its saved
  arguments. That's what the 1202s did on Apollo 11, but on purpose, for a fault a fresh run of the
  state may clear. Since the state runs again, a `goto restart` after a `commit` is E0412, as any
  failure there is: the restart would run the action again. Abort instead.
- **A restart that comes back to the same `goto restart` loops,** so the state needs a condition
  that changes across restarts, such as the clock or an input. More than three restarts with no save
  between escalate to an abort with alarm 1110 (section 10.3).
- **Both end a path,** so a `goto … else` block (section 6.5) may end in either.

Until phase 4 brings `safe:` subs, P00 and the program's other jobs, the abort state runs an empty
`safe:` and ends the program at the test runtime's `EXIT`, as `done` does (docs/runtime.md).
`alarm(code)` and `check` stay what they were: they record an alarm and the state goes on (or not,
by the error policy), where `goto abort` and `goto restart` always leave the state.

**Tests end in a state too.** `goto $tests::pass;` ends a test program as passed, and
`goto $tests::fail(code: n);` as failed, where `n` is a constant from 1 to 16383 that says which
check failed (E0208 outside that, E0504 if it isn't a constant). Each records how the program
ended, in `TESTEND` and `TESTFAIL`, both words with one instruction, and then ends like `done`,
so a restart after it finds the program done and the words written. Neither has parameters to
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
hidden parameter after its own, `$site`, and `exit` is a chain of `$site == i` branches, each a
`goto` to that site's arm. An arm's parameters are the exit's values, then what it captures and
the `$site` it keeps, read in place (`Body.in_place`): each names the slot of the state the arm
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
state wait (deadline: time) exits { elapsed, } { … }
state wait_until (time: time) exits { reached, } { … }
```

- `wait(for: d)` saves its deadline, `$clock::now() + d`, not `d`. The sum wraps as the mission
  clock does, at 2^28 cs (about 31 days), so it can't fail; `d` is a time (E0118). `for` is the
  argument's name; inside, the parameter is `deadline`.
- `wait_until(time: t)` takes a `time` (E0118), and saves it as it is.
- **The deadline is the wait's parameter**, saved by the `goto` into it like any argument, with
  the arm's site; the arm reads the caller's values in place (6.7). The wait's entry waits until it: a
  Waitlist wake task, then `JOBSLEEP`; the task does `JOBWAKE`. That's what Luminary's `DELAYJOB`
  does, but `DELAYJOB` has only 3 slots and takes a relative delay, so the runtime does it
  directly. Each pending wait uses one Waitlist slot (section 12.4). If the time has passed, the
  wait exits at once. (Until phase 4 the runtime's `SLEEPUNT` loops on `DELAYJOB` with the time
  left: with one job, one slot is enough. docs/ir.md, section 9.)
- **A restart while the job waits re-arms the same wait**, for the time that's left: a timer
  doesn't start from zero. **A restart after the wait exits runs the arm without waiting
  again**: the exit's save has moved the job on.
- The arm is a state like any other, so what it goes to after the wait has no wake time and no
  wait of its own: a state waits only by going to `wait` or `wait_until`. Range analysis knows
  what an arm captured as the caller knew it at its `goto`s, since the arm reads it in place, so
  a check removed before the wait stays removed in the arm (16.7).
- `wait` and `wait_until` are names a program can't use for its own states (E0101), and
  `goto S(…) after d` and `goto S(…) at t`, the old way to wait, are errors that show the new one
  (E0816).

There's no "wait for a condition". A job that should react to something polls it on its own
cycle, or a periodic task that sees it `start`s a job (section 8.2), which is how Luminary does
it. Waiting for the crew (section 9.4) and the bare `yield;` that let higher-priority jobs run in
the middle of a long computation are gone with `yield`; the timing analysis still inserts priority
checks inside long bodies (section 8.1). A long computation is split into phases (6.3).

## 8. Jobs, tasks and shared data

**Unsettled.** How jobs and tasks are declared and started (`job { … }`, `start`, `task` here, or
standard library calls) has no settled design, and is to be settled in a proposal before phase 4
(implementation-plan.md, phase 4). What the runtime guarantees below holds whatever the syntax.

### 8.1 Jobs

A job is a state machine run by the Executive. It's a Luminary job with a priority and a restart
group. The compiler assigns the groups and their phases.

```moonshot
job rod_guidance {
    priority: 22,
    start:    rod_hold(commanded: -1.0m/s, clicks_seen: $lm::rod_clicks()),
    on_error: restart,                     // section 10
}
```

- A job is a singleton. `start rod_guidance` creates it in its `start:` state. The arguments
  there are evaluated when the `start` runs, so they can read shared data and call repeatable
  functions.
- **`start` is journaled.**
  1. It stages the first state's arguments into the *starter's* staging area.
  2. Under `INHINT` and save-pending, it copies them into the new job's parameters and activates
     the new job's group with `PHASCHNG`. A `start` from a job happens in the starting job's next
     save, along with its own; a `start` from a task happens at once, since the task already
     runs with interrupts inhibited.
  3. It creates the job, with `NOVAC`, or with `FINDVAC` if the job uses the interpreter (the
     compiler infers which).

  If a restart lands after step 2, the restart path creates the job from the group's phase, even
  if the `NOVAC` never happened. That's how Luminary's restart tables re-create jobs.
- **Starting a job that's already running** is tested inside the save, so it can't race with
  the job ending. The `start` is dropped and `ALM_JOB_RUNNING` is raised as a plain alarm: the
  running job carries on, and the starter isn't affected. Overload shows on the PROG light rather
  than as a silent duplicate.
- A higher-priority job pre-empts at the next priority check. In Luminary that's `CCS NEWJOB` then
  `TC CHANG1` (the interpreter makes the same test between instructions), or at `ENDOFJOB` and
  `JOBSLEEP`. The compiler inserts priority checks at waits and at the back-edges of
  long loops, including loops inside subs, according to the timing analysis (section 12).
- **The hardware limits this.** The Night Watchman forces a GOJAM if `NEWJOB` isn't read for
  0.64 s. The TC Trap does the same after 5 ms of nothing but `TC`/`TCF`, and Rupt Lock after
  140 ms inside one interrupt or 140 ms with none. So the longest stretch between priority checks
  isn't only a latency question: the timing analysis checks it against 0.64 s, and checks every
  interrupt handler against 140 ms. Scratch words Luminary calls Exec temporaries don't survive a
  priority check, so the compiler never keeps a value in them across one.
- A state may belong to only one job. A state reachable by `goto` from two jobs' `start:` states
  is a compile error, because its parameters and phases belong to one restart group.
- **Test programs.** A file with no `program` is a test program: every job in it is started at a
  fresh start. A file with `state main` and no `job` gets
  `job main { priority: 1, start: main(), on_error: abort }`.

### 8.2 Tasks

A task is a Waitlist task. It runs at interrupt level, from T3RUPT, with interrupts inhibited, and
must be short.

```moonshot
@period(100ms)
@budget(150mct)
task read_radar() {
    altitude_rate = $lr::velocity_z();
}
```

The compiler restricts tasks:
- no `goto`, interpretive operations, or `commit` (6.4);
- the worst case fits the task's `@budget`, or 1 ms (about 85 MCT) if there isn't one;
- a task may `start` a job, `$waitlist::schedule` a task, and write shared data it owns.

**Scheduling.** A task runs in one of two ways:
- `@period(t)` makes it periodic: it runs every `t` while its program is selected. It's
  rescheduled from its *nominal* time (the time it was due), not from when it ran, so it doesn't
  drift. The period feeds the load analysis.
- Without `@period`, it runs only when a job or task schedules it, with
  `$waitlist::schedule(task: …, after: …)`. From a job it's saved with the job's next
  `goto` (section 6.4).

Hardware events, such as a click of the ROD switch, aren't tasks. The runtime handles them, as
Luminary does, and exposes what a program needs as a repeatable read, such as the running total
`$lm::rod_clicks()`. A job compares it with the total it last saw, so no event is lost and none is
counted twice.

**Restarts.** A restart empties the Waitlist. The restart path re-establishes:
- every `@period` task of the selected program, at its next nominal time after the restart. The
  nominal times are kept in erasable that is never overlaid, so a restart neither skips a period
  nor runs one twice in quick succession;
- every task a job had scheduled and saved. Its record is cleared when it starts, so a
  restart after that doesn't run it again;
- every job's pending wait (section 7).

**A task's stores are all or nothing.** A task has no `goto`, but GOJAM can still land in
the middle of it, and a task that stores a two-word `Option`, a record, or two variables would
leave half of them new. So the compiler gives each task's shared data two copies and a one-word
selector. The task reads the current copy, writes the other one, and as its last instruction
flips the selector with a single `TS`, which a restart can't split. A restart sees every store of
the task's last run or none of them. A job reading the data goes through the selector, with
interrupts inhibited (section 8.3). A task whose stores add up to one word gets no second copy,
because a one-word store can't be split. The cost, double the erasable for task-written data,
shows in the memory report.

A task that isn't re-run after a restart doesn't repeat itself either: a periodic task resumes at
its next nominal time, and a scheduled one's record is cleared when it starts. So a task can keep
its own state from run to run, such as a filter's last output, and update it with `x = x + …`.

**The digital autopilot is a task too.** The DAP is the LM's attitude control: about ten times a
second it compares the LM's attitude with the commanded one, fires RCS jets, and trims the descent
engine's gimbal. Like the rest of the flight software, the program writes it. Luminary runs it
from its own timer interrupt (T5RUPT) rather than the Waitlist, so its timing doesn't depend on
what else is queued. In Moonshot it's an ordinary task with `@interrupt(T5RUPT)` (section 12.2):

```moonshot
@interrupt(T5RUPT)
@period(100ms)
@budget(250mct)
task dap() {
    let error = wrap(attitude_target - $imu::attitude());   // CDU angles wrap; illustrative law
    let jets  = select_jets(error: error);                  // a program sub
    $rcs::fire(jets: jets);                                 // repeatable: sets the jet channels
}
```

It follows every task rule: no `goto`, no interpretive math, no `commit`, within its
budget, and its stores are all or nothing. The runtime only owns the T5RUPT dispatch, which
calls the program's `@interrupt(T5RUPT)` task each period and re-establishes it after a restart.
At most one task may claim T5RUPT. Guidance commands the DAP through shared data, such as
`attitude_target`, which a job writes and the DAP reads untorn.

### 8.3 Shared data

Data shared between jobs and tasks is declared at module level. There's one kind:

```moonshot
shared altitude_rate: Option<Rate> = None;           // written by a task
shared velocity: vec<dp<B13, m/s>> = [0.0m/s, 0.0m/s, 0.0m/s];  // written by a job
```

- **One writer.** Within each program, every shared variable has exactly one writer context
  (section 8.4): one job, the interrupt context, or the pinball context. A write from anywhere
  else is a compile error. Different programs may give a variable different writers, such as
  P64's and P66's guidance jobs, because a program change stops the old writer before the new one
  runs (section 9.1). The pinball context counts as part of every program, so a variable the crew
  loads has no other writer anywhere.
- **Initialised once.** Shared data is initialised at a fresh start (power-up, or `V36`). After
  that it keeps its value across restarts and program changes. A program that needs a fresh value
  sets it itself.
- **Data doesn't outlive its writer.** When a program change stops a variable's writer, and the
  new program doesn't give it one, a shared `Option` is set to `None` in the same save. A reader
  in the next program then sees "no data" rather than the last radar sample of a task that no
  longer runs. Data that can go stale should therefore be an `Option`, so that its type makes
  readers handle the absence. Data whose writer ended with `done` keeps its value: the job
  finished it on purpose.
- **Writes from a job are transactional.** They go into the job's working copy and are saved with
  its `goto` (rule 3). Every reader sees only saved values. The pinball context works
  the same way: an extended verb's or a load's writes are saved when it finishes.
- **Writes from the interrupt context are all or nothing** per task run (section 8.2).
- **Reads are never torn.** A multi-word value written at interrupt level can change halfway
  through a job's read, leaving a `dp` with the high word old and the low word new. This was a real
  AGC hazard. The compiler knows which reads are exposed, and reads those with interrupts
  inhibited (`INHINT` … `RELINT`). The cost shows in the timing report. Other reads need nothing:
  one-word reads can't tear, jobs only switch at priority checks, and saves happen with
  interrupts inhibited.
- **Values that must agree go in one variable.** Each read is consistent with itself, but two
  reads of two variables can straddle a write. So a reading and its validity are one
  `Option<Rate>`, not a `Rate` and a `bool`, and a navigation state is one record (section 2.1.1).
- **Stored `bool`s** are packed into flagwords, but only `bool`s with the same writer share a word.
  Setting a bit is a read-modify-write of the whole word, so a flagword written from two contexts
  could lose a bit.

### 8.4 Contexts

The contexts are:
- each job;
- the interrupt context, shared by all tasks, which can't pre-empt each other;
- the pinball context: pinball's own job, in which extended verbs and noun loads run (section
  9.3). It's a job like any other for pre-emption and torn reads, but it has no states and
  can't wait;
- the restart path, which also runs a program's `safe:` sub on an abort (section 10.2).

For every `sub`, the compiler works out which contexts can reach it and gives it one workspace copy
for each (section 5.1). That's what makes static workspaces safe with concurrency. It holds even
when a job switch happens in the middle of a call, because the other job has its own copy.

## 9. Programs, nouns and verbs (the DSKY)

**Unsettled.** This section is a starting point with no settled design: how programs, nouns and
verbs are declared (keywords, or values handed to the runtime) is open, and is to be settled in a
proposal before phase 7 (implementation-plan.md, phase 7).

### 9.1 Programs (major modes)

```moonshot
@load_limit(85%)
program P66 "rate of descent" {
    jobs:     [rod_guidance],
    tasks:    [read_radar],
    on_error: restart,             // for its tasks, extended verbs and loads (section 10)
    safe:     p66_safe,            // the outputs an abort leaves behind (section 10.2)
}
```

- A program is selected with `V37 E 66 E`, or from code with `$program::change(to: P66)`, which is
  how Luminary moves from P63 to P64 automatically. In Luminary a click of the ROD switch in P64
  enters P66 only with the mode switch in ATT HOLD, at the next guidance pass; clicks in AUTO are thrown away. Here that's P64's guidance job seeing `$lm::rod_clicks()` change, with whatever rule the program sets.
- **Entering** a program starts its jobs and its `@period` tasks. **Leaving** it stops the old
  program's jobs and tasks that the new one doesn't list; the runtime enforces this. A job or
  task listed in both keeps running undisturbed. Overlapping the job parameters of different programs
  (section 11) is worked out per job, from which programs list it.
- `$program::change(to: P)` doesn't return. It's journaled: one save records the new major mode,
  saves the caller's working copies, activates the groups of the new program's jobs and
  deactivates the groups of the old jobs that end. A restart before the save continues in the
  old program; a restart after it starts the new one.
- **An ending job never runs again.** Jobs switch only at priority checks and waits, so every
  other job is paused at one of them when the change is saved. The generated code there tests the
  job's group first thing on resuming, before it touches any of its parameters, and an inactive group
  goes straight to `ENDOFJOB`. Its unsaved working copies are dropped, it saves nothing, and
  it issues no output. That's what makes it safe for the new program's jobs to reuse its memory
  (section 11) at once. A wait or scheduled task of an ending job wakes it only to end
  it, and each task's generated prologue checks that its program is still selected. Until an
  ending job reaches its `ENDOFJOB` it still holds its core set and VAC area, which the capacity
  check counts (section 12.4).
- A job listed in P can't call `$program::change(to: P)`; that's a compile error. It would end
  the state it's called from with nowhere to go.
- The PROG display shows the current program.

### 9.2 Nouns

A noun is a display or load descriptor: which values appear in R1 to R3, and how they're formatted.

```moonshot
noun N60 {
    r1: display(horizontal_velocity, fmt: "xxxx.x", unit: ft/s),
    r2: display(altitude_rate,       fmt: "xxxx.x", unit: ft/s),
    r3: display(altitude,            fmt: "xxxxx",  unit: ft),    // declared in 0..30 km: fits
}

noun N89 {
    r1: load(landing_site_lat, fmt: "xxx.xx", unit: deg),        // V25 N89: the crew keys it in
}
```

- A noun names `shared` data, which is never overlaid and always valid. An `Option` shows as a
  blank register when it's `None`.
- `display(x, …)` shows a value; `load(x, …)` also lets the crew key one in with V21 to V25. A
  loaded variable's writer is the pinball context (section 8.4), so nothing else may write it.
  The keyed value is range-checked against the variable's type before it's stored; a value out of
  range is rejected with the operator error light, as pinball does.
- The compiler converts units for display and load: the crew saw feet, the guidance works in
  metres. It checks that the format can show the variable's whole range, after conversion, or the
  noun is an error.
- The compiler generates the noun tables in the format Luminary's pinball reads: the address,
  scale and format code for each register (`NNADTAB`, `NNTYPTAB`, and for nouns from 40 up `IDADDTAB` and `RUTMXTAB`). Pinball itself is
  copied from Luminary, with two changes: it reads multi-word values with interrupts inhibited
  where section 8.3 says they must be, and it blanks a register for `None`.

**Why the language declares nouns, rather than using Luminary's noun tables directly.** A thinner
layer would mean less compiler work, but Luminary's tables point at fixed erasable addresses, and
in Moonshot the compiler allocates erasable. So the compiler has to write the tables either way.
Declaring nouns in the language costs little more, and in return the compiler checks every noun: the
data exists, has one writer and is never overlaid, the units convert, and the scale fits the
format.

### 9.3 Verbs

The standard verbs come from pinball: V06 display, V16 monitor, V21 to V25 load, V37 change
program, and so on. Programs can define extended verbs:

```moonshot
verb V58 "enable/disable R2 radar" {
    radar_r2_enabled = not radar_r2_enabled;
}
```

An extended verb runs in the pinball context (section 8.4), at job level, as Luminary's do. It
runs to completion: no waiting, no interpretive operations, and only bounded loops. It writes
only data that the pinball context owns, and its writes are saved when it finishes, so a
restart in the middle leaves no half-done verb. A verb that needs more starts a job.

### 9.4 Crew dialogue

**Open** (docs/proposals/restart-model.md, section 8). Flashing a verb and noun and waiting for a
response was a `yield $dsky::flash(…)` in the middle of a body, and `yield` is gone: a state waits
only between runs, in a `goto`. Crew dialogue needs a `goto` whose argument arrives later, for
example `goto answered(key: wait $dsky::flash(verb: 99, noun: N62))`, with the request flashed
again after a restart. Nothing is built for it before phase 7.

## 10. Alarms and error policy

### 10.1 Raising

```moonshot
alarm(ALM_RADAR_DATA_BAD);              // record it, light PROG, continue
check(h > 0.0m, alarm: ALM_NEG_ALT);   // a failed safety check if the condition is false
```

Alarm codes are octal constants, as on the DSKY. V05 N09 shows the first alarm, the second, and the
most recent. The runtime raises the Executive overflow alarms 1201 and 1202 itself.

A program can't raise a code the compiler's checks use (the 030 block, 03000 to 03077, below) or
the runtime does (the 011 and 012 blocks: the Executive's, the Waitlist's and the restarts'), nor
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
policy is the job's `on_error` for code in a job, and the program's `on_error` for its tasks,
extended verbs and noun loads.

**`on_error` is required** on every job and every program. No default would be obvious. Luminary
chose case by case: a restart for Executive overload (the 1202s), an abort for a failure that made
going on unsafe, and an alarm and carry on for bad radar data. So the programmer chooses each time,
and the choice is visible in the declaration.

Until phase 3 brings jobs and programs, phase 1 takes the policy as a compiler option for the whole
program, `--on-error=abort` or `--on-error=continue` (abort if it's not given), and has no `restart`.
The compiled code is the same under both: only the runtime's `CHKPOL` differs.

| `on_error` | Lowering | Effect |
|---|---|---|
| `restart` | `BAILOUT` | a software restart: every active group runs its job's state again from its entry. That's what happened at the 1202s on Apollo 11. |
| `abort` | `POODOO` | put the outputs in the program's safe state (below), end the program's jobs and go to P00, with the alarm on the PROG light |
| `continue` | `ALARM` | record the alarm and carry on with a defined substitute (below) |

The `restart` and `abort` policies are a failed check doing what `goto restart(alarm: code)` and
`goto abort(alarm: code)` do on purpose (section 6.6), with the check's code. That's the story
the docs tell; the lowering is the runtime's: today a failed check under abort records its code
and ends the program at the test runtime's `EXIT` (`CHKFAIL`), and phase 4 makes it the abort
state's `safe:` sub and P00.

The substitutes under `continue` are what `saturate` would have given:
- overflow, a narrowing `as` and a failed division guard give the result saturated at the type's
  limit;
- division by zero gives ± the maximum, with the dividend's sign;
- a `while` bound running out leaves the loop;
- `check` just continues.

To handle one particular failure differently from the job's policy, handle it where it happens:
`saturate`, `clamp`, a `while … else`, or an `if` before the operation.

**What an abort leaves behind.** Ending the jobs doesn't stop the hardware: the engine would stay
at its last throttle setting and the jets at their last selection, and the restart path would
keep re-issuing the latched discretes (section 13). So every program that commands an output
names a `safe:` sub, and an abort runs it before `POODOO`. What's safe depends on the phase of
flight, so the program author writes it:

```moonshot
sub p66_safe() {
    $dps::set_thrust(value: 4_500.0N);   // illustrative: the author decides what's safe here
}
```

The `safe:` sub may make only repeatable output calls, with no interpretive operations and a
bounded worst case. It runs in the restart path's context, after the program's other writers have
stopped, so it's the one exception to the one-writer rule for outputs. The values it commands are
what the latches hold afterwards, so a restart in P00 re-issues the safe state, not the last
flight command. A program that commands no outputs needs no `safe:`; one that does and has none
is a compile error.

**The `safe:` sub must be repeatable.** A GOJAM can land anywhere in it, and the restart path
runs the abort state, so the sub, again from the top: what it commands has to come out the same
however many times it starts. So it may call only repeatable subs and make only repeatable
output calls (section 6.4), with no `commit`. This is the rule now; the compiler enforces it from
phase 4, which brings `safe:` (docs/implementation-plan.md, phase 4).

### 10.3 Restart loop protection

If a group restarts more than N times with no save in between, the runtime escalates to
`abort`, including the program's `safe:` sub, so a deterministic bug can't loop forever. A save
is progress only when a running job makes it: the save the restart path redoes (section 6.1)
doesn't reset the count, so a crash right after the redo still counts. Restarts with saves in
between, like Apollo 11's 1202s, never escalate, however many there are. The counts live in
erasable memory and only a fresh start zeroes them. N is a program EQUALS, `RSTLIMIT`, 3 unless
the program says otherwise. The abort raises alarm 1110.

## 11. Memory model

| Class | Lives in | Lifetime | Overlap |
|---|---|---|---|
| Code, constants, noun tables | fixed memory (36 banks) | forever | none |
| `shared` | erasable, unswitched when possible | forever: initialised at a fresh start | none. Data a task writes has two copies (section 8.2) |
| Job parameters (all its states, waits included) | erasable | while the job runs | **one union across the job's states**; across programs |
| The job's staging area | erasable | during a `goto` or `start` | shared by all the job's states |
| Working copies (`shared` data that a body assigns) | erasable | during one run of a body | can share with the staging area when they're never needed at the same time |
| Save-pending words | erasable | forever | none (one per restart group) |
| `sub` workspaces | erasable, one copy per context | during a call | **overlaid by call graph** |
| Runtime (core sets, VAC areas, restart words, pinball) | Luminary's erasable layout | forever | none |

- A job's states are never live together, so they share one region, sized for the largest state.
  The staging area is what makes this safe: the new state's arguments are computed before the old
  parameters are overwritten.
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
  - for every job segment: a run of a state's body, from its entry to its `goto` or `done`;
  - for every interrupt handler in the runtime;
  - for every stretch that runs with interrupts inhibited: tasks, saves, untorn reads, and the
    runtime's own `INHINT` sections, including pinball's.
- Loop bounds come from `for` ranges and `while … bound N`.

### 12.2 Annotations

| Annotation | On | Meaning |
|---|---|---|
| `@budget(t)` | task, verb, sub, state | WCET must be ≤ t (in `mct`, `ms` or `cs`); otherwise it's an error. On a state, it applies to each segment. |
| `@period(t)` | task, job | on a task, makes it periodic (section 8.2). On a job, declares how often it's activated, when the compiler can't work that out. |
| `@deadline(t)` | job, state | each segment must finish within `t` of the job waking, including pre-emption by higher priorities |
| `@load_limit(p)` | program | the total CPU load must be ≤ p |
| `@interrupt(T5RUPT)` | task | run the task from the T5RUPT timer every `@period`, instead of from the Waitlist (section 8.2) |
| `@background(p)` | program | load the program can't see, such as cycle stealing by PIPA and CDU counter increments, and downlink |

### 12.3 The load check

For each program, the compiler adds up:
- WCET / period for each periodic task;
- WCET / period for each job. A job's activation rate is worked out from what wakes it: its own
  cycle through `wait` or `wait_until`, or the rate of the task or job that starts it. Where that
  can't be worked out, such as a job started by a crew verb, the job needs `@period`, or it's an
  error;
- the runtime's interrupt handlers;
- `@background`.

It compares the total with `@load_limit`. For deadlines it runs a standard response-time analysis
over the priorities. The report shows the margin per program.

**Time with interrupts off.** While interrupts are inhibited, nothing else runs: not T5RUPT and
the DAP, not the Waitlist, not RADARUPT or the keyboard. So the longest inhibited stretch anywhere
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
- **restart groups**, one per job (Luminary has 6);
- **core sets and VAC areas**, the jobs that can exist at once (Luminary has 8 core sets and 5 VAC areas; alarms 1202 and 1201),
  including jobs a program change has ended but that haven't yet reached `ENDOFJOB` (section 9.1);
- **Waitlist slots**: periodic tasks, scheduled tasks and `goto` waits that can be pending at
  once (Luminary has 9; alarm 1203), and `DELAYJOB` slots if the runtime uses it (3; alarm 1104).

Running out of any of these at runtime is the 1201/1202 class of alarm. Here it's a compile error.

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
  (landing radar), `$dps` (descent engine), `$rcs` (jets), `$dsky`, `$clock`, `$lm` (switches) and `$program`.
  They wrap counters such as `THRUST`, `CDUX` and `PIPAX`, and the I/O channels. They return
  scaled, typed values, for example `$lr::velocity_z() -> Option<Rate>`, and declare their effect
  class and cost.
- **Radar readings arrive asynchronously.** The landing radar is sampled over RADARUPT: about 95 ms
  for an altitude, and about 500 ms for a velocity (5 samples). `$lr::…` functions return the runtime's last sample, or `None`
  when it's stale. They're repeatable.
- **One writer per output.** Each output has exactly one writer context in each program, as shared
  data does (section 8.3). An output is the throttle, an RCS jet channel, or a discrete. The
  compiler finds every call to an output function, and two contexts commanding the same output is
  a compile error. Otherwise a guidance job and the DAP could fight over the jets. It also keeps
  each output's journal, the last thrust sent or the latched discrete, with a single writer, so
  `set_thrust`'s read of what it last sent can't race another caller. The DSKY isn't one of these
  outputs: `$dsky::show` is a request to pinball, which arbitrates between programs and the crew
  as Luminary's did. The `safe:` sub is the one exception (section 10.2).
- **Outputs and restarts.** Programs command outputs as absolute values, so the commands are
  repeatable, even where the hardware is incremental:
  - The descent engine's throttle is driven through the `THRUST` counter, which takes a change in
    pulses, sent at about 3,200 a second while channel 14 bit 4 (THRUST DRIVE) is set. The
    hardware counts the counter down as it sends, and a new `TS THRUST` replaces whatever hadn't
    been sent yet. So `$dps::set_thrust` journals the commanded total in erasable that is never
    overlaid, and writes the counter as what's still unsent plus the difference from the old total,
    then sets THRUST DRIVE. Repeating it sends nothing more. This differs from Luminary, which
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
  incremental. Today's single-instruction form, `@asm INSTR (operand)`, becomes this block form.
  Until then it takes the effect alone, `@asm(effect: repeatable) INSTR (operand)`, and a run of
  consecutive `@asm` lines counts as one block for the rule in section 6.4.

## 14. Lowering summary

| Construct | AGC / Luminary mechanism |
|---|---|
| `sp`/`dp` arithmetic, element-by-element `vec<sp>` | `AD`, `SU`, `MP`, `DV`, `DAS`, `DCA`, `DXCH`, with the `TS` overflow skip |
| `vec<dp>`/`mat`, `D*D`, `D/D` and the math functions | interpretive: `TC INTPRET`, `VXM`, `MXV`, `DOT`, `UNIT`, `VXSC`, `DMP`, `DDV`, `SQRT`, `SIN`, `STORE`, `EXIT` |
| `state` | one restart phase, for its entry, in the job's group. Restart table entries point at the entry. |
| `goto`, `done`: the save | stage, then `INHINT`, save-pending, copy, `PHASCHNG`, clear, `RELINT` |
| `wait`/`wait_until` | states: a saved deadline, then at the entry a Waitlist wake task and `JOBSLEEP`/`JOBWAKE` (or `DELAYJOB`), then the exit |
| `done` | a save with a `PHASCHNG` to phase 0 inside it, then `ENDOFJOB` |
| `job` / `start` | a journaled group activation, then `NOVAC`/`FINDVAC`; restart table entries |
| `task` / `schedule` | `WAITLIST` / `LONGCALL`, `TASKOVER`; a prologue that checks the task's program is selected |
| a task's stores to shared data | two copies and a selector word, flipped with one `TS` at the end of the task |
| a job's read of multi-word shared data written at interrupt level | `INHINT` … `RELINT`, inserted by the compiler |
| `program` / `$program::change` | a major mode: `V37` dispatch, the PROG display, a journaled start and stop of its jobs; an ending job's group test on resume |
| `noun`, `verb` | pinball noun tables and extended-verb dispatch |
| `alarm` and the error policies | `ALARM`, `BAILOUT`, `POODOO`; on `abort`, the program's `safe:` sub first |
| `goto abort(alarm: c)` | stage `FAILREG` with the code (`ABTSTAGE`), then a save whose routine copies it in and lights PROG (`ABTCOMIT`) and changes to the abort state's phase: the `safe:` sub, then (phase 4) `POODOO` |
| `goto restart(alarm: c)` | `TC BAILOUT` with the code after it |
| A cross-bank call | `BANKCALL`/`POSTJUMP`, chosen by the placement pass |

## 15. Implementation status and order of work

Today the compiler has:
- `state` and `sub` bodies, `let`, `+`, named-argument calls and `return`;
- `$tests::`, single-instruction `@asm`, and the type `WORD`;
- checks for recursion, for unknown, duplicate and missing arguments, for a missing or duplicate
  `main`, and for literal range;
- `sp`, `dp` and `int` with scales, checked arithmetic, `clamp`, and units (section 2.2), except
  conversions between units by a factor other than 1.

States with parameters, `goto`, waits, `done`, the journaled save and restarts
are phase 3's. `prog` and `inc` were removed in phase 0b; modules with `use`
replace them.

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
5. **The runtime from Luminary:** the Executive, Waitlist, restart and alarms. Then `job`, `task`,
   `start`, `shared` with its working copies and untorn reads, and per-context workspace copies.
6. **The interpreter:** lowering `vec`, `mat`, `D*D` and `D/D` onto Luminary's interpreter.
7. **The DSKY:** `program`, `noun`, `verb`, pinball, and flash dialogues (open: 9.4).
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

Checkpoint D runs this in its phase-3 form, `tests/programs/restart/ex16_2.moon`: one implicit
job, no shared data and no DSKY, and a 2 cs tick; its header lists each change. The full form
comes with phases 4 (jobs, shared data) and 7 (nouns, the DSKY).

```moonshot
// Count down on the DSKY once a second, then finish.
//   - The state is its parameters: `remaining`, and `tick_at`, when the next second is due.
//   - The state goes to itself: the arguments are worked out from the old parameters, then the
//     save replaces them.

shared display_value: int = 0;                // written only by job `counter`

noun N91 { r1: display(display_value, fmt: "xxxxx") }

state start_countdown () {
    $dsky::show(verb: 16, noun: N91);         // monitor N91; repeatable
    goto countdown(remaining: 10, tick_at: $clock::now() + 1s);
}

state countdown (remaining: int, tick_at: time) {
    display_value = remaining;                // a working copy, saved with the goto (rule 3)
    if remaining <= 0 {
        done;
    }
    // A fixed cadence: each wake time is the last one plus 1 s, so restarts don't stretch it.
    goto wait_until(time: tick_at) then goto countdown(
        remaining: remaining - 1,
        tick_at: tick_at + 1s,
    );
}

job counter { priority: 10, start: start_countdown(), on_error: abort }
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

What lies between two runs of `settle`: the `goto` into `wait` works out its deadline,
`$clock::now() + 50ms`, which wraps as the mission clock does and so can't fail. The save copies
it into `wait`'s frame, with the values the arm reads, `samples` and `now`, then changes the phase
to `wait`'s entry. The entry waits until the saved deadline (`DCA` it, `TC SLEEPUNT`), then exits
`elapsed`: a save into the arm, which goes to `settle` with `samples + 1` and `now`.

A restart at any point of the wait lands on `wait`'s entry, which waits again until the same saved
deadline: the 50 ms aren't restarted from zero, so `elapsed` is still about 50 ms. A restart after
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

shared nav: NavState = NavState {             // written by servicer
    position: [0.0m, 0.0m, 0.0m],
    velocity: [0.0m/s, 0.0m/s, 0.0m/s],
    at:       0cs,
};

const PIPA_SCALE: sp<B-4, m/s> = ~0.01m/s;   // velocity per LM PIPA pulse

job servicer {
    priority: 20,
    start:    first_interval(),
    on_error: restart,
}

state first_interval () {
    let due = $clock::now() + 2s;
    let last = $pipa::counts();
    goto wait_until(time: due) then goto integrate(last: last, due: due);
}

@deadline(1500ms)
state integrate (last: vec<int>, due: time) {           // runs at `due`, the end of a 2 s interval
    let now    = $pipa::counts();                        // repeatable: the counters as they are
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
- `servicer` uses interpretive math, so it's started with `FINDVAC` and needs a VAC area.
- `nav` is written only by `servicer`, at its saves, so its reads need no `INHINT`. A second
  writer would be an error.
- Load: `servicer`'s WCET every 2 s, a rate taken from its `wait_until` cycle.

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

shared altitude_rate: Option<Rate> = None;    // written by the read_radar task
shared lm_mass: sp<B15, kg> = 15_000.0kg;     // written by a mass-estimation job (not shown)

noun N60 {
    r2: display(altitude_rate, fmt: "xxxx.x", unit: ft/s),   // blank when None
}

// ── Interrupt level ─────────────────────────────────────────────────────────

@period(100ms)
@budget(150mct)
task read_radar() {
    altitude_rate = $lr::velocity_z();        // repeatable: the last RADARUPT sample, None if stale
}

// ── The guidance job ────────────────────────────────────────────────────────

job rod_guidance {
    priority: 22,
    start:    rod_hold(commanded: -1.0m/s, clicks_seen: $lm::rod_clicks()),   // evaluated when it's started
    on_error: restart,
}

@deadline(150ms)
state rod_hold (commanded: Cmd, clicks_seen: int) {
    // Apply the switch clicks since the last cycle. The runtime counts them (8.2).
    let clicks = $lm::rod_clicks();           // repeatable: the running total, +1 or −1 per click
    let new_clicks = wrap(clicks - clicks_seen);   // the total may wrap; the difference is small

    // The sum is dp<B14, m/s>. Saturating into Cmd keeps it inside Cmd's range.
    let cmd = saturate((commanded + CLICK * new_clicks) as Cmd);

    // Two words written at interrupt level: the compiler reads them untorn, together.
    let measured = match altitude_rate {
        Some(v) => v,
        None    => { alarm(ALM_RADAR_DATA_BAD); cmd }   // no data: zero rate error, hold weight
    };

    // a = (cmd − measured) / τ + g;  thrust = mass × a
    let err = saturate(cmd - measured);                         // Rate
    let a   = saturate((err * INV_TAU) as Accel) + LUNAR_G;    // B9 → B4: saturate
    let thr = saturate((lm_mass * a) as Thrust);               // into the throttling range
    $dps::set_thrust(value: thr);             // repeatable: an absolute command (13)

    goto wait(for: 200ms) then goto rod_hold(commanded: cmd, clicks_seen: clicks);
}

// What an abort leaves the engine at (10.2): the author's choice.
sub p66_safe() {
    $dps::set_thrust(value: 4_500.0N);        // illustrative
}

@load_limit(85%)
@background(15%)                              // counter increments and downlink
program P66 "rate of descent" {
    jobs:     [rod_guidance],
    tasks:    [read_radar],
    on_error: restart,
    safe:     p66_safe,
}
```

What the compiler checks in this program:
- **Units.** `CLICK * new_clicks` is m/s, `err * INV_TAU` is m/s², and `mass * a` is N.
- **Ranges.** `cmd` is a `Cmd`, so `commanded` is known to lie in [−10, 1] m/s on every run,
  with no check at the `goto`. `thr` is a `Thrust`, so the throttle command is always inside the
  throttling range. One runtime check remains, and the build report lists it: adding
  `LUNAR_G` to the saturated acceleration.
- **One writer per shared variable.** `altitude_rate` is written only in the interrupt context.
  It's two words (the `Option` and the rate), so the job reads it with interrupts inhibited, and
  the task's store is double-buffered, so a restart can't leave it half written. The
  rate and its validity are one variable, so they can't disagree. When P66 ends and nothing in
  the next program writes it, it becomes `None`.
- **One writer per output.** Only `rod_guidance` commands the throttle; `p66_safe` is the
  exception an abort makes.
- **Time.** `read_radar` must fit its budget, and `rod_hold`'s segment must meet its deadline.
  The program's load adds up to:
  - `read_radar`: 150 MCT every 100 ms;
  - `rod_hold`'s WCET every 200 ms, a rate taken from its `wait(for: 200ms)`;
  - the runtime's interrupt handlers;
  - the 15% background.

  That total is checked against 85%.
- **Capacity.** One restart group, one core set, and Waitlist slots for the task and one `goto`
  wait.

On a restart while the job is sleeping, the wait is re-armed, with `cmd` and `clicks` as the
`goto` captured them for the arm. Clicks that came during the restart are in the next
cycle's total, so none is lost. The throttle holds its last command, because `$dps::set_thrust`
sends only changes (section 13).

### 16.6 Testing restarts

Checkpoint D runs this in its phase-3 form, `tests/programs/restart/ex16_6.moon`: one implicit
job and no shared data, so the count is a value passed through the `goto`; its header lists each
change. The full form comes with phases 4 (jobs, shared data) and 7 (`on_error: restart`).

Test programs gain a header that forces a hardware restart (GOJAM) at a named point, through the
yaAGC debugger, and then checks the final values:

```moonshot
// expect: ASSRTVAL = 10
// restart-at: wait.entry, hit 3, after 200 cycles    # while the job waits the third time
// restart-at: countdown.body,  hit 5    # the fifth goto's arguments worked out, not yet saved
// restart-at: countdown.save,  hit 7, after 5 cycles      # in the middle of a save into countdown

shared ticks_seen: int = 0;                    // written only by job t

state countdown (remaining: int) {
    ticks_seen = ticks_seen + 1;               // a working copy (rule 3); the body reads its own write
    if remaining <= 0 {
        $tests::exit_with(value: ticks_seen - 1);
        done;
    }
    goto wait(for: 10ms) then goto countdown(remaining: remaining - 1);
}

job t { priority: 10, start: countdown(remaining: 10), on_error: restart }
```

The body runs to completion 11 times, for `remaining` from 10 down to 0, so the right answer is 10
whatever the restarts did. Each restart point exercises a different rule:
- In the wait: its deadline is saved, and the wait is re-armed for what's left (section 7).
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
`wait_until`'s entry is `DCA WAITUNTIL.TIME; TC SLEEPUNT`, and its `exit reached` enters the arm,
`countdown.then.reached`, which reads `remaining` and `tick_at` in place, from `countdown`'s
workspace: nothing writes it while the job waits (6.7). The second `goto`, in the arm, is the one
below, in generated assembly: what the compiler makes of tests/programs/restart/ex16_2.moon,
16.2's phase-3 form (which adds 2 cs, not 1 s), with readable labels in place of its generated
ones (a test checks the two match, but for the labels). The job is in restart group 1, the only
one until phase 4. The
`CA`/`TS` pair that copies `display_value` is 16.2's shared data, which ex16_2 doesn't have; the
test leaves those two lines out, by name.

```
                # 1. stage (interruptible; reads countdown's parameters, which the save
                #    routine writes): the arguments, each in its own staging word
ARM.ENTRY       CAE     CDWN.REMAINING         # the arm reads countdown's own words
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

                # 2. save (journaled): SAVE marks the group's save pending, runs the save
                #    routine below, then clears the mark
ARM.CHECK       INHINT                         # the goto's checkpoint (countdown.then.reached.body)
                CAF     ARM.SAVCADR            # CADR ARM.SAVE
                TC      SAVE
                OCT     00001                  # restart group 1
                RELINT

                # 3. enter the new state
                TCF     CDWN.ENTRY

                # the save routine: staging -> the new state's parameters, then the phase
ARM.SAVE        CAE     ARM.ARG.REMAINING
                XCH     CDWN.REMAINING
                EXTEND
                DCA     ARM.ARG.TICKAT
                DXCH    CDWN.TICKAT
                CA      G1.WC.DISPVAL          # shared data's working copy -> display_value
                TS      DISPLAY_VALUE
                TC      PHSCHNGX               # PHASCHNG, leaving interrupts inhibited
                OCT     00071                  # type A: group 1, phase 7 (odd: one restart entry)
                TCF     SWRETURN
```

The restart table entry for (group 1, phase 7) points at `CDWN.ENTRY`. On a restart, before
anything else, the runtime checks the group's save-pending word, which `SAVE` set to `ARM.SAVE`'s
`CADR`. If it's set, the runtime runs the routine again, the copy and the `PHSCHNGX`, then
restarts group 1 at its new phase (rule 4). The routine can run twice, and the second time does
what the first did: it reads only staging words, never a parameter it writes. A restart while
the job sleeps lands on `wait_until`'s entry, whose phase the first `goto`'s save set, and re-arms
the wait from the saved `time`: nothing the arm's save writes (tests/programs/restart/wake_kept.moon).

`remaining - 1` has no check here: in `countdown`'s body range analysis knows `remaining >= 1`
at the `goto`, and the arm reads `remaining` in place, where nothing changes it before the arm
runs, so the analysis starts the arm with what `countdown`'s slot held at its `goto`s. `tick_at +
2cs` keeps its check, since `tick_at` is known only by its type.

Phase numbers are 7 bits and written in octal (4.7 is followed by 4.10). An even phase is a double
restart-table entry, with two restart points, so a state's single entry uses an odd phase.

## 17. Decisions and open questions

### 17.1 Decided

These answer the open questions of the first three drafts. Each is reflected in the sections given.

1. **Self-`goto`** (6.2). Repeating is a `goto` to the same state, which passes what carries
   over as its arguments; `goto S(a: x, ..)` keeps the rest. A loop inside a body can't wait.
   (Before docs/proposals/restart-model.md, a `goto` entered afresh through initialisers, and a
   loop with a `yield` carried on.)
2. **Effects** (6.4). Two classes, `repeatable` and `once`, which answer the one question
   restarts ask: what if this happens twice? A sub declares `once` in its signature and its callers
   write `commit` (docs/proposals/restart-model.md part 2); `@asm` blocks and runtime functions
   declare it too. They feed restart safety. A "safe to
   repeat once" class was considered and dropped: restarts can come in bursts, so it would mean
   nothing. A separate `pure` class was dropped too: the optimiser doesn't move reads, so nothing
   needed it.
3. **The DAP** (8.2). Written by the program, like all flight software: an ordinary task with
   `@interrupt(T5RUPT)`. The runtime owns only the T5RUPT dispatch. Principle 7 draws the line:
   the runtime is the Executive, Waitlist, restarts, alarms, interpreter, pinball and hardware
   access; everything that flies is the program's.
4. **Pinball** (9). Pinball's code is Luminary's, with two small changes. The language declares
   nouns, for display and load, and the compiler writes the tables, because it has to write them
   anyway and declaring them lets it check them. Extended verbs and loads run in pinball's job,
   with transactional writes.
5. **Error policy** (10.2). `on_error` is required on every job and program, because no default
   would be obvious.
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
13. **Program changes** (9.1). Jobs listed in both programs keep running; the others end at their
    next priority check or wait.
14. **A state is its parameters** (6.1). The `[values]` header and `yield` went, in part 1 of
    docs/proposals/restart-model.md (Ryan approved it on 27 Dec): a state has one restart point,
    its entry, and waits only in a `goto`. That replaced the earlier decision to keep explicit
    `[values]`.
15. **The safety review's fixes.** A review for safety found gaps where two contexts meet, or
    where something ends. Each is closed by a rule or a check, with no new syntax except `safe:`:
    - one writer per hardware output, per program, like shared data (13), and one writer per
      shared variable per program rather than for the whole build (8.3);
    - an ending job tests its group first thing on resuming, so it never runs on memory the new
      program reuses (9.1);
    - a task's stores are all or nothing, through two copies and a selector (8.2);
    - a shared `Option` whose writer a program change stops becomes `None` (8.3);
    - an abort runs the program's `safe:` sub, which sets the outputs it leaves behind (10.2);
    - time with interrupts inhibited counts as blocking in the timing analysis (12.3);
    - the compiler checks what it can of an `@asm` block, and the report lists what it trusts
      (13, 12.5);
    - interpretive expressions must fit the push-down list (3.4).

The same passes also removed what the compiler can work out, or what another feature already
covers:
- `checkpoint` became the bare `yield;`, which went with `yield` (17.1, 14).
- `atomic` went: the compiler makes exposed reads untorn by itself (8.3).
- `shared protected` and plain `shared` became one `shared`.
- `flag` became a stored `bool`.
- Event flags, `signal` and waiting until a condition went: a job polls, or a task `start`s a job.
- `start … with` went: `start:` arguments are evaluated at the `start`.
- `@rate` and event-scheduled tasks went: the runtime counts events.
- The six saturating and wrapping intrinsics became `saturate(e)` and `wrap(e)`.
- The `group:` field went: the compiler assigns restart groups.
- The `unsafe` keyword went: `@asm` is the one unchecked construct, and says so by being `@asm`.
- `pure` and `idempotent` became `repeatable`.
- The "accepts the risk" escape from the capacity check went.

### 17.2 Decided after checking Luminary (Ryan, 26 Dec)

1. **The throttle command keeps the journal** (section 13): `$dps::set_thrust` sends the
   difference from the last command, so it doesn't depend on the accelerometer data. Luminary
   instead sends commanded minus *measured* thrust each pass, which also corrects for the
   engine's lag. A program that wants that can compute it itself.
2. **Landing radar in tests** gets a fifth yaAGC patch (architecture.md 11.4), by phase 9.

Nothing is open now but 17.3.

The Luminary facts the design relied on were checked against the source; the answers, with file
and line, are in [luminary-notes.md](luminary-notes.md).

### 17.3 Open

1. **Calls deferred to the next save** (6.4, 8.2). `$waitlist::schedule` from a job takes effect
   only when the job saves, so a restart before the save drops it and one after doesn't repeat
   it: it's safe anywhere a `repeatable` call is, without being one. An earlier runtime interface
   draft gave it a third effect, `committed` (`commit` is now the call-site keyword for `once`). The compiler models only the two classes of 6.4, so
   whether this is an effect or a property of the call is left to phase 4, which brings
   `$waitlist::schedule` in.

## 18. Appendix: runtime modules used in this document

These signatures are illustrative. The real set comes from the runtime work. A `once` one is
declared with `once` in its signature, `extern fn $imu::torque(pulses: vec<int>) once`, and called
with `commit` (6.4).

| Function | Effect | Notes |
|---|---|---|
| `$clock::now() -> time` | repeatable | TIME2/TIME1 |
| `$dsky::show(verb: int, noun: Noun)` | repeatable | select a display or monitor verb and noun |
| `$dsky::refresh()` | repeatable | update the current display |
| `$dsky::flash(verb: int, noun: Noun) -> Key` | (open: 9.4) | flash and wait |
| `$pipa::counts() -> vec<int>` | repeatable | the PIPA counters, unzeroed |
| `$lr::velocity_z() -> Option<Rate>` | repeatable | the last landing radar sample, or `None` if stale |
| `$lm::rod_clicks() -> int` | repeatable | the running total of ROD switch clicks, +1 or −1 each; wraps |
| `$dps::set_thrust(value: Thrust)` | repeatable | the throttle command, absolute. The runtime journals it and sends the change (section 13). |
| `$imu::torque(pulses: vec<int>)` | once | gyro torquing pulses: incremental, so repeating them torques twice |
| `$imu::attitude() -> vec<sp<B0, rev>>` | repeatable | the CDU angles |
| `$rcs::fire(jets: Jets)` | repeatable | set the RCS jet channels: an absolute command |
| `$waitlist::schedule(task: Task, after: time)` | (saved: 17.3) | from a job, made at its next save (section 8.2) |
| `$program::change(to: P)` | (ends the state) | section 9.1 |
| `alarm(code)` | repeatable | an intrinsic (section 10), listed for its effect |
| `$runtime::sleep_until(t: time)` | (internal) | the wait at the entry of `wait` and `wait_until` (section 7) |
| `$tests::exit_with(value: int)`, `$tests::set(slot: int, value: int)` | repeatable | test harness: `set` stores into a numbered result slot |
| `goto $tests::pass`, `goto $tests::fail(code: n)` | (ends the state) | test harness: the test passed, or failed with the code (section 6.6) |
