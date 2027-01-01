# Moonshot architecture

This is the architecture of the whole toolchain: everything [semantics.md](semantics.md)
designs. It also says how the architecture grows, phase by phase, through
[implementation-plan.md](implementation-plan.md). The semantics doc says *what* the language
means. This doc says *how the toolchain is built* to deliver it. Phases 0 to 9 of the plan are
built; where the code differs from the shapes sketched here, [ir.md](ir.md) says so.

Contents:
1. [Goals and constraints](#1-goals-and-constraints)
2. [The systems](#2-the-systems)
3. [Repository and crate layout](#3-repository-and-crate-layout)
4. [The compiler pipeline](#4-the-compiler-pipeline)
5. [Major data structures](#5-major-data-structures)
6. [The analyses](#6-the-analyses)
7. [The backend](#7-the-backend)
8. [The runtime and its interface](#8-the-runtime-and-its-interface)
9. [Diagnostics and reports](#9-diagnostics-and-reports)
10. [Correctness](#10-correctness)
11. [Testing](#11-testing)
12. [Fast, simple, maintainable](#12-fast-simple-maintainable)
13. [How the architecture grows, phase by phase](#13-how-the-architecture-grows-phase-by-phase)
14. [Decisions to make, and when](#14-decisions-to-make-and-when)

---

## 1. Goals and constraints

**What the toolchain must do:**
- compile a Moonshot program, together with a runtime adapted from Luminary, into one AGC rope;
- prove what the language promises: units and scales, checked arithmetic, restart safety, one
  writer, untorn reads, timing, load and capacity. It reports what it couldn't prove;
- run programs on yaAGC, under test, including forced restarts and crew input;
- explain itself: errors a programmer can act on, and a build report they can trust.

**Constraints that shape everything:**
- **Programs are small.** The whole rope is 36 K words of fixed memory and 2 K of erasable.
  Whole-program compilation is cheap, so there's no need for incremental compilation, separate
  compilation or a linker. Every analysis can see the whole program.
- **The target is one machine.** There's no portability layer and no target abstraction. The AGC
  is the IR's last layer, not a plugin behind a trait.
- **yaYUL and yaAGC are the ground truth** for assembly and execution. They're pinned, built from
  source, and never reimplemented without a reason and a cross-check (section 14).
- **No new dependencies from crates.io.** The build sandbox here can't reach it. Today's
  dependencies are `anyhow`, `lalrpop` and `lalrpop-util`, plus `indoc` for tests. The small
  things we'd otherwise pull in, a diagnostic renderer and a JSON writer, we write.
- **One person directs it, and many agents build it.** The architecture has to be easy to pick up
  cold: obvious places for things, narrow interfaces, and tests that say what broke.

---

## 2. The systems

```
                ┌────────────────────────────────────────────────────────────┐
                │                    moonshot (the CLI)                      │
                │      build · run · test · report · dump · explain          │
                └───────┬───────────────────────────┬────────────────────────┘
                        │                           │
          ┌─────────────▼─────────────┐   ┌─────────▼──────────────────────┐
          │        the compiler        │   │         the harness            │
          │ syntax → HIR → MIR → LIR   │   │ test plans, oracles, sweeps,   │
          │ analyses · layout · emit   │   │ keys, cycle measurement        │
          └──┬──────────┬──────────┬───┘   └──────┬───────────────┬─────────┘
             │          │          │              │               │
   ┌─────────▼──┐ ┌─────▼──────┐ ┌─▼───────────┐ ┌▼────────────┐ ┌▼────────────────┐
   │ the AGC    │ │ the runtime│ │ the reports │ │ yaYUL/yaAGC │ │ the reference   │
   │ model: ISA,│ │ Luminary   │ │ build, mem, │ │ (pinned,    │ │ model (shared   │
   │ costs,     │ │ source +   │ │ timing,     │ │  external)  │ │  with the AGC   │
   │ arithmetic │ │ interface  │ │ trusted     │ │             │ │  model)         │
   └────────────┘ └────────────┘ └─────────────┘ └─────────────┘ └─────────────────┘
```

| System | What it owns | Doesn't own |
|---|---|---|
| **The compiler** | turning source into a rope, and every static check | running anything |
| **The AGC model** | facts about the machine: instructions, operands, cycle costs, registers each one reads and writes, ones'-complement arithmetic, the interpreter's operations and costs | anything about Moonshot |
| **The runtime** | the Luminary-derived AGC source, and the interface that tells the compiler what each runtime routine is: type, effect, cost, allowed contexts | compiling |
| **The harness** | running tests: planning them from headers, driving yaAGC, forcing restarts, feeding keys, measuring cycles, checking results | knowing how the compiler works inside |
| **The reports** | the build report's data model and its text and JSON forms | computing the facts: analyses do that |
| **The CLI** | the commands, and wiring the rest together | logic of its own |
| **External tools** | yaYUL (assembler) and yaAGC (simulator), pinned and built by `scripts/install-agc-tools.sh` | |

**The AGC model is the one place the machine is described.** The backend uses it to emit and
count instructions. The `@asm` checker uses it to see what a block writes. WCET uses its costs.
The constant folder and the test oracle both use its arithmetic. One table, so they can't
disagree.

---

## 3. Repository and crate layout

One Cargo workspace with a handful of crates. Each one exists because it's a real boundary,
either of dependencies or of build time. The LALRPOP build is the slow part, so it gets its own
crate.

```
moonshot/
├── Cargo.toml                 workspace
├── crates/
│   ├── agc/                   the AGC model: isa.rs (instructions and costs), arith/, interp.rs, word.rs
│   ├── syntax/                lexer, LALRPOP grammar, AST, spans, source map, diagnostics
│   ├── compiler/              HIR, types, MIR, analyses, LIR, layout, emit, reports; stdlib/
│   ├── harness/               test plans, yaAGC driver, sweeps, DSKY, downlist, world model
│   └── moonshot/              the CLI binary; thin. Its tests run the programs and examples
├── runtime/
│   ├── luminary/              extracted Luminary source, as close to the original as possible
│   ├── pinball/               Luminary's pinball (the DSKY), cut down, run in the DSKY job
│   ├── adapted/               our changes to Luminary's code, one file per adaptation
│   ├── sched/                 the scheduler: jobs, tasks, saves, restarts, select
│   ├── interface.moon         what the compiler knows about each runtime routine
│   └── erasable.agc           the runtime's erasable map
├── tests/
│   ├── programs/              run tests and error tests (.moon with .stderr snapshots); restart/
│   ├── runtime/               assembly-only tests of the runtime and the scheduler
│   └── generated/             saved failing cases from the differential test
├── examples/                  one tested program per feature
├── docs/                      semantics, architecture, IR, runtime, testing, plan, proposals
└── scripts/                   AGC tool installation, the Virtual AGC pin and yaAGC patches
```

| Crate | Depends on |
|---|---|
| `agc` | nothing |
| `syntax` | nothing (`lalrpop-util`) |
| `compiler` | `agc`, `syntax` |
| `harness` | `agc` (to decode words); not the compiler: its tests adapt the compiler's output |
| `moonshot` (CLI) | all of them |

The harness doesn't reach into compiler internals. It sees a rope, a listing, a symbol table and
the report, exactly as a user would. That keeps tests honest, and lets the compiler change
inside without touching them.

---

## 4. The compiler pipeline

```
 files ──► SourceMap
             │ lex                      (syntax)
             ▼
           tokens ──► parse ──► AST     (syntax: spans on every node)
                                 │ resolve + elaborate
                                 ▼
                          HIR + ProgramModel   (names, types, units, scales, ranges; jobs,
                                 │               states, tasks, programs, shared, outputs)
                                 │ typecheck · const-eval
                                 ▼
                                MIR      one CFG per body: state, sub, task, verb
                                 │ analyses ─► Facts (ranges, effects, contexts, writers, liveness)
                                 │ check elimination · phase splitting
                                 ▼
                                LIR      AGC instructions, per body, per context instance
                                 │ WCET · inhibited stretches · @asm checks
                                 ▼
                              Layout     erasable allocation and overlay, bank placement,
                                 │       job, task and resume tables, noun tables
                                 ▼
                               emit ──► program.agc + runtime ──► yaYUL ──► rope + listing
                                                                              │
                                                              Report ◄────────┘ (addresses)
```

**Rules for the pipeline:**
- **Passes are functions.** Each takes its input by reference, returns a new value or facts, and
  pushes diagnostics into a sink. No pass mutates an earlier layer. There's no global state.
- **Each layer is checked on the way out.** A verifier runs after every pass that builds or
  rewrites a layer, in debug builds and in tests: well-formed CFGs, every slot typed, every
  checkpoint where the rules want one. A broken invariant is a compiler bug, and it's caught at
  the pass that broke it.
- **Errors stop at phase boundaries, not at the first one.** Parse errors stop before resolution.
  Type errors stop before MIR. Analysis errors stop before the backend. Within a phase, collect
  everything.
- **The order is fixed and written in one function**, `compile()`, which reads top to bottom
  like the diagram. There's no pass manager and no plugin registry.
- **Every layer can be dumped.** `moonshot dump --hir/--mir/--lir/--layout` prints a stable text
  form. It's the main debugging tool and the format of the few snapshot tests.

**Why three IRs.** Each one exists for a kind of reasoning the others make awkward:
- **HIR** is the source with meaning attached. Types and units are checked against what the
  programmer wrote, so errors point at the code they wrote.
- **MIR** is where the language's semantics are explicit: checks, saves, checkpoints, effects
  and contexts are all visible as operations and terminators, so the analyses are graph
  problems.
- **LIR** is where cost and placement are explicit: real instructions with real cycle counts.

Fewer layers would push AGC details into the analyses, or language rules into codegen. More
layers would be ceremony.

---

## 5. Major data structures

These are sketches. The shapes and ownership matter; the exact fields will move.

### 5.1 Conventions

- **Arenas and typed indices**, not `Rc` graphs. `IndexVec<StateId, State>`, `IndexVec<SlotId,
  Slot>`. Ids are `u32` newtypes. Cross-references are ids, so the structures are plain data:
  easy to dump, to compare and to test.
- **Interned names**: one `Symbol(u32)` per distinct identifier, in an interner owned by the
  compilation.
- **Spans everywhere**: `Span { file: FileId, lo: u32, hi: u32 }`. Every HIR node and every MIR
  statement carries one, so any later error can point at source.
- **Owned by a `Compilation`**, which holds the source map, the interner, the diagnostics sink,
  and each layer once it's built. Layers are immutable once built.

### 5.2 Source and diagnostics (`syntax`)

```rust
struct SourceMap { files: IndexVec<FileId, SourceFile> }      // text + line starts
struct Span { file: FileId, lo: u32, hi: u32 }

struct Diagnostic {
    code: Code,                     // an enum; as_str() is E0301 …, stable, documented in diagnostics.md
    severity: Severity,             // Error | Warning | Note
    message: String,
    primary: Label,                 // the span and what's wrong there
    secondary: Vec<Label>,          // "the other writer is here"
    notes: Vec<String>,             // why the rule exists, in one line
    help: Option<String>,           // what to do
}
struct Label { span: Span, text: Option<String> }

struct Diagnostics { … }            // the sink every pass reports into
struct ErrorReported(());           // what Diagnostics::emit returns: proof an error was reported
```

A node that stands in for a mistake, such as `ExprKind::Error(ErrorReported)`, holds the token, so
it can't exist unless its error was reported.

### 5.3 Types (`compiler::types`)

The type system is small, so types are a single enum, interned into a table so they can be
compared by id.

```rust
enum Ty {
    Unit,                                   // no value: a sub with no return type
    Error,                                  // failed to resolve, already reported; agrees with all
    Int,                                    // one word, scale B14, no unit
    Bool,
    Fixed { words: Words, scale: i8, unit: Unit, range: Option<Range> },   // sp/dp, ranged or not
    Vec { elem: TyId, len: u8 },            // vec<sp>/vec<dp>: three components
    Mat { elem: TyId },
    Record(RecordId),
    Option(TyId),
    Time,                                   // dp<B28, cs>, with its own rules
    Task, Noun, Key,                        // the built-in handles
}
enum Words { Single, Double }

struct Unit([i8; 11])                              // a power of each named unit (below)
struct Range { lo: Fixed128, hi: Fixed128 }        // exact rationals in the type's scale
```

A unit is one `Copy` vector: the power of each named unit, `m ft nmi cs ms s mct kg rev rad deg`
(semantics 2.2), `N` and `Hz` being written for `kg*m/s2` and `1/s`. `Mul` and `Div` add and
subtract powers, and equality is the check `+`, `-` and comparisons make, so `m` and `ft` differ
though both are lengths. `Unit::dims` gives the dimension (powers of length, time and mass, angles
counting for none) and `Unit::factor_to` the exact factor between two units of one dimension,
`num / den × π^k` with π kept symbolic. Printing follows the vector's order, so it's canonical:
`m*kg/s2`. This departs from the sketch's `{ dims, named }`: a value in `ft/s` has two names, and
one vector of named powers holds that with nothing to keep in step. *Today* the numeric types are
`Ty::Num(Num { repr: arith::Ty, unit: Unit })` rather than `Fixed { words, scale, … }`, and `int`
is a `Num` at scale B14. Units are checked in `typeck` and erased from MIR on: the MIR verifier
compares types without them, and `mir_build` turns a conversion that only changes the unit into
its operand, so they generate no code (`crates/moonshot/tests/units.rs` checks the words).

Scales and ranges use exact arithmetic (`Fixed128`, an `i128` with a binary point), never
floats. A `0.6667Hz` literal is converted once, and is an error unless its type holds it
exactly or it's written `~0.6667Hz` (semantics 2.3). *Today* a `Num` has `range:
Option<Range>`, and a `Range` is its two ends as whole numbers of the representation's unit (an
`i32`, 2^-k for `sp<Bk>`): every value a type can hold is one of those, so they are exact
without `Fixed128`. A range the representation
already has is `None`, so `int in -16383..16383` is `int`. MIR slots keep their ranges for range
analysis, but its verifier compares types without them, as without units.

### 5.4 The program model (`compiler::model`)

The whole-program structure, built during elaboration. Analyses that need the whole program,
such as writers per program, contexts and load, work on this.

```rust
struct ProgramModel {
    programs: IndexVec<ProgramId, Program>,   // jobs, tasks, on_error, safe, load_limit, background
    jobs:     IndexVec<JobId, Job>,           // priority, start state, on_error, group (assigned)
    states:   IndexVec<StateId, State>,       // params, values, body: BodyId, job: JobId
    tasks:    IndexVec<TaskId, Task>,         // period, budget, interrupt, body
    subs:     IndexVec<SubId, Sub>,
    verbs:    IndexVec<VerbId, Verb>,
    nouns:    IndexVec<NounId, Noun>,
    shared:   IndexVec<SharedId, Shared>,     // type, initialiser
    outputs:  IndexVec<OutputId, Output>,     // from the runtime interface: throttle, jets, discretes
    runtime:  IndexVec<RtFnId, RuntimeFn>,    // signature, effect, cost, contexts, interp use
}
```

### 5.5 MIR (`compiler::mir`)

One `Body` per state, sub, task and verb. A CFG of basic blocks over typed
slots. Small and explicit: everything the semantics doc says happens is an operation here.

```rust
struct Body { kind: BodyKind, slots: IndexVec<SlotId, SlotDecl>, blocks: IndexVec<BlockId, Block> }
struct SlotDecl { ty: TyId, kind: SlotKind, span: Span }   // Local | Param | Shared(SharedId) | Temp
struct Block { stmts: Vec<Stmt>, term: Terminator }

enum Stmt {
    Assign { dst: SlotId, rv: Rvalue, span: Span },
    Check  { kind: CheckKind, on: SlotId, span: Span },       // overflow, div, narrowing, check()
    Call   { dst: Option<SlotId>, callee: Callee, args: Vec<Operand>, span: Span },
    Output { out: OutputId, args: Vec<Operand>, span: Span }, // via the runtime interface
    Start  { job: JobId, args: Vec<Operand>, span: Span },    // journaled with the next save
    Schedule { task: TaskId, after: Operand, span: Span },
    Asm    { block: AsmId, span: Span },
}
enum Rvalue {
    Use(Operand),
    Binary { op: BinOp, mode: ArithMode, l: Operand, r: Operand },  // mode: Checked|Saturate|Wrap
    Unary  { op: UnOp, x: Operand },
    Convert { x: Operand, to: TyId, mode: ArithMode },
    Intrinsic { f: Intrinsic, args: Vec<Operand> },       // dot, cross, sqrt …: marked interpretive
    Field { x: Operand, field: u8 }, Record { fields: Vec<Operand> }, Some(Operand), None,
}
enum Terminator {
    Goto(BlockId),
    Branch { cond: Operand, then: BlockId, else_: BlockId },
    Match  { on: Operand, arms: Vec<(Pattern, BlockId)> },
    GotoState { state: StateId, args: Vec<Operand> },  // stage, save, enter
    Done,
    ProgramChange { to: ProgramId },
    Return(Option<Operand>),                               // subs only
    Unreachable,
}
```

**Checks are statements, not hidden in operators.** Range analysis removes them, the report counts
them, and the verification mode (section 10) turns removed ones into traps. **Checkpoints are
terminators.** That makes "nothing may fail between a committed action and a checkpoint" and "every path ends
in `goto`, `done` or a program change" simple properties of the CFG.

*As built (phase 1):* overflow, division and narrowing checks aren't separate `Check` statements.
Each is the mode of the operation that can fail (`ArithMode` on `+` and `-`, a `Guard` on a
division or a narrowing conversion), because the failure is only visible inside the operation:
the `TS` skip after a sum, the compare before `DV`. A statement after it would need hidden state.
Range analysis removes one with a fact keyed on the operation (section 5.6), and the report counts
the operations still `Checked`. Checks that aren't one operation (`while` bounds, `check()`) stay statements.
[ir.md](ir.md) has the details and the deferrals row.

*As built:* a state is its parameters, which a restart keeps, and a wait is a state of its own
(`wait`, `wait_until`; docs/proposals/state-exits.md, 8), so a state's only restart point is
its entry and nothing is live across a checkpoint (docs/proposals/restart-model.md).

*As built (phase 4):* there's no `ProgramModel` yet: MIR has `jobs` (name, priority, `on_error`,
start state) and `main`, `MAIN`. `Start` is `Stmt::Request { request: Start | Stop, job }`, which
takes a job handle (`Const::Job` or a slot) and no arguments, and the next save applies. `shared`
is a module-level `var`, not a slot kind: `Mir.globals` holds each with its first value,
`Stmt::StoreGlobal` writes one and `Rvalue::Global` reads one. [ir.md](ir.md) has the details.

### 5.6 Facts (`compiler::analysis`)

Analyses return facts, keyed by ids, and never rewrite MIR themselves. The passes after them
read the facts.

```rust
struct Facts {
    ranges:   HashMap<(BodyId, SlotId, Point), Range>,   // or per-block summaries
    effects:  IndexVec<SubId, Effect>,                   // Repeatable | Once
    contexts: IndexVec<SubId, ContextSet>,               // which contexts reach each sub
    writers:  HashMap<(ProgramId, Writable), Context>,   // Writable = Shared(id) | Output(id)
    exposed_reads: HashSet<(BodyId, Point)>,             // reads that need INHINT
    checks:   Vec<CheckRecord>,                          // every check, kept or removed, and why
}
enum Context { Job(JobId), Interrupt, Pinball, RestartPath }
```

*As built (phase 1):* `analysis::ranges::Facts` is the ranges part, and holds less than the
sketch: no per-slot `Range`s, only what lowering and the report read. Those are the checks
proven unnecessary, keyed by `(BodyId, Point, Check)` where a `Point` is a block and a statement
index; the blocks no path reaches; the branches that always go one way; and a `CheckRecord` for
every check, with its outcome and the values that decided it. ir.md has the details.

*As built (phase 4):* the contexts are roots, and there's no interrupt context yet.
`analysis::roots::Roots` is `MAIN` and each job a root's code names, each with its row, the bodies
it reaches, the jobs it names, the kinds of request it makes and the `var`s it stores to;
`Roots::check_writers` holds each `var` to one writer in each program, all jobs or all tasks (E0905). `analysis::yields::Yields` is
where each root yields (state entries and loop heads) and the loops it mustn't (W0008). `lower`
takes all three as `lower::Analyses { facts, roots, yields }`.

### 5.7 LIR (`compiler::lir`)

AGC code per **body instance**: one instance per (body, context), because subs get one workspace
copy per context; a yield-free sub whose code is the same in every job that calls it has one
instance for all of them (`Context::Shared`).

```rust
struct LirBody { instance: InstanceId, items: Vec<Item> }
enum Item {
    Label(LabelId),
    Insn { op: agc::Op, operand: Operand, span: Span },   // basic instruction; cost from agc::cost
    Interp(Vec<agc::InterpOp>),                            // a packed interpretive region
    Data(Word),                                            // constants in fixed memory
    InhibitBegin, InhibitEnd,                              // markers: INHINT/RELINT, for the stretch analysis
    CheckpointMark(PhaseId),                               // for listings, restart-at points, the report
}
enum Operand { None, Slot(SlotRef), Label(LabelId), Const(ConstId), Channel(u16), Register(Reg) }
```

LIR is still symbolic: slots, not addresses; labels, not banks. Layout makes it concrete.

*As built (phase 4):* an instance is a (root, body) pair: each root gets its own copy of every
body it reaches, and `LirBody.row` says whose it is. There's no interrupt context yet, so no
`InhibitBegin`/`InhibitEnd`, `Interp` or `CheckpointMark`. ir.md has the rest.

### 5.8 Layout (`compiler::layout`)

```rust
struct Layout {
    erasable: IndexVec<SlotRef, ErasableAddr>,     // after overlay: many slots, one address
    regions:  Vec<Region>,                         // class, lifetime, members, size; for the report
    placement: IndexVec<InstanceId, Bank>,         // code banks
    restart_tables: Vec<RestartEntry>,             // (group, phase) → entry label
    noun_tables: Vec<NounEntry>,
}
```

The overlay is computed from an **interference graph** of lifetime classes. Two job values
interfere if the same job's states hold both at once, or if their jobs can be live together in
one program. Sub workspaces interfere along the call graph, within one context. Erasable is
then assigned greedily, largest first. That's simple and predictable, and the report shows the
result.

*As built (steps 4m-2, 4m-3):* the overlay allocator, `layout::overlay`, gives each workspace part
(a MIR slot, a sub's return address and value, scratch) its offset in `FRAMES`, in one greedy pass
over every context. Within a context, two parts interfere when they're of one body, when their
bodies are on one call chain, when one body's code names the other's part (a save writing the
target's parameters reads the old state's words), or when one is a capture (a slot an arm reads in
place, or a pending return handed on), which interferes with everything in its context. Within
one body, a local or temporary's span (its first use to its last, widened over each loop it meets)
holds all its values, so two whose spans don't meet share words (rule 1b); a parameter, a slot a
save routine or another body names, and a capture get no span. A state restarts at its entry or
reruns a pending save routine, so that holds for states and tasks as for subs.
Across contexts, a task's part interferes with every job's (rule 4); two jobs' parts interfere if
the jobs can run together (rule 5: unless both are in programs and no program lists both; a
capture, which the verifier sees live at its job's start through a shared exit state's other arms,
shares with no other job), and then not if both are yield-free subs' (rule 3). The report's
erasable line gives the words before overlay, each root its states' and subs' words before and after, and each program the words its
jobs take and how many of them it shares with jobs other programs list. `Options::mutation`, only in
the compiler's tests and under its `mutation` feature (which the moonshot crate's tests turn on), lays the overlay out wrong in one way, and then the verifier's refusal is collected
(`Compilation::overlay_errors`) instead of failing the build.

*As built (phase 4b):* placement is a pass of its own, `compiler::banks`, between lowering and
layout. Its units are `PROGINIT`, each body instance and each job's resume table, each whole in
one bank with the constants, save routine CADRs and far targets it uses (a pool of each per bank).
It takes them context by context, a job's states, then its resume table, then its subs depth
first, and fills banks 05 to 37, then 04 and 01, each unit in the open bank or the next. A unit is
sized with its jumps near, except those a far set names; a placement that makes a jump far that
the set didn't name adds it, and places again, until none does (the set only grows, so that
ends, and a jump sized far that ends up near only leaves words over). Then `Placement::apply` turns each jump to another bank into a far transfer,
`EXTEND; DCA FARSnn +k; DXCH FBANK` (no `BANKCALL`/`POSTJUMP`: `DXCH FBANK` sets the bank and
jumps in one instruction, 3 words and 4 MCT), and gives a sub any caller reaches from another bank
a 2-word return (`DXCH` in, `DXCH FBANK` out). The job table holds each resume table's `CADR`,
and the scheduler's `RESUMEAT` reads a point from any bank. yaYUL refuses a CADR of fixed-fixed,
so what all banks reach, `EXIT`, `AGREE` and `LIMIT`, is in bank 02 and reached with `TC`/`TCF`.
A program that doesn't fit is E0819, with the first part left over and the ten largest.
`Options::spread_banks` (`--spread-banks`) puts each unit in the next bank in turn, so nearly
every jump is far: the program tests run each program that way as well, with its `restart-at:`
runs and, for a restart program, the GOJAM sweep, and check every bank's count against yaYUL's
usage table. `@asm` can't name `FBANK` (E0303): only the compiler's far transfers write it.

### 5.9 The report (`compiler::report`)

```rust
struct Report {
    checks:   Vec<CheckLine>,        // remaining runtime checks with spans
    memory:   MemoryReport,          // fixed per bank, erasable per class, overlay savings
    timing:   TimingReport,          // WCET per task, segment, verb; load per program; latency
    capacity: CapacityReport,        // groups, core sets, VAC areas, Waitlist slots: used / available
    trusted:  Vec<TrustedItem>,      // runtime declarations, @asm blocks, budgets
}
```

The report is data first. Text and JSON are two renderings of the same struct, and tests read
the JSON.

*As built (phase 1):* `Report` has `checks` and `removed` (how many checks range analysis took
out); memory, timing, capacity and trusted items arrive with the analyses that compute them, as
fields beside these. A `CheckLine` is one check that stays: where it is (file, line, column), the
body it is in, the operation's source text, its kind and guard (alarm or saturate), whether it
fails every time, and why it stayed: the values it may see against the range that holds, a
divisor that may be zero, or a user check or narrowing that is simply reached. A check lowered to
several guards (both ends of a narrowing) is one line. `Compilation::report()` builds it when the
program has no errors, and tests read the struct, with one snapshot per rendering
(`crates/compiler/tests/report.rs`). `moonshot report [--json]` prints it, and `moonshot build` prints
`Report::summary` on stderr: the counts by kind, and each check that fails every time.

Beside those, `returns` lists each state with exits; `erasable` is the program's unswitched
erasable by part (test words, the jobs' and tasks' scheduler words, workspaces, `var`s and
working copies), and `by_root` each job's share of it and the tasks' together; `fixed` is the
program's fixed memory, the words of each bank its code takes and the tables' in bank 03;
`quiet_loops` lists the loops that don't yield (W0008), by job.

*As built (8b):* `trusted` is the trusted list of semantics 12.5, in a section of its own: the
Luminary files runtime.agc includes, copied or adapted; each runtime routine the program calls,
in interface.moon's order, with its declared effect (`once` after the parameters, else
repeatable) and its cost, and the dispatch formula; each `@asm` block (consecutive `@asm` lines
are one) with its instructions and declared effect; and how many `TS` skips range analysis
pruned. Tests read the JSON with `compiler::report::json`, a small reader that keeps a
fractional number as its text, since the report writes values exactly; a snapshot of each
rendering stays in `crates/compiler/tests/report.rs`, and each example's report must read back.

---

## 6. The analyses

All run on MIR plus the program model, in a fixed order. Each states what it assumes and what it
produces.

| # | Analysis | Input | Produces | Rules it enforces (semantics §) |
|---|---|---|---|---|
| 1 | **Call graph** | MIR | edges, SCCs | no recursion (4) |
| 2 | **Contexts** | call graph, model | `ContextSet` per sub; body instances | task/verb restrictions (8.2, 9.3), workspace copies (8.4) |
| 3 | **Effects** | MIR, ranges, declared effects | — | nothing fails between a committed action and its checkpoint (E0412); no `commit` in tasks (6.4) |
| 4 | **Writers** | contexts, model | writer per program per shared/output | one writer (8.3, 13); pinball-owned loads |
| 5 | **Ranges** | MIR, types | interval per slot per point | check elimination, always-failing warnings (3.2) |
| 6 | *(none: a state has no restart point but its entry, so nothing is live across one)* | | | |
| 7 | **Exposed reads** | writers, contexts | reads needing INHINT, task data published by end saves | untorn reads (8.3), task stores (8.2) |
| 8 | **Path endings** | MIR | — | every path ends (6.2); once placement |
| 9 | **WCET** (on LIR) | LIR, agc costs, runtime costs | WCET per instance and segment | budgets, deadlines (12) |
| 10 | **Inhibited stretches** (on LIR) | LIR | longest stretch | blocking in response time (12.3) |
| 11 | **Load and response time** | WCET, periods, model | per-program load, latencies | load limit, deadlines (12.3) |
| 12 | **Capacity** | model, layout | counts vs runtime tables | 12.4 |

**Keep each analysis simple enough to explain in its error message.** Ranges are intervals with
path conditions, nothing relational. WCET is the longest path over a DAG, with loops multiplied by
their bounds; no cache, and no pipeline to model on the AGC. Response time is the textbook
fixed-priority recurrence. If a programmer can't predict an analysis, they can't fix what it
reports.

*As built (phase 4):* Contexts is `analysis::roots`, roots only (no interrupt context), which
gives each root its own instances. Writers is `Roots::check_writers`: one writer per module-level
`var` (E0905), with no programs or outputs yet. `analysis::roots::check_requests` holds each
state to no conflicting requests before a save (E0904). Effects' once rule reaches across roots
through `analysis::yields`, which leaves out the yields that would let a restarting root's action
run twice (W0008).

*As built (phase 5a):* WCET and inhibited stretches are one analysis, `analysis::wcet`, on LIR.
It bounds each segment of a job's code between yields (a state's copy in its job, arrived at,
dispatched into or woken from a sleep), each task's run, each sub on its own and each inhibited
stretch, with every loop charged its `LoopBound` once its shape proves the bound. A program it
can't bound is a compiler bug, not a diagnostic: lowering makes every loop it bounds.

---

## 7. The backend

**MIR → LIR lowering** is a set of templates, one per MIR operation and type, written in terms
of the AGC model:
- A, L and Q are the only registers. There's no register allocator: every MIR slot lives in
  erasable, and an expression is evaluated through A (and L for doubles) with temporaries in the
  body's workspace. That's how Luminary's hand code works, and it keeps lowering predictable.
- A check lowers to its skip-and-alarm pattern (`TS` overflow skip, the magnitude compare before
  `DV`), or to a saturating variant.
- Interpretive operations are grouped into **maximal interpretive regions** before lowering.
  Consecutive `vec<dp>` work becomes one `TC INTPRET … EXIT` region, so the entry cost is paid
  once.
- `GotoState`, `Done` and `ProgramChange` lower to the save sequence (semantics 16.7),
  produced by one function, which is the only code that knows the journal protocol.
- A small peephole pass over LIR: redundant loads and stores, and `TCF` to the next label.
  Nothing clever: the listing should still read like the source.

**Layout** (5.8) assigns erasable, places code in banks, turns each jump across banks into a
far transfer (`DXCH FBANK`), sets `EBANK=`, and generates the job, resume and noun tables.

**Emit** writes one yaYUL source file: the program's code and data, then `$`-includes of the
runtime. It runs yaYUL, and reads the listing back for the symbol table and addresses. The
harness and the report use that table. The compiler never guesses an address.

**The `@asm` checker** decodes each block's instructions with the AGC model. It compares what
the instructions write and clobber with the declaration, and counts the block's cost when it has
no backward jumps.

---

## 8. The runtime and its interface

- **`runtime/luminary/`** is extracted Luminary source, as close to verbatim as yaYUL allows,
  with Luminary's labels and comments. A diff against the original shows only cuts.
- **`runtime/adapted/`** holds each change the design needs, one file and one commit each. Every
  one has a test that fails on unmodified Luminary:
  - T5RUPT dispatch;
  - latched discretes;
  - pinball's untorn reads and blank registers.
- **`runtime/interface.moon`** is the only description of the runtime the compiler uses. It's
  Moonshot syntax with two extra forms, `extern fn` and `extern output`, accepted only in this
  file:

  ```moonshot
  extern fn $clock::now() -> time {
      label: CLOCKNOW, cost: 7mct, contexts: any,
      interrupts: any, result: AL,
  }
  extern output $dps::engine_on() {
      label: ENGINEON, cost: 21mct, contexts: [job, interrupt],
      interrupts: inhibited, latch: ENGONFLG,
  }
  ```

  Besides the cost, contexts and interpreter use, each declaration says how its arguments
  and result are passed and what it does to interrupts, and `$runtime::` declarations give
  lowering its calling sequences (save, start, schedule, sleep, end, abort). docs/runtime.md
  section 5 has the format.

  Every `cost` here is **trusted**, so it's listed in the report, and a harness test measures
  each one on yaAGC so the declaration can't drift from the code. The same test checks every
  label is in the runtime.
- **`runtime/erasable.agc`** is the runtime's own erasable map. The compiler allocates around it.
- **`runtime/sched/`** is the scheduler, written for moonshot in place of Luminary's Executive,
  Waitlist and restart tables (docs/proposals/jobs-and-scheduler.md).
- **docs/runtime.md** describes the runtime: its memory, what a program must supply (the job
  table, the resume tables, the program table), its calling conventions, and where it departs from Luminary.

---

## 9. Diagnostics and reports

**Every rule in the semantics doc has a diagnostic code.** For example, `E0803`: "a shared
variable has two writers in one program", linked to section 8.3. That gives:
- a table in `docs/diagnostics.md` from each code to its rule, its section, an example, and the
  test that covers it;
- `moonshot explain E0803`, which prints that entry;
- traceability. A rule with no code isn't enforced. A code with no test isn't tested. A script
  checks both.

**What a good message has**, as the plan's "Points of focus" says: what's wrong, where (with the other
place, when there's one), why the rule exists in a line, and what to do. The renderer prints the
source with carets, like rustc, in about 200 lines of our own code.

**The build report** is the user interface of the analyses (5.9). `moonshot build` prints a
one-screen summary. `moonshot report` prints the full text, or `--json`.

---

## 10. Correctness

**Three lines of defence, from cheapest to strongest.**

**1. Invariants, checked at every pass boundary.** There's a verifier for each layer. Debug
builds and every test run them. Ids are typed, so a `StateId` can't index the slots table.

**2. Every analysis is checked against execution.** An analysis that's wrong in the safe
direction costs a little. One that's wrong the other way breaks a promise. So each analysis that
removes something or claims something has a dynamic counterpart that the test suite runs:

| Static claim | How tests check it |
|---|---|
| range analysis removed a check | **verification mode** (`--verify-analyses`): removed checks are compiled as traps that raise a distinctive alarm. Every test runs in this mode too; a trap firing is a compiler bug. |
| WCET bound | every program test's run logs yaAGC's arrivals at the build's marks; a step between marks, a segment or a yield over its bound fails the test (testing.md) |
| one writer, contexts | in verification mode, writes to shared data and outputs go through a tagged path that records the context; the harness checks the log against the writer table |
| overlay is safe | the overlay verifier proves it in every build; tests also run poisoned (`--poison`): each body's entry writes a poison value over its workspace words that hold no input, so a word wrongly shared, or read before it is written, reads as poison |
| a save is atomic | the restart sweep (section 11) |
| a runtime cost declaration | measured on yaAGC by a harness test |

Verification mode is a compiler flag, not a different compiler, so it tests the real one.

*As built (phase 1):* `--verify-analyses` (`Options::verify_analyses`) covers range analysis. A
removed check is compiled with its guard, and its failure raises 03077 (`alarm::ANALYSIS_WRONG`)
instead of its own code; a saturating one raises it too. A branch the analysis decided is compiled
whole, and its other edge goes through a trap that raises 03077, then goes on where the edge went
(or to `EXIT`, if the analysis found no path to that block, which isn't compiled). The programs
test runs every program that runs a second time in this mode, against the same header, and so
does the differential test.

*As built (step 4m-1):* the overlay verifier (`verify::overlay`, memory.md 4.3) runs in every
build, release too, after the workspaces get their offsets in `FRAMES`: it works out from the
final LIR alone which workspace words are live where, counting what a restart, a save routine or
a yield reads, and refuses two words at one offset that are live at once, or in different
contexts. `Options::poison` (`--poison`) writes `52525` at each body's entry over each word of its
workspace that holds no input: a sub's parameters, or what is live at a state's entry. The
allocator doesn't count those writes, so the overlay shares words as in the flight build. Poison
runs before placement, which counts its code, so a call can be far in one build and near in the
other, which changes its return address's size and can move the overlay: where it does, the
programs test runs, and sweeps, the unpoisoned build as well. The programs test runs
every program poisoned, and its restart sweeps too; under `MOONSHOT_SWEEP=full` it also runs every
program unpoisoned.

**3. Differential testing against the reference model.** `agc::arith` is a precise Rust model of
ones'-complement `sp`/`dp` arithmetic, scaling, saturation, −0, and the interpreter's operations.
- It's tested directly against yaAGC: single instructions, on random operands.
- It is the compiler's constant folder, so folding at compile time and running on the AGC can't
  disagree.
- It's the oracle for generated tests: random typed expressions are compiled, run, and compared
  with the model, including which check fails.

The model is shared, so a bug in it could hide in both. The direct instruction-level comparison
with yaAGC is what guards against that, and it runs in CI.

`agc::arith` has two layers. `arith::machine` is the instructions themselves (`AD`, `SU`, `CS`,
`TS`, `MP`, `DV`, `DAS`, `DCA`, `DCS`) on 16-bit registers and 15-bit words, bit for bit as yaAGC
does them, overflow and quirks included. `crates/harness/tests/arith_machine.rs` compares it with
yaAGC. `arith::fixed` is the language's arithmetic on typed values (`Fixed`, with a `Ty` of
precision and `Scale`), exact, with the checks of semantics 3.2 as `Fault`s and `saturate`/`wrap`
as `saturating_`/`wrapping_` operations. Where semantics.md doesn't say, it decides:
- **Bits that are dropped are truncated toward zero**: aligning an operand to a larger scale,
  `D * S`, quotients, a narrowing `as`, and `dp` to `sp`. That's what the shifts and `DV` give.
- **Overflow is of the exact value**: `a + b` fails if the exact sum doesn't fit its type. For a
  `dp` whose words disagree in sign, `DAS`'s upper-word overflow can differ, so every `dp` the
  compiler stores has words that agree: a `DAS` result goes through the template's `AGREE`.
- **`wrap` is `AD` then `TS`**: a sum past the limit comes back 2^14 units lower (2^28 for a `dp`).
- **Comparisons are exact**: `a < b` is decided on the true values, so bits below the coarser
  scale count, and ±0 are equal. The compiler aligns to the finer scale, in `dp` if needed.
- **Division** gives an `sp` at the target scale. Its guard fails when the truncated quotient's
  magnitude exceeds 16383. `saturate` of `0 / 0` is +max, the sign rule applied to +0 ÷ +0; a quotient too large saturates with its
  sign.
- **`D * D` and `D / D` aren't modelled yet.** They're the interpreter's, and come with it.

The generated test is `crates/moonshot/tests/differential.rs`. `harness::generate` builds random
typed expressions over `var`s, with `saturate`, `wrap` and checked arithmetic, and comparisons of
them, with the model's answer for each. Each seed becomes one program that runs under the
`continue` policy, stores each expression's words (or, for a comparison, 1 or 0 from an `if`) in
the test words, and expects the model's words and the failed checks' codes, through `FAILREG`'s
first, second and most recent, checked as a `tests/programs` program is. Comparisons meet
operands at other scales and precisions, equal values and ones a unit apart, and differences
of equal values, which the AGC can give as −0.

**What isn't proved, and is said so.** The runtime code, interface costs, and `@asm` blocks are
trusted. They're listed in every report, and kept small.

---

## 11. Testing

### 11.1 The harness's structure

```
 .moon file + header lines ──► TestPlan ──► compile (in-process) ──► Output
                                   │                                   │
                                   │           ┌───────────────────────┘
                                   ▼           ▼
                              Oracle::run(rope, Script) ──► Observation ──► assertions
```

- **`TestPlan`** comes from the header lines ([testing.md](testing.md) has them all):
  - `expect:`, `expect-error:` (with a location), `expect-alarm:` and `expect-timeout:`;
  - `restart-at:`, `keys:`, `input:`, `pad:` and `world:`;
  - `expect-dsky:`, `expect-lamps:`, `expect-lights:`, `expect-channel:` and `expect-world:`.
- **`Script`** is what to do to the running machine: GOJAM at a point, keys to press, symbols to
  read, segments to time.
- **`Oracle`** is a trait with one implementation today: yaAGC with our patches (11.4), driven
  through its debugger. A second implementation (section 14) would slot in here and be checked against the
  first.
- **`Observation`** is plain data: exit, symbols, alarms raised, the DSKY's display, output
  channels, and cycle counts per segment. Assertions compare it with the plan.

### 11.2 The kinds of test

| Kind | Lives in | Runs |
|---|---|---|
| Unit tests | each crate | every `cargo test` |
| Run, error and report tests | `tests/programs/`, `examples/` | every `cargo test`, in parallel |
| Diagnostic snapshots | a `.stderr` beside each error test | every `cargo test`; `MOONSHOT_BLESS=1` rewrites them |
| IR snapshots | a few, for the trickiest lowerings | every `cargo test` |
| Runtime tests (assembly only) | `tests/runtime/` | every `cargo test` |
| Differential (model vs yaAGC, programs vs model) | generated, seeded | a small run always; a larger one by hand (`MOONSHOT_PROGRAMS`) |
| Restart sweeps | `tests/programs/restart/` | a sample by address always; every instruction with `MOONSHOT_SWEEP=full`, in CI and before merging a runtime or save change |
| Verification mode | every run test, a second time | always |
| Timing | every yaAGC run: measured against the static bounds | always |

**The restart sweep.** For each program in `tests/programs/restart/`:
1. Run it once to record every instruction it executes, with its cycle and address.
2. Then run it again with a GOJAM at each of a sample of them: one at each address, at one of
   the times it runs there drawn with a seed made from the program's name, and the
   instructions at and either side of the restart path's labels. `MOONSHOT_SWEEP=full` takes
   every one.
3. Check the final result every time.

This is the strongest test of the save protocol, and it's embarrassingly parallel.

### 11.3 Rules

- Every rule in the semantics doc has a code (section 9), and every code has an error test.
- Every feature has a run test, plus a sweep if it touches a save.
- Every bug fixed gets the test that would have caught it.
- Generated tests print their seed, and a failing seed is saved under `tests/generated/` as a
  fixed test.
- CI stays under about 5 minutes: fmt, clippy and the default suite on Ubuntu and macOS, and
  `MOONSHOT_SWEEP=full` in a job of its own.

### 11.4 What yaAGC gives the harness, and the patches it needs

This comes from reading yaAGC's source at the pinned commit (0cfe36b): `agc_engine.c`,
`agc_simulator.c`, `agc_gdbmi.c` and `SocketAPI.c`.

| Need | What yaAGC has | Gap |
|---|---|---|
| **Cycle counts** | `State->CycleCounter` counts every MCT since start. That includes the extra MCTs of each instruction (its `InstructionTiming` table) and the MCTs stolen by counter increments. | The debugger never prints it. |
| **Speed** | `SimExecute` paces the engine to **real time**, about 85,000 MCT/s, and has no flag to turn that off. A test that simulates 10 s of AGC time takes 10 s. | A sweep of thousands of runs would take hours. |
| **Forced restart (GOJAM)** | A hardware alarm leads to the GOJAM sequence (Z=4000, interrupts cleared, channels 5–14 and 34–35 cleared, RESTART light). | The debugger can't trigger it. Setting the parity-fail flag only acts at the next 1/3200 s scaler tick, so it isn't exact to the instruction. |
| **DSKY keys** | A TCP socket. yaAGC listens on `--port` (default 19697) and the nine ports after it. Packets are 4 bytes: a channel number and a 15-bit value. A packet on channel 015 sets the keycode and raises KEYRUPT1. PRO is a bit in channel 032. | (1) Every yaAGC binds the same ports, and a failed bind is silent. Parallel tests then share one server, so keys can reach the wrong test. (2) Input timing depends on wall-clock time and socket polling (new clients are accepted only every 8,192 MCTs), so it isn't reproducible. |
| **DSKY display** | The display goes out as relay words on channel 010, with lights on 011 and 0163, and is sent to socket clients. | Channel 010 is multiplexed, so its value at the end of a run says nothing. The harness needs the stream of writes. |
| **Throttle (THRUST)** | Nothing: erasable 055 is a spare to yaAGC, and THRUST DRIVE (channel 14 bit 4) does nothing. | The harness reads the commanded change from 055 when THRUST DRIVE is set (seen in the I/O log). No patch needed. |
| **Landing radar** | Socket clients can send counter increments, but the only interrupts they can raise are KEYRUPT1 and UPRUPT. | No way to deliver a radar reading (RNRAD, counter 046) and its RADARUPT. |

**Decision: keep a small patch series on the pinned yaAGC**, in `scripts/yaagc-patches/`.
`install-agc-tools.sh` applies it after the checksum check, since we build from source anyway.
Each patch is a few lines, and each has a harness test that would fail without it.

1. `info cycles` in the debugger: prints `CycleCounter`. `until-cycle N` stops at the first
   instruction boundary at or after cycle N, so timeouts and timed actions count AGC time, not
   wall-clock time.
2. `--fast`: skips the real-time pacing in `SimExecute`. Simulated time doesn't change, only how
   fast it passes, because the AGC's timers are driven by `CycleCounter`, not the host clock.
3. `gojam` in the debugger: the alarm path's GOJAM sequence, moved into a function and run
   before the next instruction. A sweep sets a breakpoint, continues to it, then runs `gojam`.
4. `inject <channel> <value>` in the debugger, and `--io-log=FILE`. The first writes an input
   channel and raises the interrupt the socket path would raise (KEYRUPT1 for channel 015). The
   second appends `cycle channel value` for every output write. `keys:` becomes a list of
   injections at breakpoints or at cycle counts, so it is reproducible and needs no ports. The
   DSKY display is decoded from channel 010 in the log.
5. By phase 9 (decided, 26 Dec): `inject` also takes RNRAD, raising RADARUPT, so a test can play landing
   radar readings at the rates Luminary sees (about 95 ms for altitude, 500 ms for velocity).

Tests pass `--port=0` (patch 0030), so yaAGC opens no sockets and no yaDSKY or other test can
connect to it.

**Driving the debugger: a batch of commands a stop.** yaAGC reads stdin on a background thread
(`nbfgets`) that reads a line, hands it to the debugger and waits for the debugger to take it
before it reads the next, so a driver can send several commands at once. A round trip to yaAGC
costs more than most commands, so the harness sends a run's setup in one batch and each stop's
commands in another (the actions there, `cont` and `info cycles`), and splits the answers at the
`(agc) ` prompts. A run stops only at breakpoints and its end: yaAGC queues the timed actions
(`at-cycle`, patch 26), and a sweep run starts at a checkpoint before its GOJAM (patch 27).

The reader had two faults, each seen about once in a few hundred runs:
- A line written in two pieces could arrive as two commands, the second an empty line. The
  harness writes each batch in one `write`.
- Its condition-variable wait had no predicate. When both wakeups came before it started waiting,
  the reader slept for good and the next command was never read. `0005-stdin-reader.patch` fixes
  this. It is a bug fix, not one of the numbered features above, and no test can force the race.

The Checkpoint C sweep (a GOJAM at every cycle of a runtime program) found two more faults, both
fixed and both tested:
- `0006-gojam-clears-instruction-state.patch`: the forced GOJAM kept a pending EXTEND or INDEX,
  so the restart's first instruction ran modified. The real GOJAM starts from a clean sequencer.
- `0007-breakpoint-once-an-arrival.patch`: a cycle spent on a timer tick, with Z unchanged, made
  the debugger report the same breakpoint again, so a restart could count twice. A breakpoint is
  now reported only if an instruction has started since the last report.

Phase 3 added one more, for timing:
- `0008-info-cycles-timers.patch`: `info cycles` also prints the MCTs the timers' increments took
  (`cycles = N timers = M`). A cost test timing code between two breakpoints counted one more MCT
  whenever a 10 ms tick fell between them, so moving the start code by a few MCTs broke tests that
  had nothing to do with it. `Observation::code_cycles_between` leaves the ticks out.

Three more make a run fast. They change no behaviour a test can see, only how long a start or a
command takes; each patch's header has its measurements:
- `0009-debugger-answers-at-once.patch`: the debugger slept 10 ms whenever no command was waiting,
  and the stdin reader, on a non-blocking stdin, slept as long again, so each command took 10 to
  25 ms. Now the debugger polls every 0.1 ms and stdin blocks. `the_debugger_answers_at_once` fails
  without it. Because stdin blocks, whatever drives yaAGC must close its stdin after `quit`: the
  reader waits in `fgets` holding stdin's lock, and glibc 2.39's `exit` takes every stream's lock
  to flush it, so on Linux the exit hangs until stdin reaches EOF. `Debugger::quit` closes it, and
  waits for the exit no longer than the run's wall-clock limit.
- `0010-no-host-name-lookup.patch`: each of the ten DSKY sockets looked up the host's own name, only
  to take the address family. On macOS that goes through mDNSResponder one process at a time, about
  70 ms a start with a yaAGC on every core.
- `0011-buffered-symbol-table.patch`: the symbol table was read with one `read()` a record, about
  2300 system calls a start, which cost about 9 ms each start with a yaAGC on every core.

The last two only show under parallel load, so no test can tell them apart from a slow machine.
Together the three took a sweep run from about 330 ms to about 12 ms on 18 cores.

And one lets a sweep choose its GOJAMs:
- `0012-trace.patch`: after the debugger's `trace`, `--io-log` also gets a line for each
  instruction as it is about to run (its cycle, Z, BB and the superbank bits), the places where
  `until-cycle` can stop. A sweep traces its undisturbed run only, to restart once an instruction
  instead of once a cycle (every cycle inside an instruction gives the same run) and to sample by
  address (section 11.2). The other runs don't trace.

Four more make a sweep's thousands of runs fast, again changing nothing a test can see:
- `0014-prompt-sleeps-until-a-command.patch`: the 0.1 ms poll at the prompt also polled the ten
  DSKY sockets, about 100,000 system calls a second for each waiting yaAGC. The prompt now waits
  on the stdin reader's condition variable, a second at most.
- `0015-reset.patch`: `reset [IOLOG]` puts the AGC back as yaAGC loaded it, deletes the
  breakpoints and clears `until-cycle` and `trace`; with IOLOG it closes the I/O log and opens
  IOLOG. A `Rope` keeps the yaAGCs that ran it, reset, for its next runs: starting a yaAGC cost
  more than most runs. Each keeps two I/O logs that take turns. `reset_matches_a_fresh_yaagc`
  dirties a yaAGC with trace on (a run ending in an alarm, a GOJAM or a key press, or stopped with
  an interrupt pending, inside an interrupt or partway), resets it, and checks it against a fresh
  yaAGC: erasable, the channels, the interrupts, the registers and the cycle counts at cycle 0,
  then the answers, that state again and the I/O log of a traced run. `reset_starts_the_run_again`
  checks the same through the harness: the Observation of the run after a reused yaAGC is reset.
  Both fail if `reset` leaves the AGC's state or the timer cycles uncleared. Two things it clears
  have no test that fails without them: the engine statics (the CDU FIFOs and drive counts, the
  gyro and IMU timers), as no test program drives the IMU, and `InstructionStarted`.
- `0016-optimize.patch`: the Makefile built yaAGC without optimisation; `-O1` halves the time a
  run spends emulating. Not `-O2`: gcc at `-O2` builds a yaAGC that loses some breakpoints.
- `0017-no-source-at-a-stop.patch`: with `--fast`, a stop prints its breakpoint line and not the
  source line after it, which yaAGC found by reading the source again from the top whenever the
  PC had gone back up the file.
- `0018-bzf-falls-through-in-2-mct.patch`: a `BZF` or `BZMF` that falls through takes 2 MCT on the
  AGC, one more than one that jumps, and yaAGC charged both 1. The WCET bounds count the extra
  cycle (`Edge::NotTaken`), and `a_branch_that_falls_through_takes_one_more` measures each both
  ways.
- `0019-marks.patch`: marks, for the timing checks (docs/proposals/timing.md 5.1). `mark-file`
  reads `LABEL INDEX` lines, and each arrival at a marked instruction then appends
  `M index cycle stolen isr InIsr AllowInterrupt rupt word` to the I/O log, with no stop: the
  cycle, the MCTs that counter increments took, those that interrupts took (each from its RUPT
  to the end of its RESUME), whether it is in an interrupt and which, and the `mark-word`'s
  value. A label can be an `EQUALS`, so a mark takes no words of code; one must not come between
  an `EXTEND` and its instruction, where yaYUL then loses the `EXTEND`. An interrupted
  instruction logs when it runs again, after the RESUME. A `reset` forgets the marks. The tests
  run `tests/agc/marks.agc`: each step between marks costs its hand count less the time taken
  out, through T3RUPT and T5RUPT and with KEYRUPT1 raised at each instruction of one pass, and
  a breakpoint at a mark logs it once.
- `0022-no-mark-for-a-replaced-resume.patch`: an interrupt that ends the job it interrupted puts
  its own instruction in `BRUPT` (the runtime's `RSMEND`), and its `RESUME` runs that with `Z`
  still at the interrupted instruction. That instruction's mark no longer logs then, as if the
  job had gone on into it. `tests/agc/resume_elsewhere.agc` raises KEYRUPT1 at each instruction
  of a loop and sends the `RESUME` elsewhere.
- `0024-poke.patch`: `poke ADDRESS VALUE`, both octal, writes one word of erasable at its flat
  address (bank × 0400 + offset), which the debugger's `set` and `edit` don't. The harness loads a
  test's pad (`// pad:` lines, docs/proposals/pad-load.md) this way before each run: at the start
  and after each `reset`, which restores power-on erasable. For tests only: NASSP loads the pad
  through a scenario's `EMEM` lines.
- `0025-drain-and-world.patch`: the THRUST and ALTM drain, and the harness world's frame (see
  `crates/harness/src/world.rs` and docs/nassp.md section 2). With `drain on`, yaAGC does as
  NASSP's does after every instruction: while channel 14 bit 4 (THRUST DRIVE) is set it outputs
  THRUST whole as channel 0142 and zeroes it, and ALTM as 0143 while bit 3 is set, logging each
  to the I/O log. `world` counts PIPAX-Z that many PINCs or MINCs at once and answers
  with what drained since the last one and channels 11 and 30. `reset` turns the drain off,
  which is where a run starts: the drain is on only in a run with a world, so the programs that
  read THRUST back themselves (restart::throttle, abort_safe, ex16_5) still can. `tests/agc/thrust.agc`
  writes THRUST before and after it sets THRUST DRIVE, and the tests run it with and without a
  world.
- `0026-at-cycle.patch`: `at-cycle N gojam` and `at-cycle N inject CHANNEL VALUE` queue the
  action for the instruction where `until-cycle N` would stop, and the run takes it there without
  stopping. A run stopped at that instruction anyway takes it as it goes on, after the commands
  given at the stop. The harness stopped for each of a script's keys and GOJAMs, a round trip
  each; a sweep run of `ex16_5` went from about 20 round trips to 4, and its sampled sweep from
  1.3 s to 0.75 s. `queued_actions_are_the_stepped_ones` checks a queued run's I/O log, marks,
  trace and end state against a run stopped at each action's cycle. Forking yaAGC at each GOJAM
  instead of starting the run again was tried and measured slower: `fork()` costs about 0.65 ms
  on macOS, more than the half run it saves.
- `0027-checkpoints.patch`: `checkpoint-every N` makes a run take a checkpoint at the first
  instruction at or after each multiple of cycle N that it doesn't stop at, up to 64: the AGC,
  the engine statics that `agc_power_on` resets or the run changes, the queued actions and the
  I/O log's length. `reset` keeps them; `rewind K` puts the AGC back at one, stopped at its
  instruction with its actions still to come, and `checkpoints` lists them. Each sweep run is the
  undisturbed run until its GOJAM, so the sweep marks its script `rewinding` and the harness
  starts each run at the last checkpoint before the GOJAM, taking the log, hits and restarts
  before it from the checkpointed run (`Script::rewinding`). A yaAGC keeps the checkpoints of the
  last script it checkpointed, and the harness gives a rewinding run a yaAGC that holds its
  script's. `a_rewound_run_goes_on_as_the_checkpointed_one` checks the end state and I/O log of a
  run rewound to each checkpoint; `a_rewound_run_is_the_fresh_one` checks 16.5, with keys,
  injects and a T3 task, rewound against fresh at GOJAMs at, beside and between checkpoints. A
  static a checkpoint missed shows there: leaving out `TimerCycles` fails it. The whole
  `MOONSHOT_SWEEP=full` went from 353 s to 229 s under the lease (load 16 to 29).
- `0028-radarupt.patch`: RADARUPT, as NASSP's yaAGC raises it. While channel 13 bit 4 (radar
  activity) is set, each TIME5 tick counts a radar gate counter; at 9, about 90 ms after the bit
  was set, yaAGC zeroes the counter, clears the bit, loads RNRAD with the landing radar's reading
  for the select in bits 1-3 and requests RADARUPT. A GOJAM clears channel 13 but not the
  counter, as in NASSP. `radar VX VY VZ RANGE [BITS]` sets the readings (RNRAD counts for
  selects 4-7, -1 for none, which leaves RNRAD) and channel 33's LR discretes (bits 5-9), and
  answers with channels 12, 13 and 33; the harness sends one a frame from its world
  (`World::radar`), or once from a test's `// radar:` line. The debugger kept five words of a
  command line, one fewer than `radar` with BITS; it keeps six. `tests/agc/radar.agc` makes
  three requests and records each RADARUPT's RNRAD and channels.
- `0029-world-cdus-and-jets.patch`: the rest of the world's frame. `world DX,DY,DZ CX,CY,CZ`
  also writes CX-CZ (octal) straight into CDUX-Z before the PIPA pulses, as NASSP's IMU writes its
  gimbal angles, and its answer adds the RCS jet channels 5 and 6. Commas, not spaces: the
  debugger keeps only the first six words of a command.
- `0030-fast-runs.patch`: a sweep run was mostly kernel time, not simulation: it created and
  wrote an I/O log file, reparsed the mark file, and polled ten listening sockets at every
  debugger command, and with a few dozen yaAGCs at once the file system serialised them, so more
  parallel runs made a sweep slower. `--port=0` opens no sockets. An I/O log named `-`
  (`--io-log=-`, `reset -`) stays in memory, and `reset` prints it, `Log of N bytes.` and the
  bytes, before `Reset.`; the harness uses only that. A file log is written through a 1 MB
  buffer. `mark-file` keeps the table it read while the file's path, inode, size and mtime (to
  the nanosecond) stay the same. restart::many_states went from 19 s to 6 s wall, and its kernel
  time from 31 s to 5 s. `a_log_in_memory_comes_back_with_reset` checks the log and the table.
- `0031-world-channel-12.patch`: the `world` answer adds output channel 12, whose bits 9-12
  drive the DPS trim gimbal (NASSP's DECA reads them the same way).
- `0032-read-ahead.patch`: the debugger's stdin reader queues up to 64 lines instead of sleeping
  until the main thread takes each one, so a batch costs one wakeup, not two thread switches a
  line. A world program sends five lines a frame; restart::dap_trim's kernel time went from 45 s
  to 12 s. `a_batch_longer_than_the_ring_answers_every_command` checks a batch past the ring.

The harness also runs at most one yaAGC a core across the sweeps of tests running at once.

With patch 2, the in-process simulator in section 14 is much less likely to be needed.

---

## 12. Fast, simple, maintainable

**Fast**
- **Compile time isn't a problem**: programs are tiny. Keep it that way: no quadratic passes
  over the whole program, and analyses that run per body where they can. The target is under
  100 ms for a whole P63–P66 build, with yaYUL taking most of it.
- **Test time is the real cost.** Every run starts yaAGC, and sweeps start it thousands of
  times. So:
  - tests run in parallel, each in its own directory (as today);
  - the runtime is assembled with the program every time, because yaYUL has no linker, so
    measure that early;
  - a sweep starts a fresh yaAGC for every run, one run a core, so no run's result can
    depend on the run before it. A start takes about 4 ms (12 ms with every core busy), most of
    it the host starting a process; reusing one would need a reset in yaAGC, a patch the
    measurements don't call for;
  - a sweep restarts at instructions, not cycles, and by default at a sample by address
    (section 11.2); the full sweep is for changes to the runtime and to how saves lower;
  - a restart program stays short: the full sweep runs it once for every instruction, so a few
    thousand cycles, a few iterations and waits of a few centiseconds;
  - if sweeps are still too slow, see the simulator decision in section 14.
- `--release` for the generated-test and sweep runs.

**Simple**
- One pipeline, written as one function. No pass manager, no query engine, no incremental
  compilation, no target abstraction, no plugin points.
- Enums and `match`, not trait hierarchies. A trait only where there really are two
  implementations: `Oracle`, and the diagnostic sink in tests.
- Data in arenas, referenced by ids. Easy to print, compare and test.
- The AGC is described once (`agc`), and the journal protocol is generated by one function.
- No speculative generality. The language is for one machine, and the compiler is too.

**Maintainable**
- **Find things by concept.** A rule lives in one analysis, its message has one code, its test
  is named after the code, and `docs/diagnostics.md` links all three to its section of the
  semantics doc.
- **Narrow interfaces between crates.** The harness sees only `compile()`'s output, and the
  compiler sees only the AGC model and the runtime interface.
- **Every layer dumps as text**, so a bug report is "here's the MIR".
- **The docs stay true.** A change to a rule changes semantics.md, the diagnostic table and the
  test together. This doc changes when a boundary in it changes.
- **Readable generated code.** The listing interleaves source lines as comments, so assembly can
  be traced back to the source by eye.

---

## 13. How the architecture grows, phase by phase

The architecture isn't built first and filled in later. Each phase of the implementation plan
builds the parts it needs, in their final shape but with only the cases it needs.

| Plan phase | Systems and structures it adds or grows |
|---|---|
| **0. Foundations** | Workspace and crates. `syntax`: lexer, spans, `SourceMap`, `Diagnostic` and the renderer. `compiler`: `Compilation`, HIR, MIR and LIR with only today's features (`Int`, calls, `let`, `+`), the verifiers, and `dump`. `agc`: the ISA table and costs for the instructions we emit. `harness`: `TestPlan`, `Oracle` (yaAGC), `Observation`, located `expect-error`, snapshots, cycle measurement. Diagnostic codes for the existing errors. `docs/ir.md`. |
| **1. Sequential language** | `Ty` grows to `Fixed`, `Unit`, `Range`, `Record`, `Option`, `Vec<sp>`. MIR: `Check`, `ArithMode`, `Branch`/`Match`. Analyses 1, 5 and 8. `agc::arith` (the model) and the constant folder on top of it. Differential tests. The report, with its checks section. Verification mode for removed checks. |
| **2. Runtime** | `runtime/` with Luminary extracts and the adaptations. `interface.moon` and the `extern` form. Emit includes the runtime, and the listing reader learns banks. Simple bank placement in layout. `tests/runtime/`. |
| **3. States and restarts** | Model: states, jobs (one, implicit), groups and phases. MIR: `GotoState`, `Done`. Analysis 3. The save generator. Restart tables in layout. Harness: `restart-at`, `sweep`. |
| **4. Concurrency** | Model: jobs, tasks, shared, outputs, contexts. MIR: `Start`, `Schedule`, `Output`. Analyses 2, 4 and 7; body instances per context in LIR. Task double buffers. Verification-mode write logging. Harness: timing offsets. |
| **5. Timing** | Analyses 9 to 12. The report's timing and capacity sections. The harness compares measured with static on every run. Interface costs measured. |
| **6. Interpreter** | `agc::interp` (opcodes, costs, model). Interpretive regions in lowering. VAC areas, push-down depth. Differential tests over the interpreter. |
| **7. DSKY and programs** | Model: programs, nouns, verbs. MIR: `ProgramChange`, the DSKY's flashing wait (semantics 9.4, open). Noun tables in layout. Pinball in the runtime. Harness: `keys:`, reading the DSKY and output channels. `safe:`, stale-`Option` clearing. |
| **8. Memory** | The interference graph and overlay; full bank placement and `EBANK=`. The memory report; the report as one JSON document. Overlay pattern checks in verification mode. |
| **9. P66** | `tests/bench/`. Report history. |

Checkpoint A (the end of phase 0) is when the shapes in section 5 are fixed for real. Later
phases add variants and fields, not new layers.

Phases 0 to 9 are built ([implementation-plan.md](implementation-plan.md) has the status). Two
rows came out differently: phase 2's Luminary Executive, Waitlist and restart tables gave way in
phase 4 to the scheduler in `runtime/sched/` (with job, task and resume tables in layout, not
restart tables), and phase 9's `tests/bench/` and report history aren't built.

---

## 14. Decisions to make, and when

| Decision | Recommendation | Decide by |
|---|---|---|
| Keep LALRPOP, or write a parser by hand | **Kept**, behind our own lexer. | checkpoint A |
| The IR shapes in section 5 | **Done:** written up in `docs/ir.md` and reviewed; it lists where the code differs from section 5. | checkpoint A |
| How much of Luminary to extract | **Decided (Ryan, 26 Dec):** copy each piece into `runtime/` when a phase first needs it, since we will change it. Only what the design lowers onto. Never a rewrite. The scheduler is the exception: written new (docs/proposals/jobs-and-scheduler.md). | phase 2 start |
| The runtime interface format | **Done:** `interface.moon` with `extern fn` and `extern output` (section 8, docs/runtime.md section 5), checked against the runtime by a test. Reviewed by the coordinator; Ryan reviews it at the merge. | checkpoint C |
| An in-process AGC simulator | **Decided (Ryan, 26 Dec): not yet.** yaAGC stays the oracle, patched to run unpaced (11.4). If sweeps or generated tests are too slow with yaAGC, write a small Rust simulator behind the `Oracle` trait, using `agc`'s ISA table, and cross-check it against yaAGC on every program in the suite. The trigger is a measured number, not a guess: say, a full sweep of the restart programs taking over 10 minutes. It hasn't been met: the whole full sweep takes about 5. | on measurements |
| Our own assembler instead of yaYUL | **No.** yaYUL is the reference assembler for this code, and the runtime is written for it. | — |
| Multi-file programs and modules | **Built as far as needed:** a program is one file, with the stdlib's modules (`$m::`) and, in a test build, its test side; names resolved in HIR, whole-program compilation always. No `use` of the programmer's own modules yet. | phase 1 |
| Report history across commits | A JSON file per bench run, kept in the repo or as a CI artifact. Not built. | phase 9 |

Also decided on 26 Dec:
- The Cargo workspace and crate split (section 3) happen in phase 0.
- No register allocation (section 7); erasable pressure is watched through the memory report and
  revisited in phase 8 if it runs short.
- The yaAGC patch series in 11.4 is accepted, to be written as phase 0 needs it.
