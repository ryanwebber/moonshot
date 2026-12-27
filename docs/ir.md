# The compiler's IRs

The compiler lowers a program through three IRs: HIR, MIR and LIR. Then layout and emit turn
LIR into yaYUL text. This doc describes each IR as it is at the end of phase 0, what it holds,
what checks it, and how it's meant to grow. [architecture.md](architecture.md) sections 4 and 5
are the target. The last section lists where phase 0 differs from it, and why.

```
source ─► tokens ─► AST ─► HIR ─► MIR ─► LIR ─► Layout ─► yaYUL text
          lexer    parser  resolve  mir_build  lower   layout   emit
                                     analysis (recursion)
```

`compiler::compile()` in `crates/compiler/src/lib.rs` runs the whole pipeline, top to bottom,
in one function. Every pass is a plain function that takes the layer before it by reference and
returns a new value, pushing diagnostics as it goes. No pass changes an earlier layer.

- **Errors stop at phase boundaries.** Every file is parsed. Then, if there were errors, the
  build stops. Otherwise everything is resolved, and the build stops if there were errors. Then
  the analyses run over MIR, and the backend runs only if they found nothing. Diagnostics are
  sorted by file and position before they're printed.
- **Each layer is verified as it's built** in debug builds, so in every test. A failed verifier
  is a compiler bug, and it panics with `compiler bug: …` and the broken invariant.
- **Every layer can be dumped:** `moonshot build file.moon --dump=hir|mir|lir`. When the build
  fails, the layers that were built are still printed, followed by the errors. The dumps are
  the snapshot tests in `crates/compiler/tests/dump.rs`.

The conventions are the ones in architecture.md section 5.1:
- Arenas with typed `u32` ids (`IndexVec<FnId, Function>`, `define_id!` in `syntax::index`),
  never `Rc` graphs.
- Names are interned as `Symbol`, and types as `TyId` (in `compiler::types`; only `Ty::Int`
  today, written `WORD`).
- Every node has a `Span { file, lo, hi }`.

A `Compilation` owns the source map, the interner, the type table, the diagnostics and each
layer once it's built.

The example in every section below is this program:

```
state main () [] {
    let a: WORD = 1;
    $tests::exit_with(value: twice(n: a + 2));
}

sub twice(n: WORD) -> WORD {
    return n + n;
}
```

---

## HIR: names and types (`compiler::hir`)

The source, with its meaning attached. Every name is resolved to an id, and every expression
has its type. HIR still has the shape of the source (nested expressions and statements), so an
error about the program can point at what the programmer wrote.

```rust
struct Hir { fns: IndexVec<FnId, Function>, main: FnId }
struct Function {
    kind: FnKind,                         // State | Sub
    module: Option<Symbol>,               // `$tests` for the stdlib, None for the program
    name: Symbol,
    params: Vec<LocalId>,                 // the first locals, in declaration order
    ret: Option<TyId>,
    locals: IndexVec<LocalId, Local>,     // Local { name, ty, kind: Param | Let, span }
    body: Vec<Stmt>,
    span: Span, end: Span,                // the whole function, and its closing brace
}
enum StmtKind { Let { local, init }, Expr(Expr), Return(Option<Expr>), Asm { op: agc::Op, operand } }
struct Expr { kind: ExprKind, ty: Option<TyId>, span: Span }   // ty is None for a call with no value
enum ExprKind {
    Int(i16), Local(LocalId),
    Call { callee: FnId, args: Vec<Arg> },          // Arg { param: usize, value: Expr }, in source order
    Binary { op: BinOp, lhs, rhs },
    Error,                                           // stands in after a reported error
}
```

**Built by** `resolve`, in two passes. The first declares every function in every module,
including the stdlib, which is parsed as the module `$tests`. The second resolves the bodies.
Within a body, a `let` resolves its initialiser before it binds its name, so `let a = a + 1`
shadows. Named arguments are matched to parameters by name here, so later layers never see
names. Missing, duplicate and unknown arguments, unknown names and types, missing returns,
literal ranges and `@asm` operand kinds are all reported in this pass, as many as there are in
one run. The codes are in [diagnostics.md](diagnostics.md).

**The verifier** checks the main function exists, each parameter is its own local, `let` types
match their initialisers, `return` matches the return type, and `@asm` names only locals of its
own function.

**Dump:**
```
fn0: state main()  // main
    let l0 a: WORD = 1
    fn2 $tests::exit_with(value: fn1 twice(n: (l0 + 2)))
fn1: sub twice(l0 n: WORD) -> WORD
    return (l0 + l0)
```

**How it grows.** Phase 1 adds the types in architecture.md 5.3, `var`, `if`, `match`, `for`,
`while`, conversions and the module system with `use`, all resolved here. The program model
(5.4) is built beside HIR from phase 3, when states and jobs mean something.

---

## MIR: one CFG per body (`compiler::mir`)

The language's meaning, made explicit. Each function is a `Body`: a control-flow graph of basic
blocks over typed slots. Expressions are flattened into statements on slots and constants, and
arguments are in parameter order. Every analysis is a graph problem on MIR.

```rust
struct Mir { bodies: IndexVec<FnId, Body>, main: FnId }
struct Body {
    kind: FnKind, name: String, ret: Option<TyId>,
    params: Vec<SlotId>,                              // the first slots
    slots: IndexVec<SlotId, SlotDecl>,                // SlotDecl { ty, kind: Param(name) | Local(name) | Temp, span }
    blocks: IndexVec<BlockId, Block>,                 // bb0 is the entry
    span: Span,
}
struct Block { stmts: Vec<Stmt>, term: Terminator }
enum Stmt {
    Assign { dst: SlotId, rv: Rvalue, span },
    Call   { dst: Option<SlotId>, callee: FnId, args: Vec<Operand>, span },   // args in parameter order
    Asm    { op: agc::Op, operand: AsmOperand, span },                        // None | Label | Slot
}
enum Rvalue { Use(Operand), Binary { op: BinOp, mode: ArithMode, l: Operand, r: Operand } }
enum ArithMode { Wrap }                     // Checked and Saturate come in phase 1
enum Operand { Slot(SlotId), Const(i16) }
enum Terminator { Return { value: Option<Operand>, span }, Unreachable }
```

**Built by** `mir_build`, which can't fail: everything it could reject was rejected in HIR. Each
`let` gets a slot, and each intermediate value gets a temp. Arguments are evaluated in source
order, into temps, before the call, so side effects happen in the order they're written,
whatever order the parameters are declared in. A `return` ends its block. The code after it
goes into a new block that nothing reaches, which keeps the CFG well formed without a special
case for dead code. The implicit return at the end of a body is spanned on its closing brace.

**The analyses** read MIR and return diagnostics or facts, and never change it. There's one
today: `analysis::check_recursion`, which builds the call graph and reports each cycle (E0401),
with a label on every call in it. A recursive program still has its MIR dumped, which helps when
debugging the analysis.

**The verifier** checks every slot and block an operand names exists, parameters are the first
slots and are never assigned, constants fit in a word, calls have the callee's arity and a
result slot of its return type, and each `return` matches the body's return type.

**Dump:**
```
fn1: sub twice(s0) -> WORD
    s0: WORD  // param n
    s1: WORD  // temp
  bb0:
    s1 = add.wrap s0, s0
    return s1
  bb1:
    unreachable
```

**How it grows.** This is the layer most of the later phases extend, as architecture.md 5.5
sketches:
- Phase 1 adds `Check`, the other `ArithMode`s, `Unary`, `Convert`, `Intrinsic`, and the
  `Goto`, `Branch` and `Match` terminators.
- Phase 3 adds `GotoState`, `Done` and `Yield`.
- Phase 4 adds `Start`, `Schedule` and `Output`.
- `Facts` (5.6) arrive with range analysis in phase 1.

The shape stays the same: new statements and terminators, not new layers.

---

## LIR: AGC instructions (`compiler::lir`)

Cost and placement, made explicit. LIR is a list of real AGC instructions per body, each with
its cost in MCT from `agc::isa`. It's still symbolic: operands are slots and labels, not
addresses. Lowering (`compiler::lower`) is the only pass that knows which instructions the
language turns into.

```rust
struct Lir { bodies: IndexVec<FnId, LirBody>, start: Vec<Item>, consts: IndexVec<ConstId, i16> }
struct LirBody { kind: FnKind, name: String, slots: usize, items: Vec<Item>, span: Span }
enum Item { Label(Label), Insn { op: agc::Op, operand: Operand, span: Option<Span> } }
enum Label { Entry(FnId), Start(&'static str) }      // SYSMAIN, SYSEXIT
enum Operand {
    None,
    Slot(SlotRef),          // SlotRef { body: FnId, slot: FrameSlot }
    Label(Label),
    Const(ConstId),         // a word in the constant pool, in fixed memory
    Extern(String),         // a runtime symbol named by @asm: ASSRTVAL, EXIT
}
enum FrameSlot { ReturnAddress, ReturnValue, Mir(SlotId) }
```

**The calling convention** has no stack, since the AGC has none. Each body has one static
workspace in erasable memory: its return address, its return value, then its MIR slots,
parameters first. That's why recursion is an error. The rules:
- **A call** stores each argument straight into the callee's parameter slots, then does
  `TC entry`. A result is copied out of the callee's return-value slot.
- **The prologue** saves the return address: `EXTEND; QXCH ra`.
- **A return** puts its value in `rv`, restores Q with `EXTEND; QXCH ra`, and does `RETURN`.

There's no register allocation. The accumulator holds one value between two instructions, never
across a statement (architecture.md section 7). Constants are read with `CAF` from the pool, and
erasable with `CAE`.

**The verifier** checks every instruction's operand is the kind its op takes (`agc::isa` says
which: none, erasable, fixed or code), every slot exists in the frame of the body it names, every label and
constant exists, and each body starts with its entry label.

**Dump.** Each body's header gives its slot count and its cost straight through, which is the
first WCET number. `EXTEND` is shown as part of the instruction it prefixes, and its cost is
counted in that instruction's cost.
```
fn1: sub twice  // slots: 2, straight through: 19 MCT
  fn1:
    EXTEND QXCH fn1.ra
    CAE fn1.s0
    XCH fn1.s1
    CAE fn1.s0
    ADS fn1.s1
    CAE fn1.s1
    XCH fn1.rv
    EXTEND QXCH fn1.ra
    RETURN
```

**How it grows.** Following architecture.md 5.7:
- Phase 2 adds banks, and `Data`.
- Phase 4 adds `InhibitBegin`/`InhibitEnd`, and turns bodies into body instances, one per
  context.
- Phase 6 adds `Interp`, for interpretive regions.
- Phase 3 adds `CheckpointMark`.
- Branches come with phase 1's control flow, as labels inside a body.
- WCET (phase 5) is a pass over LIR's blocks, built on the same per-instruction costs.

---

## Layout and emit (`compiler::layout`, `compiler::emit`)

**Layout** makes LIR concrete. Today it's a name for every body's entry (`S`/`F` and seven hex
digits of the id, for states and subs) and every workspace (`W…`), and the size of each
workspace. There's no overlay yet: every workspace has its own erasable words. The interference
graph, bank placement and restart tables arrive in phases 3 and 8 (architecture.md 5.8).

**Emit** prints yaYUL text into the runtime template (`runtime/embed.agc.in`):
- The workspaces as `ERASE` lines, each commented with its slot (`# PARAMETER 'n' (+2)`).
- Each body, with its source line as a comment before the first instruction from that line.
- The start code (`SYSMAIN`, `SYSEXIT`).
- The constant pool (`CONSTS`).

Emit is the only place that knows yaYUL's syntax. A listing that maps addresses back to spans
comes with the harness and the report.

---

## Where phase 0 differs from architecture.md

These are deliberate. Each is the smallest form that carries today's features, and each says
when it becomes the full form.

| architecture.md | Phase 0 | Becomes the sketch when |
|---|---|---|
| `BodyId`, with one body per state, sub, task, verb and initialiser | Bodies are indexed by `FnId`, since states and subs are the only bodies | Tasks or verbs arrive (phases 4 and 7). The program model then owns the ids |
| `ProgramModel` (5.4) | None. `Hir.main` stands in for the one program, its one job and its start state | Phase 3 |
| `LabelId` | A `Label` enum: entries and the start code | Phase 1's branches need labels inside a body |
| `Callee` (sub, runtime routine, intrinsic) | `FnId`. The stdlib is moonshot source with `@asm` | Phase 2's `interface.moon` adds runtime routines |
| `Stmt::Asm { block: AsmId }` | One instruction per `@asm`, inline in the statement | Multi-instruction `@asm` blocks, with their checks (phase 2) |
| `Operand::Channel`, `Register` | `Operand::Extern(String)` for the runtime symbols `@asm` names | Phase 2, when the runtime interface declares them |
| `ArithMode::{Checked, Saturate, Wrap}` | Only `Wrap`, which is today's behaviour | Phase 1's checks |
| `Goto`, `Branch` and the other terminators | Only `Return` and `Unreachable` | Phase 1's control flow, and phases 3 to 7 |
| `moonshot dump --hir/--mir/--lir/--layout` | `moonshot build --dump=hir\|mir\|lir`, as implementation-plan.md 0b says. No layout dump | The report (phase 1) dumps layout |
| `Insn { span: Span }` | `Option<Span>`: the start code has no source | — |
