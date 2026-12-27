# The compiler's IRs

The compiler lowers a program through three IRs: HIR, MIR and LIR. Then layout and emit turn
LIR into yaYUL text. This doc describes each IR as it is at the end of phase 0: what it holds,
what checks it, and how it's meant to grow. [architecture.md](architecture.md) sections 4 and 5
are the target. The last section lists where phase 0 differs from it. Those are the
simplifications to accept, or not, at checkpoint A.

```
source ─► tokens ─► AST ─► HIR ─► MIR ─► LIR ─► Layout ─► yaYUL text
          lexer    parser  resolve  mir_build  lower   layout   emit
                                     analysis (recursion)
```

`compiler::compile()` in `crates/compiler/src/lib.rs` runs the whole pipeline, top to bottom,
in one function. Every pass is a plain function. It takes the layer before it by reference,
returns a new value, and reports diagnostics into the `Diagnostics` sink as it goes. No pass changes an earlier layer.

- **Errors stop at phase boundaries.** Every file is parsed, and the build stops if any of them
  had errors. Then everything is resolved, and the build stops if that found errors. Then the
  analyses run over MIR, and the backend runs only if they found nothing. Diagnostics are sorted
  by file and position before they're printed.
- **Each layer is verified as it's built**, in debug builds and so in every test; release builds
  skip it. A verifier returns every broken invariant it finds, each a `VerifyError` naming the
  layer, body and (in MIR) block, and any at all is a compiler bug: the pipeline panics with
  `compiler bug:` and the list. `compiler::verify::tests` breaks each invariant on purpose.
- **Every layer can be dumped:** `moonshot build file.moon --dump=hir|mir|lir`. If an analysis
  fails, MIR still exists, so `--dump=mir` prints it before the errors; that's how to debug an
  analysis. HIR isn't kept when resolution reports errors. The dumps include the stdlib's subs
  (`$tests::exit_with`). They are the snapshot tests in `crates/compiler/tests/dump.rs`.

The conventions are the ones in architecture.md section 5.1:
- Arenas with typed `u32` ids (`IndexVec<FnId, Function>`, `define_id!` in `syntax::index`),
  never `Rc` graphs.
- Names are interned as `Symbol`, and types as `TyId`. `compiler::types` has `Ty::Int`, written
  `int`, plus `Unit` (a call that returns nothing) and `Error` (an expression that failed to
  resolve, whose error is already reported). These three have fixed ids: `TyId::UNIT`,
  `TyId::ERROR` and `TyId::INT`.
- Every node has a `Span { file, lo, hi }`.

A `Compilation` owns the source map, the interner, the type table, the diagnostics and each
layer once it's built.

The example in every section is this program:

```
state main () [] {
    let a: int = 1;
    $tests::exit_with(value: twice(n: a + 2));
}

sub twice(n: int) -> int {
    return n + n;
}
```

---

## HIR: names and types (`compiler::hir`)

HIR is the source with its meaning attached. Every name is resolved to an id, and every
expression has its type. HIR keeps the shape of the source, with nested expressions and
statements, so an error about the program can point at what the programmer wrote.

```rust
struct Hir { fns: IndexVec<FnId, Function>, main: FnId }
struct Function {
    kind: FnKind,                         // State | Sub
    module: Option<Symbol>,               // `$tests` for the stdlib, None for the program
    name: Symbol,
    param_count: u32,                     // they are the first locals; params() lists them
    ret: TyId,                            // Unit for a state, or a sub with no return type
    locals: IndexVec<LocalId, Local>,     // Local { name, ty, kind: Param | Let, span }
    body: Vec<Stmt>,
    span: Span, end: Span,                // the function's name, and its closing brace
}
enum StmtKind { Let { local, init }, Expr(Expr), Return(Option<Expr>), Asm { op: agc::Op, operand } }
struct Expr { kind: ExprKind, ty: TyId, span: Span }   // Unit for a call with no value
enum ExprKind {
    Int(i16), Local(LocalId),
    Call { callee: FnId, args: Vec<Arg> },          // Arg { param: ParamIdx, value: Expr }, in source order
    Binary { op: BinOp, lhs, rhs },
    Error(ErrorReported),                            // stands in for a reported error; never verified
}
```

**Built by** `resolve`, in two passes:
- The first declares every function in every module, including the stdlib, which is parsed as
  the module `$tests`.
- The second resolves the bodies. A `let` resolves its initialiser before it binds its name, so
  `let a: int = a + 1;` shadows an outer `a`. Named arguments are matched to parameters here,
  so later layers never see argument names.

Everything wrong with a program's names and types is reported in this pass, as many errors as
there are in one run. That covers:
- unknown names, subs, modules and types;
- missing, duplicate and unknown arguments, and calls to states;
- missing returns, and literal ranges;
- `@asm` operand kinds.

The codes are in [diagnostics.md](diagnostics.md).

**The verifier** runs only on HIR with no errors, so it rejects any `Error` node left behind. It
checks:
- the main function exists;
- parameter *i* is local *i*, of kind `Param`;
- every use of a local has the local's type, and every `let` matches its initialiser;
- calls have the callee's arity, no duplicate arguments, and argument types that match;
- binary operands have matching types;
- `return` matches the return type, and a function with a return type has a `return`;
- `@asm` names only its own function's locals.

**Dump:**
```
fn0: state main()  // main
    let l0 a: int = 1
    fn2 $tests::exit_with(value: fn1 twice(n: (l0 + 2)))
fn1: sub twice(l0 n: int) -> int
    return (l0 + l0)
```

**How it grows.** Phase 1 adds the types in architecture.md 5.3, `var`, `if`, `match`, `for`,
`while`, conversions, and the module system with `use`, all resolved here. The program model
(5.4) is built beside HIR from phase 3, when states and jobs mean something.

---

## MIR: one CFG per body (`compiler::mir`)

MIR makes the language's meaning explicit. Each function is a `Body`, with its own `BodyId`: a
control-flow graph of basic blocks over typed slots. Expressions are flattened into statements on slots and
constants, and arguments are in parameter order. Every analysis is a graph problem on MIR.

```rust
struct Mir {
    bodies: IndexVec<BodyId, Body>,
    body_of: IndexVec<FnId, BodyId>,                  // the body of each HIR function
    main: BodyId,
}
struct Body {
    kind: BodyKind,                                   // State | Sub; tasks, verbs and initialisers later
    origin: Option<FnId>,                             // the HIR function it is the code of; None for bodies the compiler makes
    name: Symbol, ret: TyId,                          // name interned once, as `$module::name`; ret Unit when it returns nothing
    param_count: u32,                                 // they are the first slots
    slots: IndexVec<SlotId, SlotDecl>,                // SlotDecl { ty, kind: Param(name) | Local(name) | Temp, span }
    blocks: IndexVec<BlockId, Block>,                 // bb0 is the entry
    span: Span,
}
struct Block { stmts: Vec<Stmt>, term: Terminator }
enum Stmt {
    Assign { dst: SlotId, rv: Rvalue, span },
    Call   { dst: Option<SlotId>, callee: BodyId, args: Vec<Operand>, span },   // args in parameter order
    Asm    { op: agc::Op, operand: AsmOperand, span },                        // None | Label | Slot
}
enum Rvalue { Use(Operand), Binary { op: BinOp, mode: ArithMode, l: Operand, r: Operand } }
enum ArithMode { Wrap }                     // Checked and Saturate come in phase 1
enum Operand { Slot(SlotId), Const(i16) }
enum Terminator {
    Return { value: Option<Operand>, span },  // subs only
    Done { span },                            // states only: the job ends, and today the program
    Unreachable,
}
```

**Built by** `mir_build`, which can't fail. Everything it could reject was rejected in HIR.
- Each `let` gets a slot, and each intermediate value gets a temp.
- Arguments are evaluated in source order before the call, whatever order the parameters are
  declared in. A computed argument goes into a temp first. A local or a constant is passed
  as it is.
- A `return` ends its block, and is `Done` in a state. The code after it goes into a new block
  that nothing reaches. That keeps the CFG well formed without a special case for dead code.
- Falling off the end of a body returns, or is `Done`, with the closing brace as its span.

**The analyses** read MIR and return diagnostics or facts, and never change it. There's one
today. `analysis::check_recursion` builds the call graph and reports a cycle for each back edge
of a depth-first search (E0401). Each cycle has a label at every call in it, on the first call
from each caller to each callee.

**The verifier** checks:
- every slot and block an operand names exists, parameters are the first slots, and they're
  never assigned;
- constants fit in a word;
- types: an assignment's operands have the type of its slot, a call's arguments have the types
  of the callee's parameters, and its result slot has the callee's return type;
- each `return` matches the body's return type;
- only subs `return`, and only states are `Done`.

**Dump** of `main`, showing a call:
```
body0: state main()  // main
    s0: int  // let a
    s1: int  // temp
    s2: int  // temp
  bb0:
    s0 = 1
    s1 = add.wrap s0, 2
    s2 = call body1 twice(s1)
    call body2 $tests::exit_with(s2)
    done
```

**How it grows.** This is the layer most of the later phases extend, as architecture.md 5.5
sketches. The shape stays the same: new statements, rvalues and terminators, not new layers.
- **Phase 1:** `Check`, the other `ArithMode`s, `Unary`, `Convert`, records and options, and the
  `Goto`, `Branch` and `Match` terminators. `Facts` (5.6) arrive with range analysis.
- **Phase 2:** `Callee` replaces `BodyId` in calls, for runtime routines.
- **Phase 3:** `GotoState`, `Yield(Plain)`, and `Value` slots. `Done` keeps its meaning.
- **Phase 4:** `Start`, `Schedule`, `Output`, `Yield(At)`, and `Shared` slots.
- **Phase 6:** `Intrinsic`, which lowers to the interpreter.
- **Phase 7:** `ProgramChange` and `Yield(Flash)`.

---

## LIR: AGC instructions (`compiler::lir`)

LIR makes cost explicit. It's a list of real AGC instructions per body instance, each with its
cost in MCT from `agc::isa`. It's still symbolic: operands are slots and labels, not addresses.
Lowering (`compiler::lower`) is the only pass that knows which instructions the language
becomes.

```rust
struct Lir { instances: IndexVec<InstanceId, LirBody>, start: Vec<Item>, consts: IndexVec<ConstId, i16> }
struct LirBody { body: BodyId, kind: FnKind, name: Symbol, frame: Frame, items: Vec<Item>, span: Span }
struct Frame { header: Option<CallHeader>, slots: IndexVec<SlotId, FrameSlotInfo> }   // header in subs only
struct CallHeader { ret_words: u8 }                         // 0 for a sub that returns nothing
struct FrameSlotInfo { words: u8, what: SlotUse }           // SlotUse: Param(name) | Local(name) | Temp
enum Item { Label(Label), Insn { op: agc::Op, operand: Operand, span: Option<Span> } }
enum Label { Entry(InstanceId), Start(StartLabel) }       // StartLabel::Main = SYSMAIN, ::Exit = SYSEXIT
enum Operand {
    None,
    Slot(SlotRef),          // SlotRef { instance: InstanceId, slot: FrameSlot }
    Label(Label),
    Const(ConstId),         // a word in the constant pool, in fixed memory
    Extern(String),         // a runtime symbol named by @asm: ASSRTVAL, EXIT
}
enum FrameSlot { ReturnAddress, ReturnValue, Mir(SlotId) }   // the first two need a call header
```

**Bodies and instances.** A MIR body is the code of one function, or later of a task, verb or
initialiser. An LIR instance is a body's code for one context: from phase 4, a sub called from a
job and from an interrupt has two instances, each with its own workspace. Today there's one
body per function and one instance per body, and `Mir.body_of` and the lowering map between
them, so nothing else assumes the ids are equal.

**The calling convention** has no stack, since the AGC has none. Each body has one static
workspace in erasable memory. For a sub, that's its call header (the return address, then
the return value if it has one), then its MIR slots, parameters first. That's why recursion is an error. A state is never called, so its
workspace is just its slots. Lowering sizes each part by its type, so LIR stands alone: emit
reads only LIR and the layout, never MIR.
- **A call** stores each argument straight into the callee's parameter slots, then does
  `TC entry`. A result is copied out of the callee's return-value slot.
- **A sub's prologue** saves the return address: `EXTEND; QXCH ra`.
- **A return** puts its value in `rv`, restores Q with `EXTEND; QXCH ra`, and does `RETURN`.
- **`Done`** is `TC SYSEXIT`. The start code enters `main` with `TC` at `SYSMAIN`. Phase 3
  replaces both with the Executive and the commit.

There's no register allocation (architecture.md section 7). The accumulator holds one value
between two instructions, and never across a statement. Constants are read with `CAF` from the
pool, and erasable with `CAE`.

**The verifier** checks:
- each operand is the kind its op takes (`agc::isa` says which: none, erasable, fixed or code),
  except `Extern`, which any op with an operand accepts, because the runtime's symbols have no
  declared kinds yet;
- every slot exists in the frame of the body it names, only subs have a call header, and
  `rv` exists only when the sub returns a value;
- every label and constant exists;
- each body starts with its entry label.

**Dump** of `main`. Each body's header gives its frame size in words, and the sum of its instructions'
costs. `EXTEND` is shown with the instruction it prefixes, and counted in its cost.
```
i0: state main  // body0, frame: 3 words, straight through: 27 MCT
  i0:
    CAF k0
    XCH i0.s0
    CAF k1
    XCH i0.s1
    CAE i0.s0
    ADS i0.s1
    CAE i0.s1
    XCH i1.s0
    TC i1
    CAE i1.rv
    XCH i0.s2
    CAE i0.s2
    XCH i2.s0
    TC i2
    TC SYSEXIT
```
"Straight through" counts every instruction once, dead ones too, and not the callees. It's a
sanity check, not a timing bound.

**How it grows.** Following architecture.md 5.7, in phase order:
- **Phase 1:** branches. `LirBody` takes MIR's blocks, each with a label and its instructions,
  rather than staying one flat list. WCET, peephole and the inhibit markers all need the CFG,
  and keeping MIR's blocks is cheaper than rebuilding it from labels.
- **Phase 2:** `Data`, and operands for channels and registers from the runtime interface.
- **Phase 3:** `CheckpointMark`.
- **Phase 4:** `InhibitBegin`/`InhibitEnd`. A body gets one instance per context it runs in.
- **Phase 5:** WCET, as a pass over the blocks, built on the same per-instruction costs.
- **Phase 6:** `Interp`, for interpretive regions.

---

## Layout and emit (`compiler::layout`, `compiler::emit`)

**Layout** makes LIR concrete. Today it's a name for every body's entry (`S` or `F` and seven
hex digits of the id, for states and subs), every workspace (`W…`), and the offset of every
frame slot in its workspace, a running sum of the words before it. There's no overlay: every workspace has its own erasable words. Later phases add,
following architecture.md 5.8:
- simple bank placement in phase 2;
- restart tables in phase 3;
- noun tables in phase 7;
- the interference graph, overlay and full bank placement in phase 8.

**Emit** prints yaYUL text into the program template (`crates/compiler/src/program.agc.in`) with
`format!`. The template includes the Luminary runtime (`$runtime/runtime.agc`) and supplies what a
program must (docs/runtime.md section 3); emit fills in:
- The workspaces as `ERASE` lines (`ERASE +N` for a slot of more than one word), each commented
  with its slot and offset (`# PARAMETER 'n' (+2)`).
- Each body, with its source line as a comment before the first instruction from that line.
- The start code (`SYSMAIN`, `SYSEXIT`).
- The constant pool (`CONSTS`).

Emit is the only place that knows yaYUL's syntax. It doesn't run yaYUL: the CLI and the
harness do, in a directory where `runtime/` links to the runtime. Reading the listing back, to
map addresses to spans, comes later.

---

## Where phase 0 differs from architecture.md

Each of these is the smallest form that carries today's features. They're proposed deferrals,
and checkpoint A is where to accept them or adopt the full form now. Section 13 says the shapes
are fixed there.

| architecture.md | Phase 0 | Becomes the sketch when |
|---|---|---|
| `ProgramModel` (5.4) | None. `Hir.main` stands in for the one program, its one job and its start state | Phase 3 |
| States end in `GotoState` or `Done`, and are entered by the Executive | `Done` is `TC SYSEXIT`. `main` is entered with `TC` from `SYSMAIN` | Phase 3 |
| `LabelId` | A `Label` enum: entries, and the start code (`Lir.start`), which has no body | Phase 1's branches need labels inside a body |
| `Callee` (sub, runtime routine, intrinsic) | `BodyId`. The stdlib is moonshot source with `@asm` | Phase 2's `interface.moon` adds runtime routines |
| `Stmt::Asm { block: AsmId }` | One instruction per `@asm`, inline in the statement | Phase 2's multi-instruction `@asm` blocks, with their checks |
| `Operand::Channel`, `Register` | `Operand::Extern(String)` for the runtime symbols `@asm` names, with no kind check | Phase 2, when the runtime interface declares them |
| `ArithMode::{Checked, Saturate, Wrap}` | Only `Wrap`, which is today's behaviour | Phase 1's checks |
| `Goto`, `Branch` and the other terminators | Only `Return`, `Done` and `Unreachable` | Phase 1's control flow, and phases 3 to 7 |
| Constants as typed values | `i16`, in MIR's `Operand::Const` and LIR's pool. This can't hold -0, double words or a scale | Phase 1, before fixed-point types. They become typed values: words with their `TyId` |
| `moonshot dump --hir/--mir/--lir/--layout` | `moonshot build --dump=hir\|mir\|lir`, as implementation-plan.md 0b says. No layout dump | The memory report (phase 8) |
| `Insn { span: Span }` | `Option<Span>`, since the start code has no source | — |
| Emit runs yaYUL and reads the listing (section 7) | Emit stops at text, and the runtime comes from a template | Phase 2 |
