# The compiler's IRs

The compiler lowers a program through three IRs: HIR, MIR and LIR. Then layout and emit turn
LIR into yaYUL text. This doc describes each IR as it is: what it holds,
what checks it, and how it's meant to grow. It was written at the end of phase 0 and updated for phase 1's control flow (step 1a). [architecture.md](architecture.md) sections 4 and 5
are the target. The last section lists where the code differs from it. Those are the
simplifications to accept, or not, at checkpoint A.

```
source ─► tokens ─► AST ─► HIR ─► HIR ─► MIR ─► LIR ─► Layout ─► yaYUL text
          lexer    parser  resolve typeck mir_build  lower   layout   emit
                                            analyses (recursion, ranges, once,
                                            requests, roots, writers, yields)
```

`compiler::compile()` in `crates/compiler/src/lib.rs` runs the whole pipeline, top to bottom,
in one function. Every pass is a plain function. It takes the layer before it by reference,
returns a new value, and reports diagnostics into the `Diagnostics` sink as it goes. No pass changes an earlier layer, but `typeck`, which fills in the HIR `resolve` made.

- **Errors stop at phase boundaries.** Every file is parsed, and the build stops if any of them
  had errors. Then everything is resolved and type-checked, and the build stops if that found errors. Then the
  analyses run over MIR, and the backend runs only if they found nothing: the roots are found
  first, and a `var` with two writers (E0905) stops the build before yields and lowering. Diagnostics are sorted
  by file and position before they're printed.
- **Each layer is verified as it's built**, in debug builds and so in every test; release builds
  skip it. A verifier returns every broken invariant it finds, each a `VerifyError` naming the
  layer, body and (in MIR) block, and any at all is a compiler bug: the pipeline panics with
  `compiler bug:` and the list. `compiler::verify::tests` breaks each invariant on purpose.
- **Every layer can be dumped:** `moonshot build file.moon --dump=hir|mir|lir`. If an analysis
  fails, MIR still exists, so `--dump=mir` prints it before the errors; that's how to debug an
  analysis. HIR isn't kept when resolution or type checking reports errors. The dumps include the stdlib's subs
  (`$tests::exit_with`). They are the snapshot tests in `crates/compiler/tests/dump.rs`.

The conventions are the ones in architecture.md section 5.1:
- Arenas with typed `u32` ids (`IndexVec<FnId, Function>`, `define_id!` in `syntax::index`),
  never `Rc` graphs.
- Names are interned as `Symbol`, and types as `TyId`. `compiler::types` has `Ty::Bool` and
  `Ty::Num` (`sp<Bk>` and `dp<Bk>`; `int` is `sp<B14>`) and `Ty::Enum(EnumId)`, whose
  `EnumDef` (its name and variants, `IndexVec<VariantIdx, Symbol>`) is in `Types`, plus `Ty::Record(RecordId)`,
  `Ty::Option(TyId)` of its payload (see "Options" under MIR), `Ty::Vec(TyId)` of three
  numbers of its component type (`Component` is 0, 1 or 2), `Ty::Job` (a job's handle, one word,
  its row in the job table), `Unit` (a call that returns
  nothing), `Error` (an expression that failed to resolve, whose error is already reported) and
  `Unknown` (not type-checked yet). Six have fixed ids: `TyId::UNIT`, `TyId::ERROR`,
  `TyId::INT`, `TyId::BOOL`, `TyId::UNKNOWN` and `TyId::JOB`.
- Every HIR node, MIR statement and terminator has a `Span { file, lo, hi }`. A MIR block has
  none of its own: its statements and terminator carry them, and so does every LIR instruction.

A `Compilation` owns the source map, the interner, the type table, the diagnostics and each
layer once it's built.

The example in every section is this program:

```
state main () {
    let a: int = 1;
    $tests::exit_with(value: twice(n: a + 2));
    done;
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
struct Hir { modules: IndexVec<ModuleId, Module>, fns: IndexVec<FnId, Function>, consts: IndexVec<ConstDefId, ConstDef>,
             globals: IndexVec<GlobalId, Global>, jobs: IndexVec<JobId, Job>, main: JobId }
struct Job { name: Symbol, module: ModuleId, start: FnId, priority: HeaderValue, on_error: Option<HeaderValue>, span: Span }
                                                  // `main` is MAIN, from the prelude (<stdlib>/job.moon), the job a fresh start
                                                  // starts; HeaderValue { ty, value: Expr },
                                                  // which typeck checks against the field's type (`int in 1 .. 31`, `OnError`);
                                                  // Job::on_error() is Abort when the header leaves it out
struct ConstDef { name: Symbol, ty: TyId, value: Expr, span: Span } // each after the ones it names; typeck folds value to a Num or Bool
struct Global { name: Symbol, ty: TyId, value: Expr, span: Span }  // a module-level `var`: value as a const's, folded the same way
struct Module { name: ModuleName, file: FileId }   // ModuleName: Entry (at ModuleId::ENTRY) | Named(`$tests`)
struct Function {
    kind: FnKind,                         // State | Sub
    module: ModuleId,                     // resolve looks names up by (ModuleId, Symbol)
    name: Symbol,
    param_count: u32,                     // they are the first locals; params() lists them
    effect: Effect,                       // Once if the signature says `once` (a state is Repeatable)
    ret: TyId,                            // Unit for a state, or a sub with no return type
    locals: IndexVec<LocalId, Local>,     // Local { name, ty, kind: Param | Let | Var | For | Bound, span }
    body: Block,                          // Block { stmts: Vec<Stmt>, end: Span }: end is the closing brace
    owner: Option<JobId>,                 // the job whose block it's in, or whose state it's an arm of
    span: Span,                           // the function's name
}
enum StmtKind {
    Let { local, init }, Expr(Expr),
    Assign { target: Expr, value },                                // target a `var`, or a field of one, however deep;
                                                                   // or a module-level `var` (a Global), whole
    If { cond, then: Block, else_: Option<Block> },
    For { local, lo: i16, hi: i16, body: Block },                 // both ends included, lo <= hi
    While { cond, bound: u16, body: Block, else_: Option<Block> }, // else_ runs if the bound runs out
    Match { scrutinee: Expr, arms: Vec<Arm<Block>> },               // a `match` statement; an expression arm is a one-statement block
    Return(Option<Expr>), Done,                                    // Return only in subs, Done only in states
    Goto { state: FnId, args: Vec<Arg>, else_, then },             // states only; `..` and `wait(for: d)`'s `now + d` are resolved away
    GotoRuntime { state: RuntimeState, alarm: AlarmCode },         // states only: `goto abort(alarm: c)` or `goto restart(alarm: c)`
    GotoTest(TestEnd),                                             // states only: `goto $tests::pass` or `goto $tests::fail(code: n)`
    Asm { op: agc::Op, operand, effect: Effect },                 // effect: `@asm(effect: repeatable)`, else Once
}
// `commit f(…)` and `commit { … }` leave no node: resolve checks them (E0410, E0411, W0005) and
// resolves a `commit` call as the call, and a `commit` block's statements into the block it's in,
// with its names scoped to it. A `once` sub's dump header ends `once`: `fn1: sub fire(l0 n: int) once`.
struct Expr { kind: ExprKind, ty: TyId, span: Span }   // Unit for a call with no value; UNKNOWN until typeck
enum ExprKind {
    Num(Fixed), Bool(bool), Local(LocalId),         // Num: a literal rounded to its type
    Global(GlobalId),                               // a module-level `var`'s value, or as an assignment's target the variable
    Job(JobId),                                     // a job's name as a value: its handle, a `Job`
    Program(ProgramId),                             // a program's name as a value: its handle, a `Program`
    Request { request: Start | Stop | Disarm | Select, target },  // `$core::start(J)`, `stop(J)`, `disarm(T)`, `select(P)`: Unit; the caller's next save applies it
    Variant { of: EnumId, variant: VariantIdx },     // `Phase::Braking`
    Field { base, field: FieldIdx },              // `a.f`: base a record
    Record { of: RecordId, fields: Vec<FieldValue> }, // `R { f: e, … }`: FieldValue { field, value }, each field once, in source order
    Some(value), None,                              // an `Option`: Some's value has the payload type, None is typed by typeck
    Component { base, component: Component },       // `v[1]`: base a vec, the index a constant
    Vector(Box<[Expr; 3]>),                         // `[a, b, c]`: each of the vec's component type
    Match { scrutinee, arms: Vec<Arm<Expr>> },       // a `match` with a value; every arm has its type
    Call { callee: FnId, args: Vec<Arg> },          // Arg { param: ParamIdx, value: Expr }, in source order
    Unary { op: UnOp, operand },                    // `-` and abs on numbers, `not` on bool
    Binary { op: ArithOp, mode: ArithMode, lhs, rhs }, // + -: both sides and the result one number type
    Mul { lhs, rhs },                               // a dp at the sum of the scales; one side an sp
    Div { lhs, rhs, guard: Guard },                 // an sp divisor; the quotient's scale from its place
    Convert { operand, kind: Widen | Narrow(Guard) }, // implicit widenings, and `as`
    Compare { op: CmpOp, lhs, rhs },                // both sides one type, the result bool
    Logic { op: LogicOp, lhs, rhs },                // and, or: the right side only when it decides
    SetRaw { slot: u8, value },                     // $tests::set_raw: a number's words to TESTWn..
    Literal(Literal), As { operand, to: TyId, guard }, // only between resolve and typeck
    Const(ConstDefId),                              // a `const`'s value: typeck copies it in, so also only before typeck
    FieldName { base, name: Symbol, span },      // `a.f` before typeck knows base's record
    Index { base, index },                          // `v[i]` before typeck folds i to a Component
    Error(ErrorReported),                            // stands in for a reported error; never verified
}
```

**Built by** `resolve`, in passes, then filled in by `typeck`:
- The first declares every name in every module, including the stdlib, which is parsed as the
  module `$tests`: subs, states, `type` and `const` items share one namespace per module.
- The second resolves every `type` item, each when first named, so module-level declarations
  are order-independent (semantics 2.1.1). An alias is the type it names, with no `TyId` of its
  own, so diagnostics print the type, not the alias. A cycle is E0121.
  `const` items are resolved the same way, each when first named (a cycle is E0124), and pushed
  to `Hir.consts` once their value is, so each comes after the ones it names. The value is a
  literal, `true` or `false`, another `const`, or minus a `const` (E0125): constant arithmetic is
  deferred. A name in a body that isn't a local and names a `const` is `ExprKind::Const`; an
  `int` one is an alarm code, checked against its literal as one written out would be (E0602).
- The third resolves the functions' parameter and return types, and the fourth their bodies. A `let` resolves its initialiser before it binds its name, so
  `let a: int = a + 1;` shadows an outer `a`. Named arguments are matched to parameters here,
  so later layers never see argument names. Written types become `TyId`s, but every
  expression's type, and a `let`'s without one, is left `TyId::UNKNOWN`. A literal stays as
  written (`ExprKind::Literal`), and an `as` unchecked (`ExprKind::As`). `saturate(e)` and
  `wrap(e)` leave no node of their own: they set the mode of `e`'s outermost `+` or `-`, or the
  guard of its division or `as`, which is `Checked` otherwise.
- `typeck` first checks each `const`'s value as a `let` of its type would be, so scales,
  units and conversions are checked by the same code, and folds it (a minus, a widening) to a
  `Num` or a `Bool`, which each `ExprKind::Const` becomes. It then walks each body in order, the
  one pass that changes an earlier layer. It checks
  each expression against the type its context expects, so an error points at the operand
  that's wrong (E0110). A literal takes its type from that context and becomes a `Num`, an
  implicit widening becomes a `Convert`, and so does an `as`. An `as` that doesn't change the
  number type is dropped; under `saturate`, its guard goes to a division directly inside it, so
  `saturate((a / d) as sp<B3>)` saturates the quotient.
- A record type item, `type R = { f: T, … }`, is a new type (`Ty::Record(RecordId)`), unlike an
  alias: two records with the same fields are different types. Its `RecordDef` lists the fields
  with their types and word offsets, in order. A field named twice is E0126, and a record that
  holds itself, directly or through another, is E0121, as for an alias. A literal names every
  field once (E0127 to E0130 for a field it doesn't have, one missing, one given twice, a type that
  isn't a record), and is `ExprKind::Record`. `a.f` resolves only `a`, as `FieldName`; `typeck`,
  knowing `a`'s type, makes it a `Field` or reports E0127 or E0130. An assignment's target is a
  `var` or a field of one, however nested (E0131 otherwise, E0111 for a `let`).
- `match` arms are `Arm { pattern, body, span }`, and a `Pattern` is `Wild`, `Bool(b)`,
  `Variant(EnumId, VariantIdx)`, `None` or `Some(Option<LocalId>)`. `resolve` turns `Enum::Variant`
  into a variant wherever a value or a pattern names it (E0122). `Some(x)` binds a new local of
  kind `Bound`, scoped to its arm, which can't be assigned (E0111); `Some(_)` binds nothing. A
  pattern inside `Some` other than a name or `_` is E0004 for now, and only `Some` takes one in
  parentheses (E0703). `None` and `Some(e)` are values too: `Some` is a builtin call with one
  unnamed argument, and `None`, when no local is named that, is `ExprKind::None`.
  `typeck` types `None` from its place, as a literal is (`Hint::Option`), and E0132 where nothing
  says what it's an `Option` of; `Some(e)` converts `e` to the payload when the place is an
  `Option`, and otherwise is an `Option` of `e`'s type. In a value `match`, a `None` arm takes the
  other arms' type, as a literal one does. An `Option` has no `==` (E0110): it's tested with
  `match`. Patterns are checked before the arm bodies, so a binding has its type in its body.
  `typeck` checks the patterns in `compiler::pattern`: each can match the scrutinee's type
  (E0703), each arm can be reached (E0702), and together they match every value (E0701, which
  lists what's missing). A value `match` has its first arm's type, and each arm converts to it
  implicitly (semantics 2.5); a literal arm takes the first non-literal arm's type instead, as
  it would from the other side of a `+`, or the place's when every arm is a literal. A block arm in a value
  `match` is E0004 until blocks have tail values.
- `vec<T>` is three `T`s, where `T` is a number type (E0115 otherwise); `[a, b, c]` is a
  `Vector` (E0135 for any other count) and `v[i]` an `Index`, which `typeck` makes a `Component`
  once `i` folds to a constant 0, 1 or 2 (E0133; E0134 when `v` isn't a vec). A component can be
  assigned, as a field can. A literal's components share one unit and take their common type,
  each widened to it. On a `vec`, `+`, `-`, unary `-`, multiplying by a number (a `vec<dp>`),
  dividing by a number and `as` work component by component, with the same rules as on one
  number; both sides of `+` and `-` are vecs or neither is (E0110). MIR splits them into one
  statement a component, so a `vec<dp>` product or quotient by a `dp` is three interpretive
  regions. `abs` of a vec is its length (`Rvalue::Length`), and `unit(v)` its direction
  (`Rvalue::Direction`), both on the whole vector. Not yet: `==`, a vec times a vec,
  dividing by a vec (E0110), and an index that isn't a constant, which waits for ranged types.
- A job's name, where a value is wanted, is `ExprKind::Job`, of type `Job`. Only a `const`, a
  `let`, a parameter or an argument holds one: a `var`, a record field, an `Option`'s payload or a
  comparison of handles is E0903. `$core::start(J)`, `$core::stop(J)`, `$core::disarm(T)` and `$core::select(P)` are
  `ExprKind::Request`, a `Unit` expression. A `program` is a `hir::Program` (`Hir.programs`, by
  `ProgramId`): its number, its `abort`, `P00` when the header names none, and the jobs and tasks
  it lists; `P00` is the prelude's.
- A module-level `var` is a `Global`, resolved after the `const`s: its first value is what a
  `const`'s may be, an enum variant, or a record, `vec`, `Some` or `None` built of such values (E0125), and
  `typeck` folds each part the same way. A name in a body that isn't a local and names one is `ExprKind::Global`, which an
  assignment can target as a whole. A state's `requires` can't read one or make a request,
  itself or through a sub it calls (E0810).

Everything wrong with a program's names and types is reported by these two, as many errors as
there are in one run: `typeck` runs on HIR whose names failed too, passing over the `Error`
nodes. `resolve` reports:
- unknown names, subs, modules and types;
- missing, duplicate and unknown arguments, and calls to states;
- assigning (or writing with `@asm`) anything but a `var` (E0111);
- `return` in a state and `done` in a sub, literal `for` ranges with `lo <= hi`, and `while`
  bounds;
- `@asm` operand kinds;
- a `saturate` or `wrap` around something it can't handle (E0601): `wrap` of a division or an
  `as`, or either of a call, a name or an operation that always fits.

and `typeck`:
- type mismatches, and implicit conversions that would lose range;
- literals that don't fit their type, or that need one;
- scales out of range, and the operations not supported yet (`abs` of a `vec`);
- a `return` that doesn't match the return type, and values used from subs that return none.

Whether a body can reach its end without `return` or `done` (E0207, E0503) is a question about
paths, so MIR answers it.

The codes are in [diagnostics.md](diagnostics.md).

**The verifier** runs only on HIR with no errors, so it rejects any `Error` node left behind. It
checks:
- the main function exists, and `MAIN` is a job in the entry module;
- each `const`'s and module-level `var`'s value is folded to a `Num` or `Bool` of its type;
- parameter *i* is local *i*, of kind `Param`, and no other local is;
- every use of a local has the local's type; a `let` names a `Let` or `Var` local and matches
  its initialiser, an assignment names a `Var`, and a `for` names a `For`;
- a field is one its base's record has, with that field's type, and a record literal gives each
  field of its record once, with its type; a component is of a vec of its type, and a vec
  literal has the vec's component type; an assignment's target is a `Var` or a field or
  component of one, or a module-level `var` as a whole, with the value's type;
- a use of a module-level `var` has its type, a job's handle is a `Job`, and a request's operand
  is one;
- calls have the callee's arity, no duplicate arguments, and argument types that match;
- operands have the types their operator takes, component by component for a vec, and
  conditions are `bool`s;
- a variant has its enum's type and exists, a `match` has arms, each pattern can match the
  scrutinee's type, and a value `match`'s arms have its type;
- `return` matches the return type and appears only in subs, and `done` and `goto` only in
  states; a `goto` goes to a state, gives each of its parameters once with its type, and waits
  until a `time`;
- `@asm` names only its own function's locals, and writes only `var`s;
- no local or expression is left `UNKNOWN`, and no `Literal` or `As` is left.

Since `typeck` has already checked the program, these checks are a second opinion, not the
only one.

**Dump:**
```
fn0: state main()  // main
    let l0 a: int = 1
    fn2 $tests::exit_with(value: fn1 twice(n: (l0 + 2)))
    done
fn1: sub twice(l0 n: int) -> int
    return (l0 + l0)
```

**How it grows.** Phase 1 goes on with the types in architecture.md 5.3 (`sp`, `dp`, records,
options), `match`, conversions, and the module system with `use`, all resolved here. The program model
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
    jobs: IndexVec<JobId, Job>,                       // every job, as HIR numbers them: Job { name, priority: u16,
                                                      // on_error: OnError, start: BodyId }; analysis::roots picks those that run
    main: JobId,                                      // MAIN, the job a fresh start starts
    requires_checks: Vec<RequiresCheck>,
    globals: IndexVec<GlobalId, Global>,              // Global { name, ty, init: Const, span }: the module-level `var`s
}
struct Body {
    kind: BodyKind,                                   // State | Sub; tasks and verbs later
    origin: Option<FnId>,                             // the HIR function it is the code of; None for bodies the compiler makes
    name: Symbol, ret: TyId,                          // name interned once, as `$module::name`; ret Unit when it returns nothing
    owner: Option<JobId>,                             // the job whose block it's in, if it's in one
    arm_of: Option<ArmOf>,                            // for an arm, its `goto … then`: ArmOf { caller: FnId, state: BodyId, site: SiteIdx }
    effect: Effect,                                   // what the signature declares: Once for `sub f(…) once`
    param_count: u32,                                 // they are the first slots; a state's are what a restart keeps
    slots: IndexVec<SlotId, SlotDecl>,                // SlotDecl { ty, kind: Param(name) | Local(name) | Var(name) | Temp, span }
    blocks: IndexVec<BlockId, Block>,                 // bb0 is the entry
    loops: Vec<LoopBound>,                            // each for and while, innermost first (below)
    span: Span,
}
struct Block { stmts: Vec<Stmt>, term: Terminator }  // no span of its own
struct LoopBound { kind: LoopKind, head: BlockId, back: BlockId, back_edges: u32, span }   // back: the block whose goto head is
                                                      // the back edge; the head runs back_edges + 1 times each time the loop is entered
enum LoopKind { For { counter: SlotId, lo: i16, hi: i16 }, While { left: SlotId, bound: i16 } }   // hi - lo back edges; at most bound
enum Stmt {
    Assign { dst: Place, rv: Rvalue, span },       // a Use copies every word of a value, a record too
    Call   { dst: Option<SlotId>, callee: BodyId, args: Vec<Operand>, span },   // args in parameter order
    Asm    { op: agc::Op, operand: AsmOperand, effect: Effect, span },        // None | Runtime | Slot
    SetRaw { slot: u8, value: Operand, span },        // $tests::set_raw: the value's words into TESTWn on
    Fail   { check: Check, span },                    // a check failed: record its alarm (compiler::alarm)
    Alarm  { code: AlarmCode, span },                 // alarm(code): record it and go on, whatever the policy
    TestEnd { end: TestEnd, span },                   // $tests::pass or fail: into TESTEND; a `done` follows
    StoreGlobal { global: GlobalId, value: Operand, span },  // `G = value`: taking effect at the writer's next save, through its working copy where it has one
    Request { request: Start | Stop | Disarm | Select, target: Operand, span },  // into the root's request words, which its next save applies;
                                                      // not an action: a restart drops it, and the body's next run makes it again
}
enum Rvalue {
    Use(Operand), Neg(Operand), Abs(Operand),
    Binary { op: ArithOp, mode: ArithMode, l: Operand, r: Operand },   // + and -: one number type throughout
    Mul { l: Operand, r: Operand },                   // exact: a dp at the sum of the scales; not dp * dp
    Div { l: Operand, r: Operand, guard: Guard },     // an sp at the destination's scale; the divisor an sp
    Convert { value: Operand, guard: Option<Guard> }, // to the destination's type, towards zero; None widens
    Now,                                              // $clock::now(): the mission clock, a `time`
    Global(GlobalId),                                 // a module-level `var`'s value
}
enum ArithMode { Checked, Saturate, Wrap }            // what + and - do when the result doesn't fit
enum Guard { Checked, Saturate }                      // the same for a quotient or a narrowing; nothing wraps them
enum Operand { Slot(SlotId), Part(Part), Const(Const) }
enum Place { Slot(SlotId), Part(Part) }              // what an assignment writes
struct Part { slot: SlotId, word: u8, ty: TyId }      // a field, an Option's payload or tag, or one of those of one, `word` words into its slot
enum Const { Bool(bool), Num(agc::arith::Fixed), Enum(EnumId, VariantIdx), None(TyId), Job(JobId), Site(BodyId, SiteIdx) }
                                                      // a number is exact; a variant is its index; None(payload) only for
                                                      // an Option with a niche; a job its row, which lowering numbers;
                                                      // Site(state, s) what a `goto … then` saves in state's `$site`,
                                                      // a number lowering gives each site its root's live blocks save
enum Cond {
    Test(Operand),                                    // a bool: true is +1, false +0
    Compare { op: CmpOp, l: Operand, r: Operand },    // two numbers of one type, or two bools, enums or niche Options for == and !=
}
enum Terminator {
    Goto { target, span },
    Branch { cond: Cond, then: BlockId, else_: BlockId, span },
    Return { value: Option<Operand>, span },          // subs only
    GotoState { state: BodyId, args: Vec<Operand>, span },  // states only: save args into `state`'s
                                                      // parameters and enter it
    Exit { state: BodyId, site: Operand, blocks: Vec<BlockId>, span },  // states only: `exit` of `state` (the home,
                                                      // in an arm), on `$site`; blocks[i] only the goto into site i's arm
    GotoRuntime { state: RuntimeState, alarm: AlarmCode, span },  // states only: abort (a save into the abort state) or restart (BAILOUT)
    Done { span },                                    // states only: the job ends
    Unreachable { span },                             // no path gets here; span is where it would fall through
}
```

**Built by** `mir_build`. Everything about names and types was rejected in HIR; what it
reports is about paths.
- Each `let`, `var` and `for` counter gets a slot, and each intermediate value gets a temp.
- Arguments are evaluated in source order before the call, whatever order the parameters are
  declared in. A computed argument goes into a temp first. A local or a constant is passed
  as it is.
- A condition never becomes a value when it doesn't have to: `if`, `while` and the sides of
  `and`/`or` branch on it straight away (`Cond::Compare`), and `and`/`or` only evaluate their
  right side when it decides. A `bool` that is stored is materialised as +1 or +0 by a
  branch.
- `for i in lo..hi` (both ends included, `lo <= hi`) tests `i == hi` at the latch, before it
  steps, so it never computes `hi + 1` and can run to 16383.
- `while c bound N` keeps a temp counting down from N. When `c` still holds and the count is
  zero, the `else` block runs; without one, a `Fail { LoopBound }` records alarm 03005 and the
  loop is left (under `Abort` or `Restart`, the job never gets there).
- `check(c, alarm: code)` branches on `c`, and the false side is a `Fail { User(code) }` that
  rejoins: under continue, the program goes on after the check. `alarm(code)` is
  `Stmt::Alarm`, which records the code whatever the policy.
- `clamp(x, lo: a, hi: b)` evaluates all three, then compares and picks: the result is `a` if
  `x < a`, else `x`, and then `b` if that is above `b`. So when `a > b` at run time (constant
  ends out of order are E0603) the result is `b`. It goes through a temp when `b` reads the
  destination, which is written before `b` is compared.
- Operands of different number types are converted first: HIR marks each implicit conversion,
  and each becomes a `Convert` into a temp, so `+`, `-` and comparisons see one type. Widening a
  constant folds into a constant, since no bits are lost.
- A record is a slot of all its fields' words, laid out in order (`Types::new_record` gives
  each field its offset). A field is a `Part` of the slot it's in: reading `a.b.c` is the operand
  `Part { slot: a, word: offset of b + offset of c, ty }`, with no code, and `a.b = e` assigns
  to that place. A record literal is one `Use` into each field's part, nested literals flattened
  into the same record; its values are all evaluated, in the order written, before any is
  written, and it's built in a temp when a value reads the destination's slot (`v = V { x: v.y,
  y: v.x }`). A whole record is a `Use`, which lowering copies word by word (two at a time with
  `DCA`/`DXCH`), and that is also how one is passed to a sub and returned from it.
- **Options.** An `Option<T>` (`Types::option_layout`) is one of two layouts:
  - **A niche,** when `T` is an enum or a `bool`: the `Option` is `T`'s one word, a `Some` is the
    payload itself, and `None` is a word no `T` is: one past the last variant's index, or 2 for a
    `bool`. It costs no extra word, `None` is the constant `Const::None(T)`, and testing it is one
    `Compare { Eq }`, as for a variant.
  - **Tagged,** for any other `T`: `T`'s words, then a `bool` tag word that is true for `Some`.
    `Some(e)` writes the payload part and then the tag; `None` writes only the tag, leaving the
    payload as it was, since nothing reads it; a `match` tests the tag with `Cond::Test`.
  A number has no niche because every bit pattern of its words is a value: an `sp` uses all 15
  bits, and −0 is a value too (semantics 3.3), the same number as +0 but not a spare word.
  A record or a nested `Option` has none either, for now: it could borrow a field's, but that
  would make a field write change whether the whole is `None`. So `Option<int>` is 2 words,
  `Option<Phase>` 1, and `Option<Option<Phase>>` 2. `Some(x)` in a pattern copies the payload
  part into `x`'s slot, after its test, before the arm runs; a constant scrutinee goes in a temp
  first so its parts can be read.
- **Vecs.** A `vec<T>` is a slot of three `T`s, and `v[k]` the `Part` `k` × `T`'s words into
  it, like a field. MIR's only vec arithmetic is `Rvalue::VecArith`, the interpreter's
  whole-vector ops: a checked `+` or `-` of unranged `vec<dp>`s (`VAD`, `VSU`) and a `vec<dp>`
  times a `dp` (`VXSC`). Any other assignment whose value is a vec, other than a `Use` (and
  `dot` and `cross`), becomes one assignment per component (`Rvalue::map_operands` swaps each vec
  operand for its component's part), so `w = u - v` of `vec<sp>`s is three `-`s and a `vec<sp>`
  times `k` three `Mul`s. That is sound
  because two vec parts of one slot are the same words or none in common: a component's write
  never changes what a later component reads. A vec literal is a `Use` into each component's
  part, built in a temp when a component reads the destination, as for a record.
- A `match` evaluates its scrutinee once, then tests the arms in order, each with a
  `Compare { Eq }` against its pattern's constant, to its body or the next test; `_` needs no
  test. The last arm isn't tested either: typeck proved the `match` exhaustive, so what reaches
  it matches, and no reachable `Unreachable` is left for a value no arm takes. That assumes the
  scrutinee is a value of its type: an enum word is one of its variants' indices, and a niche
  `Option`'s is its payload's or the `None` word. Only `@asm` can make another word (there's no
  `as` into an enum, but an `@asm` writes a `var` of any type, unchecked), so a word that isn't
  one, from `@asm` or a fault, takes the last arm rather than an alarm. Phase 3, which brings in
  values from outside the program (erasables kept over a restart, I/O channels), must check that
  each enum or niche word it reads is a valid one. Every test runs
  before any arm, so a value `match` can assign straight into its destination even when an arm
  reads it. There's no `Terminator::Match` (architecture 5.5); see the table at the end.
- **States** (semantics 6.1). A state is its parameters: they are the first slots of its
  `Body`, as a sub's are, and nothing in the body writes them (E0111; the verifier checks it
  too). A restart keeps them and nothing else, so the body starts again from them. Locals are
  scratch. Range analysis knows a state's parameter, like a `var`, only by its type's range,
  but for an arm's parameter read in place (`Body.in_place`, semantics 6.7), which it knows by
  what the caller's slot held at the caller's `goto`s.
- **`goto S(a: x)`** is `Terminator::GotoState { state, args }`, with the arguments in
  `S`'s parameter order, evaluated in the old state, as for a call. `goto S(a: x, ..)` reached
  MIR as a `goto` that gives each other parameter as itself (resolve did that, and keeps `..` to
  the state it is in, E0808). `GotoState` and `Done` are the *checkpoints*: each ends the stretch after
  a committed action in which nothing may fail (semantics 6.4).
- **`goto abort(alarm: c)` and `goto restart(alarm: c)`** are `Terminator::GotoRuntime`, a
  `RuntimeState` and the code: the runtime's states (semantics 6.6), which every program can name
  and none can define (resolve, E0101). Neither takes arguments past the code or
  has a `requires`. Abort is a checkpoint like `GotoState`, since nothing after it runs again;
  restart is a failure, like a check (E0412 after a `commit`; `effects::Failure::Restart`).
- **`wait` and `wait_until`** (semantics 7) are HIR states from `<stdlib>/waits.moon`, added to
  the program when a `goto` names one (`hir::Function::wait`), so a program that doesn't wait is
  as it was. `wait(for: d)` gives its `due` `$clock::now() + d`, the sum wrapping (the clock
  does, every 2^28 cs), so the time is fixed when the `goto` is reached. Their bodies are two
  `@asm`s, `DCA` of the time and `TC SLEEPJOB`, which sleeps the job until then unless it has
  passed, and one `exit`. A restart while it sleeps runs the entry again, so it waits for what's
  left, and one after it woke goes straight on.
- **A `goto` of a state to itself** must be idempotent, since a restart during its save runs
  the save again: the save copies only what the old state staged. An argument that is the
  parameter it gives is left as itself, and lowering doesn't copy it. Any other argument that reads a parameter the save changes is first copied into a temp of its own, so
  the second run reads what the first did (tests/programs/restart/goto_swaps.moon). The verifier
  checks both.
- **Jobs and module-level `var`s** (semantics 8). Every HIR job becomes a `mir::Job`, with its
  `on_error`, and `Mir.main` is `MAIN`; which of them run is for `analysis::roots`. A job's name
  is the constant `Const::Job`, a program's `Const::Program`, and each `$core::` request a
  `Stmt::Request` on its operand.
  A read of a module-level `var` is `Rvalue::Global` into a slot, and an assignment to one a
  `Stmt::StoreGlobal`: MIR doesn't say which words they touch, since only lowering knows which
  root writes it. Its first value is `Global.init`, the constants of its parts, each at its word
  offset (the words none covers are +0).
- A `return` or `done` ends its block. The code after it goes into a new block that nothing
  reaches. That keeps the CFG well formed without a special case for dead code.
- Falling off the end of a body is a block ending in `Unreachable` at the closing brace. If
  that block is reachable, the body can reach its end without a `return` value (E0207) or a
  `done` (E0503): `Body::reachable` decides, on the graph alone: a constant condition doesn't
  make either side dead. A sub that returns nothing returns there instead.
- Then `Mir::coalesce_copies`: a temporary written once and read once, by a copy into another
  temporary later in its block (a record's field, mostly), is written there instead, if nothing
  between touches those words and its value doesn't read them. The temporary is left in no
  statement, and lowering gives it no frame words. Only temporaries: no other context, save or
  restart sees one part-written.

**The analyses** read MIR and return diagnostics or facts, and never change it.
`analysis::check_recursion` builds the call graph and reports a cycle for each back edge
of a depth-first search (E0401). Each cycle has a label at every call in it, on the first call
from each caller to each callee.

`analysis::effects` is the once rule (semantics 6.4). Effects aren't inferred: each `Body` carries
the `Effect` its signature declares (`Body::effect`, from `hir::Function::effect`; states are
repeatable), and an `Asm` the one it declares. `resolve` has already checked the call sites, on
HIR (E0410 for a missing `commit`, E0411 for a sub that commits but isn't `once`, W0004 and W0005);
`commit` itself leaves nothing in HIR or MIR. An *action* is an `Asm` that is `Once`, or a `Call`
to a `Once` body; a `StoreGlobal` or a `Request` isn't one, since the save commits it. `check_once` runs after range analysis and walks forward from each action in a
live block, over the live successors (a branch range analysis decided goes one way only), to the
end of the body: `Done` and `GotoState` in a state, `Return` in a sub. The first thing on the way
that can fail is E0412, at the action and at the failure. What can fail: a check range analysis
kept (any `Checked` guard on an operation, or a `Fail`), and a `Call` to a body that can fail,
which is a fixed point over the bodies (there's no recursion). A `goto`'s arguments
are statements before the terminator, so they're covered. Of the failures the same number of
branches away it names the first in the source, and each failure is reported once per body. In a
`once` sub the walk ends at its `return`; at the sub's caller the call is the action, and what
follows it is checked there.

`analysis::ranges::analyse` is range analysis (semantics 3.2): the interval each slot's value is
in at each point, from the types' ranges, the operations, and the conditions of the branches
taken, with no relation between slots. Once a block's entry has grown twice, a growing interval
jumps to the next of its slot's type's ends, its representation's, or zero (widening). It
returns `Facts`, a side table that lowering reads:
- `removed(body, point, check)`: the check `check` of the operation at `point` (a block and a
  statement index) can't fail, so it lowers as the unchecked operation;
- `live(body, block)` and `decided(body, block)`: blocks no path reaches aren't lowered, and a
  branch that always goes one way becomes a jump;
- `checks()`: every check with its outcome, `Removed(Proof)`, `Kept(Doubt)` or
  `AlwaysFails(Doubt)`, and the values that decided it. The build report reads these, and
  `analysis::ranges::warn_always_failing` warns of each that fails every time it runs (W0002).

What it proves holds whatever the error policy: it assumes a failed check goes on with the
saturated value, and knows parameters, call results and `var`s only by their types' ranges, so a
loop over a plain `int` `var` proves nothing, and one over a ranged `var` can. A read of a
module-level `var` is known only by its type's range too, since another job may have stored any
value of it.

`analysis::roots::check_requests` runs with the once rule, and walks each state from its entry,
collecting the requests with a constant operand that may have been made, a call counting as every
request its sub may make. A save that a stop and a start of the same job may both reach is E0904:
it applies stops before starts, so it would do only one.

`analysis::roots::Roots::find` finds the *roots* (proposal jobs-and-scheduler, 2.3), the jobs
that run, once the analyses above found nothing: `MAIN`, and each job a root's code names
(a `Const::Job` in a live block), whether or not the code gets to `$core::start`. `Roots.jobs`
lists them, `MAIN` first and the rest in declaration order: root *i* has row *i* + 1. For each
root it keeps the bodies its code reaches from its job's start, through calls and `goto`s in live
blocks (an arm only once a live block of the root saves the site of the `goto … then` it's an arm of), the roots it names,
which requests it makes, and the module-level `var`s it stores to. `check_writers` reports a `var`
two roots that can run together store to (E0905): roots in no program run with every root, and roots some program lists run together only if a program lists both. A job and a task never share a `var`. Its writers, `Roots::writers`, share its one working copy.

`analysis::yields::Yields::find` places the *yield points* (proposal jobs-and-scheduler, 2.4),
where a job gives way to a ready job of higher priority: each state's entry and each loop's head,
the head of each `Body.loops` entry whose back edge is in a live block. A program with one root has none. A root that
another root can restart (its `on_error` is `Restart`, or its code reaches a `goto restart`) has
no yield in a loop reached after an action before its save, nor in any loop of a sub called
there: a restart resumes every root from its last save, so a yield there would let the other root
run the action again. That's the once rule across roots. Each loop left without a yield is
W0008, and `Yields.quiet_loops` lists them for the build report.

**The verifier** checks:
- every slot and block an operand or terminator names exists;
- parameters are the first slots, and nothing writes them: no assignment, call result or `@asm`
  that writes its operand; a state's are written only by a `goto`'s save;
- a `Mul` has at most one `dp` and makes a `dp` at the sum of the scales, a `Div` has an `sp`
  divisor and result, a `Convert` is from a number to a number and has a guard when the
  destination doesn't hold every value of the source, and `SetRaw` stays within the test words;
- a `Part` is one of its slot's: a value of its type starts that many words into the slot's
  type (`Types::has_part`), so it's a field, a component, or one of those of one, and not just any words;
- types: an assignment's operands have the type of its slot and its operator takes them, a
  call's arguments have the types of the callee's parameters, and its result slot has the
  callee's return type; a `Test` is a `bool`, a `Compare`'s operands have one type and only
  `==` and `!=` compare `bool`s, enums and `Option`s with a niche; an enum constant is one of
  its variants, and a `None` constant is of an `Option` with a niche; `+` and `-` take operands of their result's type;
  arithmetic is on numbers, never a whole vec;
- each `return` matches the body's return type;
- a `goto` goes to a state, with an argument of each parameter's type; in a `goto` of a state
  to itself, no argument reads another parameter;
- `MAIN` is a job; a `Request`'s operand is a `Job`, and a `StoreGlobal`'s value and a
  `Global` read have the `var`'s type;
- only subs `return`, and only states are `Done`, `goto` or `exit`; an `exit` dispatches on an
  `int`, to blocks that are each only a `goto`, into a different arm;
- no reachable block ends in `Unreachable`.
- each loop is the shape MIR building gives it, which its bound rests on (`Body::check_loop`):
  its back edge goes to its head; its counter, a local or a temporary, is written only by its
  start, outside the loop, and its step of 1, inside; the step's one way in is the test that
  leaves the loop when the counter is done, and every way round passes it; and the back edges are
  `hi - lo` for a `for` (with `lo <= hi`), the bound for a `while`.

**Dump** of `main`, showing a call. A body with loops lists them after its blocks, innermost first:
`loop bb5: while, s3 from 4, 4 back edges from bb7`. bb1 is where `main` would fall off its end: nothing
reaches it.
```
body0: state main()  // main
    s0: int  // local a
    s1: int  // temp
    s2: int  // temp
  bb0:
    s0 = 1
    s2 = add.wrap s0, 2
    s1 = call body1 twice(s2)
    call body2 $tests::exit_with(s1)
    done
  bb1:
    unreachable
```
A call's result temp is made before its arguments' temps, so `s1` holds the call and `s2` the
sum.

**How it grows.** This is the layer most of the later phases extend, as architecture.md 5.5
sketches. The shape stays the same: new statements, rvalues and terminators, not new layers.
- **Phase 1:** records and options. `Facts` (5.6) arrived with range analysis, as a side table beside MIR.
- **Phase 2:** `Callee` replaces `BodyId` in calls, for runtime routines.
- **Phase 3:** `GotoState` and `Rvalue::Now`, which reads the clock. `Done`
  ends the job. A state's parameters are what a restart keeps, and a wait is a state of its own
  (docs/proposals/restart-model.md, docs/proposals/state-exits.md), so a body has no restart
  point but its entry.
- **Phase 4:** `Request` and `StoreGlobal`, and `Mir.globals` for module-level `var`s (in place
  of a `Shared` slot kind); then `Schedule` for tasks and `Output`.
- **Phase 6:** `Intrinsic`, which lowers to the interpreter.
- **Phase 7:** the DSKY's flashing wait (semantics 9.4, open). A program change is a
  `Request::Select` and a `done`, from phase 4.

---

## LIR: AGC instructions (`compiler::lir`)

LIR makes cost explicit. It's a list of real AGC instructions per body instance, each with its
cost in MCT from `agc::isa`. It's still symbolic: operands are slots and labels, not addresses.
Lowering (`compiler::lower`) is the only pass that knows which instructions the language
becomes.

```rust
struct Lir { instances: IndexVec<InstanceId, LirBody>, jobs: Vec<Job>, consts: IndexVec<ConstId, agc::arith::Words>,
             globals: IndexVec<GlobalId, Global> }
struct Job { name: Symbol, row: Row, priority: u16, on_error: hir::OnError,   // jobs in row order, MAIN's (Row::MAIN) first
             requests: Requests, resume: ResumeTable }                       // requests: which kinds (start, stop) its code makes
struct Global { name: Symbol, words: u8, init: ConstId, writer: Option<Row>, pad: Option<Vec<PadNumber>> } // a module-level var; init is PROGINIT's, empty for a pad var
struct ResumeTable(Vec<Label>);   // point 1 (Point::START) the job's start, then each state's entry; at most Point::MAX
struct LirBody { body: BodyId, row: Row, kind: BodyKind, name: Symbol, frame: Frame, items: Vec<Item>,
                 loops: Vec<LoopBound>, span: Span }
                                                            // row: the job whose copy of the body it is
struct LoopBound { head: Label, back_edges: u32 }             // MIR's, for each loop a live block goes round; head a Label::Block
struct Frame { header: Option<CallHeader>, slots: IndexVec<SlotId, FrameSlotInfo>, scratch: u8 }   // header in subs only
struct CallHeader { ret_words: u8 }                         // 0 for a sub that returns nothing
struct FrameSlotInfo { words: u8, what: SlotUse }           // SlotUse: Param(name) | Local(name) | Temp
enum Item {
    Label(Label),
    Insn { op: agc::Op, operand: Operand, span: Span },
    Data(agc::Word),                                              // a word in the code: the alarm code after `TC CHKFAIL`, `TC ALARM`,
                                                                  // `TC ABTSTAGE` or `TC BAILOUT`, a row after `TC SAVE`, `TC OWNWORD`,
                                                                  // `TC JOBSTART` or `TC JOBSTOP`
    Cadr(Label),                                                  // a word of an exit's table: the CADR of one site's save routine
}
enum Label {
    Entry(InstanceId), Block(InstanceId, BlockId),
    Local(InstanceId, u32),                                       // inside one statement's code: abs, a dp comparison

    Save(InstanceId, BlockId),                                    // the save routine of the goto ending a block of a state
    Checkpoint(InstanceId, BlockId),                              // the start of the goto or done ending a block of a state,
                                                                  // before its save: nothing jumps here; restart tests break here
}
enum Operand {
    None,
    Slot(SlotRef),          // SlotRef { instance: InstanceId, slot: FrameSlot, word: u8 }: a word of a slot, or the first of two
    Label(Label),
    Const(ConstId),         // one word or two in the constant pool, in fixed memory
    L,                      // the L register, for moving a product's lower word
    TestWord(u8),           // TESTW0 to TESTW15, which $tests::set_raw writes
    Runtime(agc::runtime::Symbol),   // a runtime symbol named by @asm: ASSRTVAL, EXIT; each is code or erasable
    Cadr(Label),            // CADR of a save routine, a fixed word in the CADRS pool, for `CAF` before `TC SAVE`
    ResumeWord(Row),        // a job's resume word, which only a save routine's `TS` writes
    Global { global: GlobalId, word: u8 },        // a var's word as its writer's saves committed it; what other jobs read
    WorkingCopy { global: GlobalId, word: u8 },   // the writer's working copy, which its code reads and writes
    Request { row: Row, request: Request, word: u8 },   // a job's request word of one kind: a bit a row, 14 a word
}
enum FrameSlot { ReturnAddress, ReturnValue, Mir(SlotId), Scratch }   // the first two need a call header

```

**Bodies and instances.** A MIR body is the code of one function, or later of a task or verb. An LIR instance is a body's code for one context. Each root (above: `MAIN` and
each job its code names) gets its own instance of each body in its `Roots.bodies`, each with its
own workspace and `LirBody.row`, by root and then by body, so a state or sub two jobs reach is
compiled twice and its code runs only in its own job. The exception is a sub two jobs reach that
nothing in it or what it calls yields, saves or captures, and whose code comes out the same in
each job: it has one instance, in `Context::Shared`, which every one of them calls. Its workspace
is in unswitched erasable, and it names only its own and other shared subs' words, so a
by-reference parameter is copied in (callers in different jobs pass different words). A restart test names a job's copy of a
module's state by the job, `ROD::shared.entry`; `MAIN`'s keeps the plain name. Later, a sub called
from an interrupt gets an instance for that context too. `Mir.body_of` and the lowering map
between bodies and instances, so nothing else assumes the ids are equal.

**The calling convention** has no stack, since the AGC has none. Each body has one static
workspace in erasable memory, which is why recursion is an error. For a sub, that's its call
header (the return address, then the return value if it has one), then its MIR slots,
parameters first. A state is never called, so its workspace starts with its slots, and its
parameters are what a restart keeps. Then come the scratch words its code needs, if any: a
division keeps its dividend and a constant divisor there. Lowering sizes each part by its type, so LIR stands alone: emit reads only LIR and the
layout, never MIR.
- **A call** stores each argument straight into the callee's parameter slots, then does
  `TC entry`. A result is copied out of the callee's return-value slot. A parameter the sub
  never writes, where every call of the instance passes the one place of a caller (a slot or a
  part of one, a record's field say), takes no words: the sub's code reads that place, and the
  call copies nothing (`lower::by_reference`). The caller is suspended for the call and no
  other context writes its workspace, so the place keeps its value until the return.
- **A sub's prologue** saves the return address: `EXTEND; QXCH ra`.
- **A return** puts its value in `rv`, restores Q with `EXTEND; QXCH ra`, and does `RETURN`.
- **A `goto`** (semantics 6.1, docs/runtime.md section 3) is a journaled save. The old state
  works out the arguments into its own words: a temp, or a
  parameter or local that is the argument as it is (a constant is copied from the pool). Then
  the `Checkpoint` label, and

  ```
  INHINT
  TC OWNWORD                # stopped, or sent to its start? then no save
  OCT 00001                 # the job's row (Data)
  CAF CADR(S.bbN.save)      # the save routine's address, from the CADRS pool
  TC SAVE                   # the runtime's journal: runs the routine, keeps its address
  OCT 00001
  TC OWNWORD                # did its own save stop it?
  OCT 00001
  RELINT
  TCF S                     # the new state's entry
  ```

  (docs/proposals/jobs-and-scheduler.md, 3.3; docs/runtime.md, section 7.) `S.bbN.save`, a
  `Label::Save` after the body's code, copies each argument into its parameter, commits
  the `var`s the old state's own code (its body and the subs it calls) stores to (each from its
  working copy, or for a `var` without one, from the value the body stored, `copies::Copies`),
  then `CAF point; TS resume word`, the point being `S`'s
  entry's in the job's resume table, then applies the requests and does `TCF SWRETURN`.
  Applying is each stop and then each start of the rows the root names: `CAE` the request word,
  `MASK` the row's bit, `BZF` past, else `TC JOBSTOP` or `TC JOBSTART` and the row as `Data`. It
  comes after the resume word, so a job that stops itself stays stopped. An argument that is the parameter it gives, in a `goto` of a state to itself, isn't
  copied. The routine reads only words the save doesn't write (MIR saw to it for a state's
  `goto` to itself), so it is idempotent: a restart during the save runs it again from the top,
  and the new state starts from the same parameters. A restart before `TC SAVE` runs the old
  state again, which never saw the staging. The verifier allows a write of the resume word only
  as a save routine's `TS`, and `CADR` only of a save routine.
- **A state's entry** is its only restart point. In a root that makes requests it clears them
  (`CAF` zero, `TS` each request word); in the writer of a `var` with a working copy whose own
  code reads or stores to it, it loads the working copy from the `var`, so a restart drops what the body stored since
  (a state that doesn't touch it finds the copy as the last save committed it); and with more than one root it yields,
  `CCS NEWJOB; TC CHANG1`, as does each loop head `Yields` names. A wait's entry sleeps
  (`wait`, `wait_until`, above); the normal path and a restart both run it.
- **Module-level `var`s and requests.** A `var` has a working copy (`GWnnnn`, `Global::copy`)
  unless every store to it can wait for the save (`copies.rs`): from the store to each save, no
  read of the `var` (in a sub it calls too), a value that is a constant or a slot that isn't a
  parameter and isn't written again, and the same value on every path; and no sub stores to it.
  A `StoreGlobal` writes the working copy, or for a `var` without one emits nothing, and the
  save commits the stored value. A `Global` read in the writer reads the working copy; the others,
  and a writer without a copy, read the `var` (`GVnnnn`). A `Request` sets
  its row's bit in the job's request word of its kind: a constant handle sets that row's, and a
  handle in a slot is compared with each row the root names (`CS`, `AD` the row, `BZF`).
- **The resume table.** Each job has one (`Job.resume`): point 1 is its start, then the entry of
  each state among its root's bodies, in body order (`points::Program` numbers them). Rows are
  `MAIN`'s, then the other roots' in declaration order. A job's start is the state its
  declaration names; `MAIN`'s, from the prelude (`<stdlib>/job.moon`), is `MAIN.start`, a state
  that only does `goto main`, so `main` is point 2 and has no parameters (E0109). Emit makes the
  job's `JOBTAB` row (priority, slot, point count, the table's address, slot size) and the table, one
  `2CADR` a point, in a bank placement picks. More points than one bank of `2CADR`s holds, 511,
  is E0817.
- **`Done`** is `TCF ENDOFJOB`, which writes 0 in the job's resume word and ends it, so a
  restart leaves it ended. In a root that makes requests or writes a `var`, it's a save instead,
  with `ENDOFJOB` where a `goto` has the new state: its routine commits the `var`s, does
  `TC JOBSTOP` of its own row, applies the requests and does `TCF SWRETURN`, so the job's end, its
  stores and its requests happen all or none. When no job is ready and no task waits, the run
  ends at `EXIT`.
- **An `exit`** (`Terminator::Exit`) goes on through the sites its root's code makes, those a
  live block saves: per state and root, one list in site order (`lower::exit_tables`) is both the
  table's rows and the numbers, a site's number its place in it, as `Const::Site`'s words. Roots
  release an arm on the same rule (and only through a live exit, so a state that never takes its
  exit has its sites numbered and no arms). `lower::verify_exits` checks the tables against the
  emitted code, not `exit_tables` (from MIR it takes only what each label's block ends in, the
  arms, the `$site` parameters and which blocks are live): the numbers are what the save routines
  write into `$site`, one each from 0; and a live exit of 2 or more numbered sites is lowered,
  with a table `INDEX`ed by its state's `$site` whose row `n` is the save of the `goto` into the
  arm of the site numbered `n`, one of fewer none. With one, the exit is that site's
  `goto`. With more, it's one dispatch, `INHINT; TC OWNWORD; INDEX $site; CAF TABLE; TC
  SAVE; TC OWNWORD; TCF RESUMEGO` (the rows after the calls are `Data`), and `TABLE` is a `Cadr`
  of each site's save routine. `INDEX` adds the site to the `CAF`, so `SAVE` runs that site's
  routine, and the runtime's `RESUMEGO` relints and goes on at the point the save committed. A
  site costs its table word and its routine, not a copy of the checkpoint. A root whose code
  makes no site of the state (so analysis says nothing reaches the exit) gets `TC CHKFAIL; OCT
  03077` and ends the root.
- **`GotoRuntime` abort** is `INHINT; TC ABTSTAGE; OCT code` (stage what `FAILREG` will hold),
  then `TCF ABTGO`, which runs the abort path: it records the alarm once, lights PROG, ends the
  root and selects the abort program, and a restart partway finishes it (docs/runtime.md, section
  7).
  **`GotoRuntime` restart** is `TC BAILOUT; OCT code`, which doesn't return.
- **`Stmt::TestEnd`** (from `goto $tests::pass` or `$tests::fail`, which MIR builds as it and a
  `done`) is `DCA` of a double constant, `DXCH TESTEND`: 1 for pass, or 2 and the fail's code in
  `TESTFAIL`, both words at once so that a restart never finds one without the other.

**Control flow.** A body's items are one flat list, as in architecture.md 5.7, with a
`Label::Block` where each MIR block starts. Lowering lays blocks out in MIR order and skips
those no path reaches. A jump to the block that comes next is left out, and so is a label
nothing jumps to.
- **A branch** puts a difference in A and lets `BZF` (taken on ±0) or `BZMF` (taken on ±0 or
  negative) decide; `EXTEND` comes with both. Which side is subtracted from which, and whether
  the jump goes to `then` or `else`, is chosen per operator, so each comparison is one
  subtraction and one jump: `<=` is `l - r` and `BZMF` to `then`, `>` the same to `else`,
  `>=` and `<` subtract the other way round, `==` and `!=` use `BZF`. A keeps the overflow
  bit, so the sign is right even when the difference doesn't fit in a word (`16383 > -16383`),
  and `x - x` is −0, which both take as zero. Subtracting a constant is `AD` of its negation,
  and subtracting zero is nothing. A `Test` loads the `bool` and `BZF`s to `else` on false (+0).
- **A goto** is `TCF`.
- **A failed check** is `TC CHKFAIL` followed by its alarm code as a `Data` word. `CHKFAIL`
  records the code in `FAILREG` and, as the running root's `on_error` says, aborts it as `goto
  abort` does (`Abort`), restarts (`Restart`) or returns past the code word (`Continue`).
- **An alarm** is `TC ALARM` and its code, the same way: `ALARM` records it and always returns
  past the code word (it's also where `CHKFAIL` goes under `Continue`).

**Numbers.** An `int`, `bool` or `sp` is one word and a `dp` two, upper first, and a `SlotRef`
names a word of its slot. Every `dp` lowering stores has words that agree in sign (an upper
word of ±0 takes the lower one's sign); dividing, comparing and narrowing rely on it.
- **`+` and `-`** are `ADS` on one word. On a `dp` they're `DCA`/`DCS`, `DXCH` and `DAS`, and the
  sum then goes through the template's `AGREE` (Luminary's `ALSIGNAG`), since `DAS` can leave the
  words disagreeing.
- **A scale change** is a shift: `MP` by 2^n, whose two-word product is the value shifted right
  by 14 − n bits, or, read from L, left by n. Either way bits are dropped towards zero, as
  semantics 3.1 says. Shifts of 14 or more move a word to the other half of the pair.
- **`*`** is `MP` for `sp` × `sp`. For `dp` × `sp`, the lower word's product's upper word is
  added to the upper word's product with `DAS`; it agrees with it, so no `AGREE` is needed.
- **`/`** converts the dividend to the `dp` scale that gives the quotient's (B(q + b) over a
  divisor at Bb) in the frame's scratch words, makes its words agree, and does `DV`. A constant
  divisor goes into scratch first: `DV` reads only erasable. By a `dp` it's the interpreter's
  `DLOAD`, `DDV`, `STORE`, with `AGREE` on the dividend before (`DDV` misreads a lower word of
  +0 under a negative upper one) and on the quotient after (`DDV`'s words may disagree).
- **`dot`** is the interpreter's `VLOAD`, `DOT`, `STORE`, then `AGREE` on the result (`DOT`'s
  words may disagree). An operand in the job's own frame is read in place; any other is copied
  into the frame's scratch words first.
- **`cross`** is `VLOAD`, `VXV`, `STORE` (vector mode's `STORE`, which costs more than a `dp`
  one), then `AGREE` on each component, read in place or copied as for `dot`.
- **`Length`**, `abs` of a `vec`, is `VLOAD`, `RTB VAGREE`, `ABVAL`, `STORE`, then `AGREE`, read
  in place or copied as for `dot`. `ABVAL` needs each component's words to agree, zeros too: a
  lower word of the other sign's zero (a widened negative `sp`'s +0) leaves -0 in the middle of
  the squares' sum, and SQRT's root is then thousands of units off.
- **`Direction`**, `unit(v)`, is `VLOAD`, `UNIT`, `RTB VAGREE`, `STORE`, read in place or
  copied as for `dot`: a zero component keeps the lower word VECAGREE left it, which may be the
  other zero. The runtime's `UNIT` has one change from Luminary's: SMALL, for a vector whose
  squares' upper two words are zero, agrees each component after shifting it left 14, as
  UNITDV's `DCS` would otherwise make a -0 lower word under a positive upper one, which yaAGC's
  `DV` misreads by 2^14.
- **`VecArith`** is a whole-vector op: `Add` and `Sub` are `VLOAD`, `VAD` or `VSU`, `STORE`, and
  `Scale` is `VLOAD`, `VXSC`, `STORE`. Each region ends `RTB VAGREE` before the `STORE` when its
  result's words may disagree (a sum, `cross`): the template's VAGREE, in bank 02 only in a
  program that calls it, runs `AGREE` on each component in MPAC. A sum the yields analysis lists
  in `Yields::basic` (a task, an abort program's job, after a committed action) lowers instead
  as a `DAS` a component, with the overflow check and `AGREE` after each.
- **`abs`** is `CCS`, which takes |x| − 1 into A and skips by the sign; a `dp` with an upper word
  of ±0 decides by its lower word. A comparison of `dp`s compares the upper words and, when
  they're equal, the lower words. These use `Label::Local`s, inside the statement's code.
- **`set_raw`** copies the value's words into `TESTWn` on, for the harness to read.

**Checks.** Each operation that can fail lowers with its check (the `ArithMode` or `Guard`):
`Wrap` is the plain code, and `Saturate` and `Checked` are the same code except that `Checked`
ends with a failed check after it has stored the saturated value. The template's `LIMIT` makes
the saturated value: it replaces the `dp` in A and L with the largest of its sign (A's, or L's
when A is ±0) in both words, and the store takes what it needs.
- **An `sp` `+` or `-`** is `AD`, then `TS` into the destination, which skips the next
  instruction on overflow and leaves ±1 in A; without overflow a `TCF` jumps past `LIMIT`.
- **A `dp` `+` or `-`** sees the ±1 `DAS` leaves in A.
- **`/`** checks the divisor first: ±0 saturates by the dividend's sign (alarm 03003), and a
  constant ±0 is known at compile time. It then compares the dividend's upper word with the
  divisor's magnitude, and a quotient that wouldn't fit (`DV` leaves garbage) saturates by
  the sign of their product (03002). Bits shifted out of the dividend count as not fitting.
  By a `dp`, the divisor's two words are tested for ±0 the same way; a dividend too large for
  its scale saturates, and `DDV` then finds the quotient too large: it leaves the largest of
  its sign and sets OVFIND, which the code clears and, when checked, fails on (03002).
- **`dot`** fails on OVFIND, which `DOT` sets with the sign of an overflow of the first two
  products' sum or of the whole (03001): the code clears it and saturates by its sign.
- **`Length`** fails on OVFIND, which `ABVAL` sets when the squares' sum overflows (03001): the
  code clears it and saturates to the largest `dp`.
- **`Direction`** fails on OVFIND, which `UNIT` sets when the squares' sum overflows or the root
  is too small to divide by (03001): the code clears it and zeroes the result.
- **`cross`** fails on OVFIND, which `VXV` sets when a component overflows (03001): the code
  clears it and keeps what `VXV` left.
- **A `vec<dp>` `+` or `-`** fails on OVFIND the same way, keeping what `VAD` or `VSU` left;
  its basic form sees the ±1 each component's `DAS` leaves in A.
- **A narrowing `Convert`** checks the bits it shifts out of the top, and the words it drops,
  are zero (03004). A constant folds, saturating.
- **A check range analysis removed** lowers as the plain code, and an `sp` sum keeps `TS` (it's
  a cycle cheaper than `ADS`). A division whose divisor is proven nonzero has no `CCS` test; one
  whose quotient is proven to fit skips the magnitude compare and goes straight to `DV`.
  Under `--verify-analyses` it lowers as if it weren't removed, but fails with 03077, and a
  decided branch keeps its test, with a trap on the edge the analysis ruled out (architecture 10).

**What checks cost.** In MCT, for one `let r = …` on slots, from `check_costs_match_yaagc` in
`crates/moonshot/tests/programs.rs`, which measures each on yaAGC. A failing `Checked` case runs
in an `OnError::Continue` job, and about 51 MCT of it is `CHKFAIL` finding the job's policy and
recording the code.

| Operation | `wrap` | fits (checked or `saturate`) | fails, `saturate` | fails, checked |
|---|---|---|---|---|
| `sp` `+` | 4 | 7 | 18 | 69 |
| `dp` `+` | 39 | 41 | 55 | 106 |
| `/` (to `sp<B3>`) | — | 43 | 20 (by zero) | 71 (by zero), 120 (quotient) |
| narrowing `as` | — | 11 | 22 | 73 |

With the check proven unnecessary (the `PROVEN` table, on ranged operands such as
`Tiny = int in 0..7`): an `sp` `+` costs 6, a `dp` `+` 39 (the `wrap` cost), a narrowing `as` 8,
and a `/` to `sp<B3>` 27. An `int / int` quotient always fits, so `(a / b) as int` keeps only the
zero test, at 30.

The intrinsics, measured the same way: `clamp` on `int`s costs 18 MCT when the value is between
its ends, 20 below and 23 above. A `check` that holds costs 9, one that fails 58 (with
`CHKFAIL`), and an `alarm` 40.

A wrapping `sp` sum is `CAE`, `ADS`: `ADS` needs the other operand in the destination first, and
here `b` is dead after the sum, so the LIR peephole (`lir::peephole`) stores `b`'s constant
straight into `r` and the copy goes. Without that it costs 8, a cycle more than the checked sum,
whose `TS` stores and tests at once.

There's no register allocation (architecture.md section 7). The accumulator holds one value
between two instructions, and never across a statement or a block boundary. Constants are read
with `CAF` from the pool, and erasable with `CAE`.

**The verifier** checks:
- each operand is the kind its op takes (`agc::isa` says which: none, erasable, fixed or code;
  `agc::runtime::Symbol::kind` says which a runtime symbol is);
- every slot exists in the frame of the body it names, only subs have a call header, and
  `rv` exists only when the sub returns a value; an operand has as many words there as its op
  reads or writes: two for `DCA`, `DCS`, `DAS` and `DXCH`, one for the rest;
- every label and constant exists; a body defines only its own labels, each once;
- each loop's head is one of its own block labels;
- each body starts with its entry label, and can't run off its end: its last instruction is a
  `TCF` or a `RETURN`;
- every instruction in a body has a span;
- `Data` only follows a call that reads it: `TC CHKFAIL`, `TC ALARM`, `TC ABTSTAGE`, `TC BAILOUT`,
  `TC SAVE`, `TC OWNWORD`, `TC JOBSTART` or `TC JOBSTOP`;
- only a save routine's `TS` touches a resume word, `CADR` names only a save routine, and so does
  a table word, after its table's label or another table word; an `INDEX` is an exit's, before
  the `CAF` of its table and `TC SAVE`, and only there is a `CAF` of a label; every
  point of a resume table resumes at a state's entry, `MAIN` is the first job's row and each job
  is in its own row, and only a state has checkpoints and save routines;
- a body touches only its own job's request words, of a kind the job makes and a word below
  `request_words`; only a `var`'s writer has a working copy, only if `Global::copy`, and touches it; a `var` is written
  only in its writer's save routines; a `var`'s first value is constants that fill its words,
  and its writer is a job.

**Dump** of `main`. Each body's header gives its frame size in words, and the sum of its
instructions' costs, and after its code a line for each loop, `loop i0.bb1: 3 back edges`. `EXTEND`
is shown with the instruction it prefixes, and counted in its cost.
```
i0: state main  // body0, frame: 3 words, every instruction once: 25 MCT
  i0:
    CAF k0
    XCH i0.s0
    CAE i0.s0
    AD k1
    TS i0.s2
    CAE i0.s2
    XCH i1.s0
    TC i1
    CAE i1.rv
    XCH i0.s1
    CAE i0.s1
    XCH i2.s0
    TC i2
  i0.bb0.checkpoint:
    TCF ENDOFJOB
```
"Every instruction once" counts each instruction once, whether it runs never or a thousand
times, and not the callees. It's a sanity check, not a timing bound. For a body with no
branches or calls it is the body's time, and `straight_line_cost_matches_yaagc` in
`crates/moonshot/tests/programs.rs` checks that against yaAGC, from `main`'s entry to `ENDOFJOB` and
less the MCTs the timers' ticks took (yaAGC patch 8).

**How it grows.** Following architecture.md 5.7, in phase order:
- **Phase 2:** operands for channels and registers from the runtime interface.
- **Phase 3:** `CheckpointMark`.
- **Phase 4:** `InhibitBegin`/`InhibitEnd`, and an instance for the interrupt context of the
  bodies a task calls (each root's already has its own).
- **Phase 5:** WCET (`analysis::wcet`, built in 5a), over the instruction graph `lir::flow`
  rebuilds from the labels and jumps, with the same per-instruction costs and each loop's
  `LoopBound`.
- **Phase 6:** `Interp`, for interpretive regions.

---

## Layout and emit (`compiler::layout`, `compiler::emit`)

**Layout** makes LIR concrete. Today it's a name for every body's entry (`S` or `F` and seven
hex digits of the id, for states and subs), every workspace (`W…`), and the offset of every
frame slot in its workspace, a running sum of the words before it. Each block label that
something jumps to gets a name too (`L` and seven hex digits), and so does each local label. A
constant has its offset in the pool, one word or two. yaYUL takes one label a line, so
labels with no instruction between them (an empty block, or a block at a body's entry) share
one name. There's no overlay: every workspace has its own erasable words. `Erasable` counts what
the program takes of its unswitched erasable (the test words, the jobs' and tasks' scheduler
words, the workspaces, the `var`s and working copies), and `Erasable::by_root` splits it by root
(`RootErasable`: each job, and the tasks together, since they share the interrupt context's
workspace copies; its copies' workspaces, its scheduler words, its working copies), for E0818's
notes and the build report. Later phases add,
following architecture.md 5.8:
- bank placement in phase 4b (done: `compiler::banks`, below);
- restart tables in phase 3 (done: `CADRS`, the pool of save routine addresses, and a name,
  `V` and seven hex digits, for each save routine, and a checkpoint `P` and seven hex digits,
  each numbered apart so the other names don't depend on them). `points::restart_points` gives
  the labels a restart test can name (`s.entry`, `s.body`, `s.save`: docs/testing.md), from the
  LIR and the layout;
- noun tables in phase 7;
- the interference graph and overlay in phase 8.

**Banks** (`compiler::banks`) places the code once the LIR is lowered and verified. A unit is
`PROGINIT`, a body instance, or a job's resume table, and goes whole in one bank with the pools it
uses: its constants (`CONSTSnn`), its save routines' CADRs (`CADRSnn`) and the far targets it
jumps to (`FARSnn`, a `2FCADR` each), each pool once a bank. The units go in order, context by
context: its states and runs, then the job's resume table, then the subs they call, depth first,
so callers and callees tend to share a bank. Each unit goes in the open bank or, if it doesn't fit,
the next: banks 05 to 37, then 04 and 01 (`agc::runtime::PROGRAM_BANKS`), with the room
`agc::runtime::program_words` leaves. A unit's size counts its `goto`s and calls near, except
those a far set names: each placement's far jumps and far subs that the set lacked join it, and
the units are placed again, until a placement makes nothing far its sizes took as near, so every
bank fits. E0819's sizes, and its list of the largest parts, count every jump near.
`Placement::apply` rewrites the LIR: a jump
or call to a body in another bank becomes `EXTEND; DCA (Far); DXCH FBANK`, and a sub any caller
reaches from another bank gets a 2-word return address with a `DXCH` prologue and a far return.
`Placement::verify` checks that code reaches another bank only that way, in debug builds like
the other verifiers. `Placement::overflows` checks that each bank fits, in every build, as the
overlay check does: near-first sizing rests on it. Its count of each bank is checked against
yaYUL's usage table in every program test. Too big is
E0819. `Options::spread_banks` places each unit in the next bank in turn instead, so that nearly
every jump is far, for tests.

**Emit** prints yaYUL text into the program template (`crates/compiler/src/program.agc.in`) with
`format!`. The template includes the runtime (`$runtime/runtime.agc`) and supplies what a
program must (docs/runtime.md section 3); emit fills in:
- Each job's words (its resume word `Jnnnn`, `JSAVE`, `JCOUNT`, its slot, and its request words
  `RQSnnnn` for starts and `RQTnnnn` for stops, if it makes them), its `JOBTAB` row, its word of
  `JOBPOL` (its `on_error`), and its resume table (`Rnnnn`, a `2CADR` a point).
- Each module-level `var` (`GVnnnn`) and its writer's working copy (`GWnnnn`) if it has one, and `PROGINIT`,
  which the fresh start runs: it gives each `var` its first value, a word (`CAF`/`TS`) or two
  (`DCA`/`DXCH`) at a time, and does `TCF SWRETURN`. A `pad var` has no first value
  (`Global.pad`, its numbers for the report): its `GVnnnn` is commented `# PAD`, and the pad vars
  come first at `END-UE`, before the test words, at the addresses `Lir::pad_address` gives.
- The workspaces as `ERASE` lines (`ERASE +N` for a slot of more than one word), each commented
  with its slot and offset (`# PARAMETER 'n' (+2)`).
- Each body, with its source line as a comment before the first instruction from that line.
- The code, bank by bank as placement gives it (`BANK nn`), each bank's units then its pools: the
  save routines' `CADRSnn`, the constants (`CONSTSnn`), one `OCT` a word commented with its value,
  and the far targets (`FARSnn`, `2FCADR`). `Data` words are `OCT`.

An address past the start of a workspace or the pool is written `W0000001 + 3`, and `+ 10D` from
8 on: yaYUL reads an offset's digits as octal when they can be, so a bare `+ 10` is 8.

Emit is the only place that knows yaYUL's syntax. It doesn't run yaYUL: the CLI and the
harness do, in a directory where `runtime/` links to the runtime. Reading the listing back, to
map addresses to spans, comes later.

---

## Where the code differs from architecture.md

Each of these is the smallest form that carries today's features. They're proposed deferrals,
and checkpoint A is where to accept them or adopt the full form now. Section 13 says the shapes
are fixed there.

| architecture.md | Today | Becomes the sketch when |
|---|---|---|
| `ProgramModel` (5.4) | None. `Hir.jobs`, `Hir.tasks` and `Hir.programs` hold the declarations, `Hir.main` is `MAIN` and `Hir.idle` is `P00`; `analysis::roots` finds the roots (`MAIN`, each job and task code names, and each a reachable program lists) and which programs list each (`Roots.programs`), and lowering lays out the program table from that | — (the proposal's form) |
| `main` is found through the program model | `main` must be a state with no parameters (E0109), and it's the program | Phase 3 |
| States end in `GotoState` or `Done`, and are entered by the scheduler | States end in `GotoState` or `Done` and are entered through a save; the scheduler enters a job at its start or, after a restart, at its resume word's point. Every root is lowered, with its own row, resume table and copies of its bodies; a job no root's code names is checked but not lowered. Module-level `var`s stand for `shared`, each with at most one writer. Outputs are the `$dps` engine only. No nouns | Phase 7, nouns; outputs as the bindings come |
| `LabelId` | A `Label` enum: entries, MIR blocks (`Block(instance, block)`), local labels, save routines and checkpoints | — |
| LIR items are one flat list (5.7) | The same, with a label at each block. The phase-0 draft of this doc proposed keeping MIR's blocks in LIR; that's left for checkpoint A to decide, since WCET and peephole can rebuild the CFG from labels and jumps | Checkpoint A |
| `Branch { cond: Operand }` (5.6) | `cond: Cond`, either `Test(Operand)` on a `bool` or `Compare { op, l, r }`. A comparison that only decides a branch never becomes a `bool`, and lowering picks one subtraction and one `BZF`/`BZMF` for it | — (proposed as the design) |
| `Callee` (sub, runtime routine, intrinsic) | `BodyId`. The stdlib is moonshot source with `@asm` | Phase 2's `interface.moon` adds runtime routines |
| `Stmt::Asm { block: AsmId }` | One instruction per `@asm`, inline in the statement, with its effect: `@asm(effect: repeatable) OP` declares it, and a plain one is `once` and takes `commit`. Effects are only `repeatable` and `once` (semantics 6.4); a call deferred to the next save is semantics 17.3 | Phase 2's multi-instruction `@asm` blocks, with their checks |
| Declared effects are checked against inferred ones | Nothing to check: the only declarations are `@asm`'s, which can't be checked (semantics 13), and the runtime interface's, where none says `once` yet. Subs' effects are always inferred | When an interface entry says `once`: a binding written in Moonshot gets its inferred effect compared with the one it declares |
| `Operand::Channel`, `Register` | `Operand::Runtime(Symbol)` for the runtime symbols `@asm` names, from the closed list in `agc::runtime`, each code or erasable | Phase 2, when the runtime interface declares them |
| `Check { kind, on }` statements beside the operations (5.5) | Each operation that can fail carries its handling: `ArithMode` on `+` and `-`, a `Guard` on `Div` and a narrowing `Convert`, and lowering emits the check with the operation. A separate check would have to redo the operation to see whether it failed (the `TS` skip, the magnitude compare before `DV` need its operands), and saturating needs the same code anyway. `Stmt::Fail` stays a statement, for checks that aren't one operation (`while` bounds, `check`). Range analysis removes a check with a fact keyed on its operation, `(body, Point, Check)`, and lowering emits the unchecked code for it | — (proposed as the design) |
| `clamp(x, lo: a, hi: b)` narrows its result's range to [a, b] (semantics 2.5 and the intrinsics table) | It does when both ends are constants. With an end computed as the program runs, the result has `x`'s type, and range analysis still knows its interval. Constant ends out of order are E0603; ends out of order at run time give `b`, the last comparison's | — (semantics 2.5 says the same) |
| `Facts` (5.6) holds a `Range` for each slot at each point | `analysis::ranges::Facts` holds only what the passes after it read: the checks proven unnecessary, keyed by `(body, Point, Check)`, the blocks no path reaches, the branches that always go one way, and a `CheckRecord` for every check. The intervals stay inside the analysis | When a pass needs a slot's interval: WCET's loop bounds (phase 5) |
| A `Range` is two `Fixed128` ends (5.3) | Two `i32`s in units of the representation's scale (2^-k for `sp<Bk>`). Every value a type holds is one of those, so they're exact, and a range the representation already has is `None`. The analysis's intervals are `i64`, to hold a `dp`'s | — |
| `as` between units of one dimension multiplies by the factor (semantics 2.4) | A factor of exactly 1 (`m*rad` to `m`) takes no code. Any other is a `Mul` by the factor as a constant, rounded to the finest `sp` that holds it, and then the conversion to the target, checked as any `as` is. A factor no `sp` holds is E0140. Literals convert exactly at compile time | — |
| Alarm codes are named constants, `alarm(ALM_NEG_ALT)` (semantics 10.1) | A literal, written in octal, `alarm(0o4001)`, or an `int` `const` whose value is one. The compiler's checks' block (030xx) and the runtime's (011xx and 012xx) are refused, so a program's alarm can't be taken for theirs (`compiler::alarm::AlarmCode`) | — |
| `Rvalue::Field { x, field }` and `Rvalue::Record { fields }` (5.5) | Operands and destinations name words of a slot: `Operand::Part` and `Place::Part`, a `Part { slot, word, ty }`. A field read is an operand, not a statement and a temp, so `a.b.c + 1` is one `AD`; a nested field is one `Part` whatever its depth; and a record literal is one assignment per field, straight into the destination. An `Option`'s payload and tag are parts the same way. Records have no constants: a literal's constant fields are each a `Use` of a `Const` | — (proposed as the design) |
| `Match { on, arms }` terminator (5.5) | None: a `match` is a chain of `Branch`es on `Compare { Eq }`, one per arm but the last. An enum is one word, its variants numbered from 0, so each test is the subtraction and `BZF` any comparison is, and lowering needs no new case. A jump table (`INDEX` then `TCF`) would be shorter for a long `match` on an enum: a pass can make one from the chain when WCET says it pays An `Option` needs no terminator either: a `Some` pattern's test is a `Compare` on a niche or a `Test` of the tag, and its binding a copy of the payload part after the test | When a `match` long enough to need a table shows up |
| A `const`'s value is computed at compile time (semantics 1, 2.1.1) | A literal, `true` or `false`, another `const`, or minus a `const` (E0125). No arithmetic, calls or record values | When a program needs a derived constant: fold `+`, `-`, `*` and `/` through the same checks as at run time, failing at compile time instead of raising an alarm |
| `v[i]` with `i` in 0..2, and `abs(v)` on a `vec` (semantics 2.1, 2.5, 3.1) | A constant index only (E0133), and no `abs` or `==` on a vec | Ranged types (an `int in 0..2` index needs no check, an `INDEX` reads it), and the interpreter for `abs` |

| The phase 3–7 terminators | `Goto`, `Branch`, `Return`, `GotoState`, `Done` and `Unreachable`. A wait is a state, `wait` or `wait_until` (docs/proposals/state-exits.md, 8) | Phases 4 to 7 |
| Constants as typed values | MIR's `Const` is typed (a `Fixed` has its type and scale). LIR's pool holds just the words (`agc::arith::Words`), each distinct one or pair once: code needs only the bits | — |
| Constants are `Item::Data` in fixed memory (5.7) | A separate pool, `Lir.consts`, emitted as each bank's `CONSTSnn`, the constants its units read. `Item::Data` is only the word after a runtime call that reads it: an alarm code, or a row after `TC SAVE`, `TC OWNWORD`, `TC JOBSTART` or `TC JOBSTOP` | None planned |
| Layout: `IndexVec<SlotRef, Address>` (5.8) | Per instance, a workspace name and each slot's offset in it | Phase 8's overlay |
| `typecheck` turns HIR into MIR (section 4) | `typeck` fills in HIR in place, between `resolve` and `mir_build`: `resolve` leaves the types `UNKNOWN`, the literals as written and `as` unchecked. One HIR type, not an untyped and a typed one | — |
| Each job and program has an `on_error` (semantics 10.2; architecture 5.4's `Program` and `Job`) | Each job's and task's, a word of `JOBPOL` or `TASKPOL` a row, which `CHKFAIL` reads through `RUNROOT`. A program has none (jobs proposal, 2.2); a failed check with no root running aborts the whole program | — (the proposal's form) |
| `moonshot dump --hir/--mir/--lir/--layout` | `moonshot build --dump=hir\|mir\|lir`, as implementation-plan.md 0b says. No layout dump | The memory report (phase 8) |

| Emit runs yaYUL and reads the listing (section 7) | Emit stops at text, and the runtime comes from a template | Phase 2 |
