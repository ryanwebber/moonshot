# The compiler's IRs

The compiler lowers a program through three IRs: HIR, MIR and LIR. Then layout and emit turn
LIR into yaYUL text. This doc describes each IR as it is: what it holds,
what checks it, and how it's meant to grow. It was written at the end of phase 0 and updated for phase 1's control flow (step 1a). [architecture.md](architecture.md) sections 4 and 5
are the target. The last section lists where the code differs from it. Those are the
simplifications to accept, or not, at checkpoint A.

```
source ─► tokens ─► AST ─► HIR ─► HIR ─► MIR ─► LIR ─► Layout ─► yaYUL text
          lexer    parser  resolve typeck mir_build  lower   layout   emit
                                            analysis (recursion)
```

`compiler::compile()` in `crates/compiler/src/lib.rs` runs the whole pipeline, top to bottom,
in one function. Every pass is a plain function. It takes the layer before it by reference,
returns a new value, and reports diagnostics into the `Diagnostics` sink as it goes. No pass changes an earlier layer, but `typeck`, which fills in the HIR `resolve` made.

- **Errors stop at phase boundaries.** Every file is parsed, and the build stops if any of them
  had errors. Then everything is resolved and type-checked, and the build stops if that found errors. Then the
  analyses run over MIR, and the backend runs only if they found nothing. Diagnostics are sorted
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
  numbers of its component type (`Component` is 0, 1 or 2), `Unit` (a call that returns
  nothing), `Error` (an expression that failed to resolve, whose error is already reported) and
  `Unknown` (not type-checked yet). Five have fixed ids: `TyId::UNIT`, `TyId::ERROR`,
  `TyId::INT`, `TyId::BOOL` and `TyId::UNKNOWN`.
- Every HIR node, MIR statement and terminator has a `Span { file, lo, hi }`. A MIR block has
  none of its own: its statements and terminator carry them. An LIR instruction in a body has
  one; only the start code's have none.

A `Compilation` owns the source map, the interner, the type table, the diagnostics and each
layer once it's built.

The example in every section is this program:

```
state main () [] {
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
struct Hir { modules: IndexVec<ModuleId, Module>, fns: IndexVec<FnId, Function>, consts: IndexVec<ConstDefId, ConstDef>, main: FnId }
struct ConstDef { name: Symbol, ty: TyId, value: Expr, span: Span } // each after the ones it names; typeck folds value to a Num or Bool
struct Module { name: ModuleName, file: FileId }   // ModuleName: Entry (at ModuleId::ENTRY) | Named(`$tests`)
struct Function {
    kind: FnKind,                         // State | Sub
    module: ModuleId,                     // resolve looks names up by (ModuleId, Symbol)
    name: Symbol,
    param_count: u32,                     // they are the first locals; params() lists them
    ret: TyId,                            // Unit for a state, or a sub with no return type
    locals: IndexVec<LocalId, Local>,     // Local { name, ty, kind: Param | Let | Var | For | Bound | Value, span }
    values: Vec<Value>,                   // a state's `[values]`: Value { local, init: Expr }; none for a sub
    body: Block,                          // Block { stmts: Vec<Stmt>, end: Span }: end is the closing brace
    span: Span,                           // the function's name
}
enum StmtKind {
    Let { local, init }, Expr(Expr),
    Assign { target: Expr, value },                                // target a `var`, or a field of one, however deep
    If { cond, then: Block, else_: Option<Block> },
    For { local, lo: i16, hi: i16, body: Block },                 // both ends included, lo <= hi
    While { cond, bound: u16, body: Block, else_: Option<Block> }, // else_ runs if the bound runs out
    Match { scrutinee: Expr, arms: Vec<Arm<Block>> },               // a `match` statement; an expression arm is a one-statement block
    Return(Option<Expr>), Done,                                    // Return only in subs, Done only in states
    Asm { op: agc::Op, operand, effect: Effect },                 // effect: `@asm(effect: repeatable)`, else Once
}
struct Expr { kind: ExprKind, ty: TyId, span: Span }   // Unit for a call with no value; UNKNOWN until typeck
enum ExprKind {
    Num(Fixed), Bool(bool), Local(LocalId),         // Num: a literal rounded to its type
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
  each widened to it. On a `vec<sp>`, `+`, `-`, unary `-`, multiplying by a number (giving a
  `vec<dp>`), dividing by an `sp` and `as` work component by component, with the same rules as
  on one number; both sides of `+` and `-` are vecs or neither is (E0110). Not yet: `abs`, `==`,
  a vec times a vec, dividing by a vec, arithmetic on a `vec<dp>` (E0004 or E0110), and an
  index that isn't a constant, which waits for ranged types.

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
- scales out of range, and the operations not supported yet (`dp * dp`, dividing by a `dp`);
- a `return` that doesn't match the return type, and values used from subs that return none.

Whether a body can reach its end without `return` or `done` (E0207, E0503) is a question about
paths, so MIR answers it.

The codes are in [diagnostics.md](diagnostics.md).

**The verifier** runs only on HIR with no errors, so it rejects any `Error` node left behind. It
checks:
- the main function exists;
- parameter *i* is local *i*, of kind `Param`, and no other local is;
- every use of a local has the local's type; a `let` names a `Let` or `Var` local and matches
  its initialiser, an assignment names a `Var`, and a `for` names a `For`;
- a field is one its base's record has, with that field's type, and a record literal gives each
  field of its record once, with its type; a component is of a vec of its type, and a vec
  literal has the vec's component type; an assignment's target is a `Var` or `Value` or a field
  or component of one, with the value's type;
- calls have the callee's arity, no duplicate arguments, and argument types that match;
- operands have the types their operator takes, component by component for a vec, and
  conditions are `bool`s;
- a variant has its enum's type and exists, a `match` has arms, each pattern can match the
  scrutinee's type, and a value `match`'s arms have its type;
- `return` matches the return type and appears only in subs, and `done` only in states;
- `@asm` names only its own function's locals, and writes only `var`s and values;
- only a state has values, each a `Value` local with its initialiser's type; an initialiser reads
  no local but a parameter, and a state's body reads no parameter;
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
    main: BodyId,
}
struct Body {
    kind: BodyKind,                                   // State | Sub | Init; tasks and verbs later
    origin: Option<FnId>,                             // the HIR function it is the code of; None for bodies the compiler makes
    name: Symbol, ret: TyId,                          // name interned once, as `$module::name`; ret Unit when it returns nothing
    param_count: u32,                                 // they are the first slots; a state has none
    init: Option<BodyId>,                             // a state's initialisers, if it has parameters or values
    slots: IndexVec<SlotId, SlotDecl>,                // SlotDecl { ty, kind: Param(name) | Local(name) | Var(name) | Temp | Value(ValueOrigin), span }
                                                      // ValueOrigin: Declared(name) | Promoted(Local(name) | Var(name) | Temp) | Deadline
    blocks: IndexVec<BlockId, Block>,                 // bb0 is the entry
    span: Span,
}
struct Block { stmts: Vec<Stmt>, term: Terminator }  // no span of its own
enum Stmt {
    Assign { dst: Place, rv: Rvalue, span },       // a Use copies every word of a value, a record too
    Call   { dst: Option<SlotId>, callee: BodyId, args: Vec<Operand>, span },   // args in parameter order
    Asm    { op: agc::Op, operand: AsmOperand, effect: Effect, span },        // None | Runtime | Slot
    SetRaw { slot: u8, value: Operand, span },        // $tests::set_raw: the value's words into TESTWn on
    Fail   { check: Check, span },                    // a check failed: record its alarm (compiler::alarm)
    Alarm  { code: AlarmCode, span },                 // alarm(code): record it and go on, whatever the policy
}
enum Rvalue {
    Use(Operand), Neg(Operand), Abs(Operand),
    Binary { op: ArithOp, mode: ArithMode, l: Operand, r: Operand },   // + and -: one number type throughout
    Mul { l: Operand, r: Operand },                   // exact: a dp at the sum of the scales; not dp * dp
    Div { l: Operand, r: Operand, guard: Guard },     // an sp at the destination's scale; the divisor an sp
    Convert { value: Operand, guard: Option<Guard> }, // to the destination's type, towards zero; None widens
    Now,                                              // $clock::now(): the mission clock, a `time`
}
enum ArithMode { Checked, Saturate, Wrap }            // what + and - do when the result doesn't fit
enum Guard { Checked, Saturate }                      // the same for a quotient or a narrowing; nothing wraps them
enum Operand { Slot(SlotId), Part(Part), Const(Const) }
enum Place { Slot(SlotId), Part(Part) }              // what an assignment writes
struct Part { slot: SlotId, word: u8, ty: TyId }      // a field, an Option's payload or tag, or one of those of one, `word` words into its slot
enum Const { Bool(bool), Num(agc::arith::Fixed), Enum(EnumId, VariantIdx), None(TyId) }  // a number is exact; a variant is its index;
                                                      // None(payload) only for an Option with a niche
enum Cond {
    Test(Operand),                                    // a bool: true is +1, false +0
    Compare { op: CmpOp, l: Operand, r: Operand },    // two numbers of one type, or two bools, enums or niche Options for == and !=
}
enum Terminator {
    Goto { target, span },
    Branch { cond: Cond, then: BlockId, else_: BlockId, span },
    Return { value: Option<Operand>, span },          // subs only
    GotoState { state: BodyId, args: Vec<Operand>, span },  // states only: enter `state`, args to its initialisers' parameters
    Done { span },                                    // states only: the job ends, and today the program
    Yield { wait: Option<SlotId>, next: BlockId, span },  // states only: a checkpoint, then give way (None) or sleep until the deadline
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
  loop is left (under the abort policy, the program has already ended there).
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
  it, like a field. MIR has no vec arithmetic: an assignment whose value is a vec, other than a
  `Use`, becomes one assignment per component (`Rvalue::map_operands` swaps each vec operand for
  its component's part), so `w = u + v` is three `+`s and `v * k` three `Mul`s. That is sound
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
- **States and their values** (semantics 6.1). A state's parameters are read only by its
  initialisers, and its body reads its values (E0801), so the two are separate bodies. The
  state's `Body` has no parameters; its first slots are its values (`SlotKind::Value`, in
  declaration order). Its initialisers are a `BodyKind::Init` body, `S.init`, made when the state
  has parameters or values: the state's parameters, then one `Value` slot per value, the
  *staging area*, each assigned from its initialiser in order, and a `Return`. It is the state's
  only code that reads the parameters. `Body::init` points at it, and its `origin` is the state's
  function, though `body_of` maps that to the state. Nothing calls it with `Stmt::Call`: entering
  the state runs it: the job's start, and `goto`.
  Range analysis knows a value, like a `var`, only by its type's range.
- **`goto S(a: x)`** is `Terminator::GotoState { state, args }`, with the arguments in `S.init`'s
  parameter order (or none, when `S` has no initialisers). The arguments are evaluated in the
  old state, as for a call. `GotoState`, `Done` and `Yield` are the *checkpoints*: each ends
  a once region (semantics 6.4). A state's *committed values* are the values its body assigns
  (`Body::written`): only those need a working copy and a committed copy. A value the body only
  reads is its committed copy.
- **`yield`** (semantics 16.3) is `Terminator::Yield { wait, next }`, only in a state (E0806).
  A bare `yield;` has no `wait`. `yield at t` evaluates `t`, a `time` (`dp<B28, cs>`, the
  mission clock's `TIME2`/`TIME1`), into a slot of its own, `Value(Deadline)`, which is `wait`;
  `yield after d` is `yield at $clock::now() + d`, the sum checked, so the deadline is fixed when
  the yield is reached. `next` is a new block, where the code after the yield goes on.
- **Promotion.** A restart after a yield's commit comes back to the yield with the state's
  committed values and nothing else, so whatever the code after it reads and doesn't write
  first must be a value. `promote`, the last step of `mir_build`, finds the slots live into a
  yield's `next` (a backward liveness fixpoint, erring towards live: a write to part of a slot,
  or by `@asm`, doesn't end its life) and changes their kind to `Value(Promoted(..))`, keeping
  their type and every use. A loop counter across a `yield` in the loop is one. `Body::values`
  is still the declared values, in order (what `S.init` stages); `Body::all_values` adds the
  promoted ones and the deadlines, which are the committed values a yield's commit copies. It
  is a pass over MIR rather than part of the analyses because it changes MIR, and they never
  do; it runs before them because what it makes a value, the effects and range analyses must
  see as one (a value is known only by its type's range, like a `var`).
- A `return` or `done` ends its block. The code after it goes into a new block that nothing
  reaches. That keeps the CFG well formed without a special case for dead code.
- Falling off the end of a body is a block ending in `Unreachable` at the closing brace. If
  that block is reachable, the body can reach its end without a `return` value (E0207) or a
  `done` (E0503): `Body::reachable` decides, on the graph alone: a constant condition doesn't
  make either side dead. A sub that returns nothing returns there instead.

**The analyses** read MIR and return diagnostics or facts, and never change it. There are three
today. `analysis::check_recursion` builds the call graph and reports a cycle for each back edge
of a depth-first search (E0401). Each cycle has a label at every call in it, on the first call
from each caller to each callee.

`analysis::effects` is effect inference and the once rule (semantics 6.4). `Effects::infer` gives
every body an `Effect`, `Repeatable` or `Once` (`compiler::effect`, ordered so `join` is the
stronger): an `Asm` has the effect it declares, a sub the strongest of what it calls, found by
iterating to a fixed point so a cycle needs no special case. Intrinsics are repeatable. Each `Once`
body keeps why, so a diagnostic can follow the chain down to the `@asm`. `check_once` then walks
each reachable `Once` statement forward: a run of consecutive `Asm`s is one statement (the block
form of semantics 13), and the first thing after it that isn't free is an error, E0402 in a state
and E0403 in a sub, labelled at both the call and what follows it, with the points a restart goes
back to: the state's entry or a `yield`, whichever a path to the call last passed, found by
walking back from the call and stopping at each `Yield`'s `next`. Free means it changes nothing
a restart can see and can't fail: an assignment whose arithmetic wraps, saturates or can't fail,
`$clock::now`, and `SetRaw`. A call, an `Asm`, a `Fail` and an `Alarm` aren't. A path that comes
back to the call is an error too; `Done` and `Return` end a path cleanly, and so do `GotoState`
and `Yield`, whose arguments and `yield at` time are worked out before them and checked like any
statement. `check_initialisers` is the initialiser rule: a state's `Init` body must be
`Repeatable` (E0404, one error at each `once` statement in it). A `goto` runs the target's `Init`
as staging, so that body is checked, not the `goto`, and the once rule skips `Init` bodies.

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
loop over a plain `int` `var` proves nothing, and one over a ranged `var` can.

**The verifier** checks:
- every slot and block an operand or terminator names exists;
- parameters are the first slots, and nothing writes them: no assignment, call result or `@asm`
  that writes its operand;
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
- only a state and its initialisers have `Value` slots; a state's `init` is an `Init` body of the
  same function with values of the same types, and every `Init` body is some state's;
- only subs and initialisers `return`, and only states are `Done`;
- no reachable block ends in `Unreachable`.

**Dump** of `main`, showing a call. bb1 is where `main` would fall off its end: nothing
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
- **Phase 3:** `GotoState`, `Yield`, and `Value` slots. `Done` keeps its meaning. architecture
  5.5's `Yield(Plain)` and `Yield(At)` are one terminator, `Yield { wait }`, with `None` for
  plain; `yield after` is a `yield at` whose deadline is computed first (the coordinator moved
  both in from phase 4), and `Rvalue::Now` reads the clock. `Yield(Flash)` can be another field.
- **Phase 4:** `Start`, `Schedule`, `Output`, and `Shared` slots.
- **Phase 6:** `Intrinsic`, which lowers to the interpreter.
- **Phase 7:** `ProgramChange` and `Yield(Flash)`.

---

## LIR: AGC instructions (`compiler::lir`)

LIR makes cost explicit. It's a list of real AGC instructions per body instance, each with its
cost in MCT from `agc::isa`. It's still symbolic: operands are slots and labels, not addresses.
Lowering (`compiler::lower`) is the only pass that knows which instructions the language
becomes.

```rust
struct Lir { instances: IndexVec<InstanceId, LirBody>, main: InstanceId, start: Vec<Item>, consts: IndexVec<ConstId, agc::arith::Words> }
struct LirBody { body: BodyId, kind: BodyKind, name: Symbol, frame: Frame, items: Vec<Item>, span: Span }
struct Frame { header: Option<CallHeader>, slots: IndexVec<SlotId, FrameSlotInfo>, scratch: u8 }   // header in subs only
struct CallHeader { ret_words: u8 }                         // 0 for a sub that returns nothing
struct FrameSlotInfo { words: u8, what: SlotUse }           // SlotUse: Param(name) | Local(name) | Temp
enum Item {
    Label(Label),
    Insn { op: agc::Op, operand: Operand, span: Option<Span> },   // Some in every body; None only in the start code
    Data(agc::Word),                                              // a word in the code: the alarm code after `TC CHKFAIL` or `TC ALARM`,
                                                                  // the group after `TC COMMIT`, the phase word after `TC PHSCHNGX`
}
enum Label {
    Entry(InstanceId), Block(InstanceId, BlockId),
    Local(InstanceId, u32),                                       // inside one statement's code: abs, a dp comparison
    Start(StartLabel),                                            // SYSMAIN, SYSDONE, SYSEXIT, and SYSCMT0 (done's commit routine)
    Commit(InstanceId),                                           // a state's commit routine
    YieldCommit(InstanceId, BlockId),                             // the commit routine of the yield ending a block
    Resume(InstanceId, BlockId),                                  // where the state goes on after that yield: a restart point
    Checkpoint(InstanceId, BlockId),                              // the start of the goto, yield or done ending a block of a
                                                                  // state: nothing jumps here; restart tests break here
}
enum Operand {
    None,
    Slot(SlotRef),          // SlotRef { instance: InstanceId, slot: FrameSlot, word: u8 }: a word of a slot, or the first of two
    Label(Label),
    Const(ConstId),         // one word or two in the constant pool, in fixed memory
    L,                      // the L register, for moving a product's lower word
    TestWord(u8),           // TESTW0 to TESTW15, which $tests::set_raw writes
    Runtime(agc::runtime::Symbol),   // a runtime symbol named by @asm: ASSRTVAL, EXIT; each is code or erasable
    Cadr(Label),            // CADR of a commit routine, a fixed word in the CADRS pool, for `CAF` before `TC COMMIT`
}
enum FrameSlot { ReturnAddress, ReturnValue, Mir(SlotId), Scratch, Committed(SlotId) }   // the first two need a call header;
                                                      // Committed(v): the committed copy of a value the state assigns
struct Lir { ..., restarts: Vec<Label> }             // restarts[i] is where phase 3 + 2i of group 1 restarts
```

**Bodies and instances.** A MIR body is the code of one function, or later of a task, verb or
initialiser. An LIR instance is a body's code for one context: from phase 4, a sub called from a
job and from an interrupt has two instances, each with its own workspace. Today there's one
body per function and one instance per body, and `Mir.body_of` and the lowering map between
them, so nothing else assumes the ids are equal.

**The calling convention** has no stack, since the AGC has none. Each body has one static
workspace in erasable memory, which is why recursion is an error. For a sub, that's its call
header (the return address, then the return value if it has one), then its MIR slots,
parameters first. A state is never called, so its workspace starts with its slots. Last come
the scratch words its code needs, if any: a division keeps its dividend and a constant divisor
there. Lowering sizes each part by its type, so LIR stands alone: emit reads only LIR and the
layout, never MIR.
- **A call** stores each argument straight into the callee's parameter slots, then does
  `TC entry`. A result is copied out of the callee's return-value slot.
- **A sub's prologue** saves the return address: `EXTEND; QXCH ra`.
- **A return** puts its value in `rv`, restores Q with `EXTEND; QXCH ra`, and does `RETURN`.
- **Commits** (semantics 6.1, docs/runtime.md section 3). Entering a state is a journaled
  commit: the staging (the arguments into `S.init`'s parameters, `TC S.init`, which fills its
  staging area) and then

  ```
  INHINT
  CAF CADR(S.commit)        # the commit routine's address, from the CADRS pool
  TC COMMIT                 # the runtime's journal: runs the routine, keeps its address
  OCT 00001                 # the group (Data)
  RELINT
  TCF S                     # the body
  ```

  `S.commit` copies each staged value into the state's values (into `Committed(v)` for a value
  the body assigns, its working copy otherwise), then `TC PHSCHNGX; OCT phase; TCF SWRETURN`.
  It is idempotent, so a restart during the commit runs it again from the top. A restart before
  `TC COMMIT` resumes the old state, which never saw the staging. The verifier allows a phase
  change only inside a commit routine (or `SYSCMT0`), and `CADR` only of one.
- **Restart phases.** Today there's one job, in restart group 1. Its phases are odd, each one
  entry in the group's `1.3SPOT` table: `SYSMAIN` is phase 3 (`PROGSTRT` sets it before it starts
  the job), and each restart point after it the next odd phase: each state's entry, and its
  yields' resume points, in body order, and last `SYSEXIT` (`done`'s, below; `Lir.phase_word`). `Lir.restarts` lists the labels; emit makes `1.3SPOT` from it, one `OCT 57777` (`-PRIO20`: negative, so the
  restart uses `NOVAC`) and `2CADR label` each. A state's entry, on a restart, first copies
  each `Committed(v)` into its working copy, so the body starts from the last checkpoint.
- **`Done`** is `TCF SYSDONE`, which commits the last phase (`SYSCMT0`, which only does
  `TC PHSCHNGX; OCT` that phase) and then goes to `SYSEXIT`'s `TC EXIT`. `SYSEXIT` is the last of
  `Lir.restarts`, so a restart after `done` ends the program again. (It was phase 0, which
  ends the group, until the restart sweep found the catch: a GOJAM between the commit and `EXIT`
  then left the program idling, never at `EXIT`. Semantics 6.3 wants phase 0 and `ENDOFJOB`, and
  phase 4 brings that back for a job that ends while others run; in phase 3 the one job's end is
  the program's, and the test runtime's `EXIT` stands for it.)
- **`Yield`** is a commit of everything the state keeps, then a restart point, then the wait:

  ```
  INHINT; CAF CADR(S.bbN.commit); TC COMMIT; OCT 00001; RELINT
  S.bbN.resume:             # in Lir.restarts, with its own phase
  (each Committed(v) into its working copy)
  CCS NEWJOB; TC CHANG1     # a bare yield: give way if a job of higher priority waits
  EXTEND; DCA deadline; TC SLEEPUNT   # or a yield at: sleep until the deadline
  TCF next
  ```

  `S.bbN.commit`, after the body's code, copies every committed value (`Body::all_values` the
  body assigns) into `Committed(v)`, then changes to the resume point's phase. The normal path
  runs through the resume point too, so the code a restart runs is the code every run does.
  The deadline is a committed value, so after a restart `SLEEPUNT` (docs/runtime.md) sleeps
  against the deadline the yield computed, not one from the restart. `NEWJOB` is never
  negative, so `CCS` either does the `TC` or skips it. A state's entry loads only its declared
  values: what a yield keeps is written before the yield. The restart points are `SYSMAIN`,
  then each state's entry and its resume points, in body and block order, each the next odd
  phase. The
  start code enters `main` with `TCF` at `SYSMAIN`, after `main.init` and its commit if `main` has
  values.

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
  records the code in `FAILREG` and, under the abort policy, ends the program; under continue
  it returns past the code word.
- **An alarm** is `TC ALARM` and its code, the same way: `ALARM` records it and always returns
  past the code word (it's also where `CHKFAIL` goes under continue).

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
  divisor goes into scratch first: `DV` reads only erasable.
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
- **A narrowing `Convert`** checks the bits it shifts out of the top, and the words it drops,
  are zero (03004). A constant folds, saturating.
- **A check range analysis removed** lowers as the plain code, and an `sp` sum keeps `TS` (it's
  a cycle cheaper than `ADS`). A division whose divisor is proven nonzero has no `CCS` test; one
  whose quotient is proven to fit skips the magnitude compare and goes straight to `DV`.
  Under `--verify-analyses` it lowers as if it weren't removed, but fails with 03077, and a
  decided branch keeps its test, with a trap on the edge the analysis ruled out (architecture 10).

**What checks cost.** In MCT, for one `let r = …` on slots, from `check_costs_match_yaagc` in
`crates/moonshot/tests/programs.rs`, which measures each on yaAGC. A failing `Checked` case runs
under `continue`, and about 45 MCT of it is `CHKFAIL` recording the code.

| Operation | `wrap` | fits (checked or `saturate`) | fails, `saturate` | fails, checked |
|---|---|---|---|---|
| `sp` `+` | 8 | 7 | 18 | 63 |
| `dp` `+` | 39 | 41 | 54 | 99 |
| `/` (to `sp<B3>`) | — | 43 | 20 (by zero) | 65 (by zero), 114 (quotient) |
| narrowing `as` | — | 11 | 21 | 66 |

With the check proven unnecessary (the `PROVEN` table, on ranged operands such as
`Tiny = int in 0..7`): an `sp` `+` costs 6, a `dp` `+` 39 (the `wrap` cost), a narrowing `as` 8,
and a `/` to `sp<B3>` 27. An `int / int` quotient always fits, so `(a / b) as int` keeps only the
zero test, at 30.

The intrinsics, measured the same way: `clamp` on `int`s costs 18 MCT when the value is between
its ends, 19 below and 22 above. A `check` that holds costs 8, one that fails 52 (with
`CHKFAIL`), and an `alarm` 40.

A checked `sp` sum is a cycle cheaper than a wrapping one: `TS` stores and tests at once, while
`ADS` needs the other operand in the destination first.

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
- each body starts with its entry label, and can't run off its end: its last instruction is a
  `TCF` or a `RETURN`;
- every instruction in a body has a span;
- `Data` only follows `TC CHKFAIL`, `TC ALARM`, `TC COMMIT` or `TC PHSCHNGX`;
- a phase change is only in a commit routine, `CADR` names only one, a restart goes to a state's
  entry or resume point or `SYSMAIN`, and only a state has committed values and checkpoints.

**Dump** of `main`. Each body's header gives its frame size in words, and the sum of its
instructions' costs. `EXTEND` is shown with the instruction it prefixes, and counted in its
cost.
```
i0: state main  // body0, frame: 3 words, every instruction once: 27 MCT
  i0:
    CAF k0
    XCH i0.s0
    CAF k1
    XCH i0.s2
    CAE i0.s0
    ADS i0.s2
    CAE i0.s2
    XCH i1.s0
    TC i1
    CAE i1.rv
    XCH i0.s1
    CAE i0.s1
    XCH i2.s0
    TC i2
    TCF SYSDONE
```
"Every instruction once" counts each instruction once, whether it runs never or a thousand
times, and not the callees. It's a sanity check, not a timing bound. For a body with no
branches or calls it is the body's time, and `straight_line_cost_matches_yaagc` in
`crates/moonshot/tests/programs.rs` checks that against yaAGC, from `SYSMAIN` to `SYSDONE` and
less the MCTs the timers' ticks took (yaAGC patch 8).

**How it grows.** Following architecture.md 5.7, in phase order:
- **Phase 2:** operands for channels and registers from the runtime interface.
- **Phase 3:** `CheckpointMark`.
- **Phase 4:** `InhibitBegin`/`InhibitEnd`. A body gets one instance per context it runs in.
- **Phase 5:** WCET, as a pass over the CFG, rebuilt from the labels and jumps (or kept per
  block, if checkpoint A settles on that), built on the same per-instruction costs.
- **Phase 6:** `Interp`, for interpretive regions.

---

## Layout and emit (`compiler::layout`, `compiler::emit`)

**Layout** makes LIR concrete. Today it's a name for every body's entry (`S` or `F` and seven
hex digits of the id, for states and subs), every workspace (`W…`), and the offset of every
frame slot in its workspace, a running sum of the words before it. Each block label that
something jumps to gets a name too (`L` and seven hex digits), and so does each local label. A
constant has its offset in the pool, one word or two. yaYUL takes one label a line, so
labels with no instruction between them (an empty block, or a block at a body's entry) share
one name. There's no overlay: every workspace has its own erasable words. Later phases add,
following architecture.md 5.8:
- simple bank placement in phase 2;
- restart tables in phase 3 (done: `CADRS`, the pool of commit routine addresses, and a name,
  `C` and seven hex digits, for each commit routine; a yield's commit routine and resume point
  are named like block labels, and a checkpoint `P` and seven hex digits, numbered apart so the
  other names don't depend on them). `points::restart_points` gives the names of
  the labels a restart test can name (`s.entry`, `s.body`, `s.commit`, `s.yield#k`,
  `s.yield#k.commit`: docs/testing.md), from the LIR and the layout;
- noun tables in phase 7;
- the interference graph, overlay and full bank placement in phase 8.

**Emit** prints yaYUL text into the program template (`crates/compiler/src/program.agc.in`) with
`format!`. The template includes the Luminary runtime (`$runtime/runtime.agc`) and supplies what a
program must (docs/runtime.md section 3); emit fills in:
- The workspaces as `ERASE` lines (`ERASE +N` for a slot of more than one word), each commented
  with its slot and offset (`# PARAMETER 'n' (+2)`).
- Each body, with its source line as a comment before the first instruction from that line.
- The start code (`SYSMAIN`, `SYSDONE`, `SYSEXIT`, `SYSCMT0`), the commit routines' `CADRS`
  pool, and the restart table entries (`1.3SPOT`) for `{restarts}`.
- The constant pool (`CONSTS`), one `OCT` a word commented with its value, and `Data` words as
  `OCT`.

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
| `ProgramModel` (5.4) | None. `Hir.main` stands in for the one program, its one job and its start state | Phase 3 |
| `main` is found through the program model | `main` must be a state with no parameters (E0109), and it's the program | Phase 3 |
| States end in `GotoState` or `Done`, and are entered by the Executive | States end in `GotoState` or `Done` and are entered through a commit. `main` is entered with `TCF` from `SYSMAIN`, and there's one job: no `job`, `shared` or nouns (decided with the coordinator, 27 Dec) | Phase 4 |
| `LabelId` | A `Label` enum: entries, MIR blocks (`Block(instance, block)`), and the start code (`Lir.start`), which has no body | — |
| LIR items are one flat list (5.7) | The same, with a label at each block. The phase-0 draft of this doc proposed keeping MIR's blocks in LIR; that's left for checkpoint A to decide, since WCET and peephole can rebuild the CFG from labels and jumps | Checkpoint A |
| `Branch { cond: Operand }` (5.6) | `cond: Cond`, either `Test(Operand)` on a `bool` or `Compare { op, l, r }`. A comparison that only decides a branch never becomes a `bool`, and lowering picks one subtraction and one `BZF`/`BZMF` for it | — (proposed as the design) |
| `Callee` (sub, runtime routine, intrinsic) | `BodyId`. The stdlib is moonshot source with `@asm` | Phase 2's `interface.moon` adds runtime routines |
| `Stmt::Asm { block: AsmId }` | One instruction per `@asm`, inline in the statement, with its effect: `@asm(effect: repeatable) OP` declares it, and a run of consecutive `@asm`s counts as one block for the once rule. Effects are only `repeatable` and `once` (semantics 6.4); a call deferred to the next commit is semantics 17.3 | Phase 2's multi-instruction `@asm` blocks, with their checks |
| Declared effects are checked against inferred ones | Nothing to check: the only declarations are `@asm`'s, which can't be checked (semantics 13), and the runtime interface's, which the compiler doesn't read yet. Subs' effects are always inferred | When the compiler reads `runtime/interface.moon`: a binding written in Moonshot gets its inferred effect compared with the one it declares |
| `Operand::Channel`, `Register` | `Operand::Runtime(Symbol)` for the runtime symbols `@asm` names, from the closed list in `agc::runtime`, each code or erasable | Phase 2, when the runtime interface declares them |
| `Check { kind, on }` statements beside the operations (5.5) | Each operation that can fail carries its handling: `ArithMode` on `+` and `-`, a `Guard` on `Div` and a narrowing `Convert`, and lowering emits the check with the operation. A separate check would have to redo the operation to see whether it failed (the `TS` skip, the magnitude compare before `DV` need its operands), and saturating needs the same code anyway. `Stmt::Fail` stays a statement, for checks that aren't one operation (`while` bounds, `check`). Range analysis removes a check with a fact keyed on its operation, `(body, Point, Check)`, and lowering emits the unchecked code for it | — (proposed as the design) |
| `clamp(x, lo: a, hi: b)` narrows its result's range to [a, b] (semantics 2.5 and the intrinsics table) | It does when both ends are constants. With an end computed as the program runs, the result has `x`'s type, and range analysis still knows its interval. Constant ends out of order are E0603; ends out of order at run time give `b`, the last comparison's | — (semantics 2.5 says the same) |
| `Facts` (5.6) holds a `Range` for each slot at each point | `analysis::ranges::Facts` holds only what the passes after it read: the checks proven unnecessary, keyed by `(body, Point, Check)`, the blocks no path reaches, the branches that always go one way, and a `CheckRecord` for every check. The intervals stay inside the analysis | When a pass needs a slot's interval: WCET's loop bounds (phase 5) |
| A `Range` is two `Fixed128` ends (5.3) | Two `i32`s in units of the representation's scale (2^-k for `sp<Bk>`). Every value a type holds is one of those, so they're exact, and a range the representation already has is `None`. The analysis's intervals are `i64`, to hold a `dp`'s | — |
| `as` between units of one dimension multiplies by the factor (semantics 2.4) | Only a factor of exactly 1 converts (`m*rad` to `m`), with no code. Any other is E0140, with the factor in a note. Literals convert exactly at compile time | When a program needs one at run time: a multiply by the factor's nearest constant, and a range check |
| Alarm codes are named constants, `alarm(ALM_NEG_ALT)` (semantics 10.1) | A literal, written in octal, `alarm(0o4001)`, or an `int` `const` whose value is one. The compiler's checks' block (030xx) and the runtime's (011xx and 012xx) are refused, so a program's alarm can't be taken for theirs (`compiler::alarm::AlarmCode`) | — |
| `Rvalue::Field { x, field }` and `Rvalue::Record { fields }` (5.5) | Operands and destinations name words of a slot: `Operand::Part` and `Place::Part`, a `Part { slot, word, ty }`. A field read is an operand, not a statement and a temp, so `a.b.c + 1` is one `AD`; a nested field is one `Part` whatever its depth; and a record literal is one assignment per field, straight into the destination. An `Option`'s payload and tag are parts the same way. Records have no constants: a literal's constant fields are each a `Use` of a `Const` | — (proposed as the design) |
| `Match { on, arms }` terminator (5.5) | None: a `match` is a chain of `Branch`es on `Compare { Eq }`, one per arm but the last. An enum is one word, its variants numbered from 0, so each test is the subtraction and `BZF` any comparison is, and lowering needs no new case. A jump table (`INDEX` then `TCF`) would be shorter for a long `match` on an enum: a pass can make one from the chain when WCET says it pays An `Option` needs no terminator either: a `Some` pattern's test is a `Compare` on a niche or a `Test` of the tag, and its binding a copy of the payload part after the test | When a `match` long enough to need a table shows up |
| A `const`'s value is computed at compile time (semantics 1, 2.1.1) | A literal, `true` or `false`, another `const`, or minus a `const` (E0125). No arithmetic, calls or record values | When a program needs a derived constant: fold `+`, `-`, `*` and `/` through the same checks as at run time, failing at compile time instead of raising an alarm |
| `v[i]` with `i` in 0..2, and `abs(v)` on a `vec` (semantics 2.1, 2.5, 3.1) | A constant index only (E0133), and no `abs` or `==` on a vec | Ranged types (an `int in 0..2` index needs no check, an `INDEX` reads it), and the interpreter for `abs` and `vec<dp>` arithmetic |
| `yield at t` arms its own Waitlist wake task and `JOBSLEEP`s, since `DELAYJOB` has only 3 slots and a relative delay (semantics 7) | The template's `SLEEPUNT` loops on `DELAYJOB` with the time left until `t`, in steps of at most 160 s. With one job, one slot is enough, and a restart re-arms it from the committed `t` the same way | Phase 4, when several jobs can sleep at once |
| The phase 3–7 terminators | `Goto`, `Branch`, `Return`, `GotoState`, `Done`, `Yield` and `Unreachable`. `Yield(Plain)` and `Yield(At)` are one `Yield { wait: Option<SlotId> }` | Phases 4 to 7 |
| Constants as typed values | MIR's `Const` is typed (a `Fixed` has its type and scale). LIR's pool holds just the words (`agc::arith::Words`), each distinct one or pair once: code needs only the bits | — |
| Constants are `Item::Data` in fixed memory (5.7) | A separate pool, `Lir.consts`, emitted as `CONSTS`. `Item::Data` exists only for the alarm code after `TC CHKFAIL` or `TC ALARM` | Phase 2's bank placement |
| Layout: `IndexVec<SlotRef, Address>` (5.8) | Per instance, a workspace name and each slot's offset in it | Phase 8's overlay |
| `typecheck` turns HIR into MIR (section 4) | `typeck` fills in HIR in place, between `resolve` and `mir_build`: `resolve` leaves the types `UNKNOWN`, the literals as written and `as` unchecked. One HIR type, not an untyped and a typed one | — |
| Each job and program has an `on_error` (semantics 10.2; architecture 5.4's `Program` and `Job`) | One policy for the whole program, `compiler::Options::on_error` (`--on-error=abort\|continue`, a test's `// on-error:` header), which only sets the template's `CHKPOL`: the code is the same under both. No `restart` (`BAILOUT`) | Phase 3's jobs and programs |
| `moonshot dump --hir/--mir/--lir/--layout` | `moonshot build --dump=hir\|mir\|lir`, as implementation-plan.md 0b says. No layout dump | The memory report (phase 8) |
| `Insn { span: Span }` | `Option<Span>`, since the start code has no source. The verifier requires `Some` in every body | — |
| Emit runs yaYUL and reads the listing (section 7) | Emit stops at text, and the runtime comes from a template | Phase 2 |
