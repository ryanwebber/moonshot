//! MIR: one control-flow graph per function, over typed slots. Evaluation order is explicit:
//! every intermediate value has a slot, every call's arguments are operands that were computed
//! before it, and every `if`, loop, `and` and `or` is blocks joined by terminators. `build` makes
//! it from HIR.

use std::{
    collections::HashSet,
    fmt::{self, Write},
};

use agc::{
    Op,
    arith::{Fixed, Precision},
};
use syntax::{
    Span, define_id,
    index::{Idx, IndexVec},
};

use crate::{
    alarm::{AlarmCode, Check},
    effect::Effect,
    hir::{ArithMode, ArithOp, CmpOp, FnId, FnKind, Guard, num_text},
    symbol::{Interner, Symbol},
    types::{EnumId, Num, OptionLayout, Ty, TyId, Types, VariantIdx},
    verify::{VerifyError, Where},
};

define_id!(pub struct SlotId, "s");
define_id!(pub struct BodyId, "body");
define_id!(pub struct BlockId, "bb");

/// The program as bodies of code. Each state and sub is one body, and each state's initialisers
/// another; tasks and verbs will be bodies too. Bodies the compiler makes have no HIR function.
pub struct Mir {
    pub bodies: IndexVec<BodyId, Body>,
    /// The body of each HIR function.
    pub body_of: IndexVec<FnId, BodyId>,
    pub main: BodyId,
}

pub struct Body {
    pub kind: BodyKind,
    /// The HIR function the body is the code of, if it has one.
    pub origin: Option<FnId>,
    /// `name` or `$module::name`, for dumps and listings.
    pub name: Symbol,
    /// `Unit` when it returns nothing.
    pub ret: TyId,
    /// The parameters are the first slots, in order. A state has none: its initialisers read them.
    pub param_count: u32,
    /// A state's initialisers, which a `goto` to it runs (semantics 6.1, rule 4). `None` for any
    /// other body.
    pub init: Option<BodyId>,
    pub slots: IndexVec<SlotId, SlotDecl>,
    /// `bb0` is the entry.
    pub blocks: IndexVec<BlockId, Block>,
    pub span: Span,
}

impl Body {
    /// The parameters' slots, in declaration order.
    pub fn params(&self) -> impl ExactSizeIterator<Item = SlotId> + use<> {
        (0..self.param_count as usize).map(SlotId::new)
    }

    /// The slots some statement writes.
    pub fn written(&self) -> HashSet<SlotId> {
        let mut written = HashSet::new();
        for block in self.blocks.iter() {
            for stmt in &block.stmts {
                match stmt {
                    Stmt::Assign { dst, .. } => {
                        written.insert(dst.slot());
                    }
                    Stmt::Call { dst: Some(dst), .. } => {
                        written.insert(*dst);
                    }
                    Stmt::Asm {
                        op,
                        operand: AsmOperand::Slot(s),
                        ..
                    } if op.writes_operand() => {
                        written.insert(*s);
                    }
                    Stmt::Call { dst: None, .. }
                    | Stmt::Asm { .. }
                    | Stmt::SetRaw { .. }
                    | Stmt::Fail { .. }
                    | Stmt::Alarm { .. } => {}
                }
            }
        }
        written
    }

    /// The declared values: a state's `[values]`, or the staged values its initialisers write.
    /// They come in the same order in both.
    pub fn values(&self) -> impl Iterator<Item = SlotId> + '_ {
        self.slots
            .iter_enumerated()
            .filter(|(_, s)| matches!(s.kind, SlotKind::Value(ValueOrigin::Declared(_))))
            .map(|(id, _)| id)
    }

    /// Every `Value` slot: the declared values, and those the compiler made one (`promote`, and
    /// each `yield at`'s deadline).
    pub fn all_values(&self) -> impl Iterator<Item = SlotId> + '_ {
        self.slots
            .iter_enumerated()
            .filter(|(_, s)| matches!(s.kind, SlotKind::Value(_)))
            .map(|(id, _)| id)
    }

    /// The blocks that end in a `yield`, in order: the `k` of a yield's restart point.
    pub fn yields(&self) -> impl Iterator<Item = BlockId> + '_ {
        self.blocks
            .iter_enumerated()
            .filter(|(_, b)| matches!(b.term, Terminator::Yield { .. }))
            .map(|(id, _)| id)
    }

    /// Which blocks a path from `bb0` reaches.
    #[must_use]
    pub fn reachable(&self) -> IndexVec<BlockId, bool> {
        let mut seen: IndexVec<BlockId, bool> = self.blocks.iter().map(|_| false).collect();
        let mut stack = vec![BlockId::new(0)];
        while let Some(b) = stack.pop() {
            if !self.blocks.contains(b) || seen[b] {
                continue;
            }
            seen[b] = true;
            stack.extend(self.blocks[b].term.successors());
        }
        seen
    }
}

/// What a body is the code of (architecture 5.5). Tasks and verbs join with the features that
/// make them.
#[derive(Debug, Clone, Copy, PartialEq, Eq)]
pub enum BodyKind {
    State,
    /// A state's initialisers: its parameters, then the staged values it computes from them, in
    /// the state's order. A `goto` runs it, so nothing calls it with `Stmt::Call`. It ends in
    /// `Return`.
    Init,
    Sub,
}

impl BodyKind {
    /// The keyword in dumps.
    #[must_use]
    pub fn keyword(self) -> &'static str {
        match self {
            BodyKind::State => "state",
            BodyKind::Init => "init",
            BodyKind::Sub => "sub",
        }
    }
}

impl From<FnKind> for BodyKind {
    fn from(kind: FnKind) -> Self {
        match kind {
            FnKind::State => BodyKind::State,
            FnKind::Sub => BodyKind::Sub,
        }
    }
}

pub struct SlotDecl {
    pub ty: TyId,
    pub kind: SlotKind,
    pub span: Span,
}

#[derive(Debug, Clone, Copy, PartialEq, Eq)]
pub enum SlotKind {
    Param(Symbol),
    /// A `let` or a `for` counter.
    Local(Symbol),
    /// A `var`. Range analysis knows it only by its type's range after it's assigned (semantics
    /// 3.2), so every write to one is its final value: never an intermediate one.
    Var(Symbol),
    /// An intermediate value: the result of an operator or a call, or a loop's bound.
    Temp,
    /// One of a state's values (semantics 6.1), or in an `Init` body, the staged value for it.
    /// It keeps its value across a restart: a state's body works on a copy of it, which each
    /// checkpoint commits.
    Value(ValueOrigin),
}

/// Why a state has a value.
#[derive(Debug, Clone, Copy, PartialEq, Eq)]
pub enum ValueOrigin {
    /// Declared in its `[values]`.
    Declared(Symbol),
    /// A slot of this kind, live across a `yield`, which a restart there must find as it was
    /// (semantics 16.3): `promote` makes it a value. Range analysis knows it as it would the slot.
    Promoted(Promoted),
    /// The time a `yield at` waits until, which a restart there waits until again.
    Deadline,
}

/// What a promoted value was.
#[derive(Debug, Clone, Copy, PartialEq, Eq)]
pub enum Promoted {
    Local(Symbol),
    Var(Symbol),
    Temp,
}

impl ValueOrigin {
    /// Whether range analysis knows the value only by its type's range once it's written, as a
    /// `var`'s: a declared value, which a commit may give any value of its type, or a promoted
    /// `var`.
    #[must_use]
    pub fn by_type(self) -> bool {
        matches!(self, ValueOrigin::Declared(_) | ValueOrigin::Promoted(Promoted::Var(_)))
    }
}

/// Statements, then the terminator that says where control goes next. A block has no span of
/// its own: its statements and terminator each have one.
pub struct Block {
    pub stmts: Vec<Stmt>,
    pub term: Terminator,
}

pub enum Stmt {
    Assign {
        dst: Place,
        rv: Rvalue,
        span: Span,
    },
    /// `args` are in the callee's parameter order. `dst` is set when the callee returns a value.
    Call {
        dst: Option<SlotId>,
        callee: BodyId,
        args: Vec<Operand>,
        span: Span,
    },
    /// One instruction, with the effect it declares.
    Asm {
        op: Op,
        operand: AsmOperand,
        effect: Effect,
        span: Span,
    },
    /// `$tests::set_raw`: stores the words of `value`, a number, in the test words from `slot` on.
    SetRaw {
        slot: u8,
        value: Operand,
        span: Span,
    },
    /// A check failed: records its alarm. Under the abort policy the program ends here; under
    /// continue, it goes on with the next statement.
    Fail {
        check: Check,
        span: Span,
    },
    /// `alarm(code)`: records the alarm and goes on, whatever the error policy.
    Alarm {
        code: AlarmCode,
        span: Span,
    },
}

impl Stmt {
    #[must_use]
    pub fn span(&self) -> Span {
        match self {
            Stmt::Assign { span, .. }
            | Stmt::Call { span, .. }
            | Stmt::Asm { span, .. }
            | Stmt::SetRaw { span, .. }
            | Stmt::Fail { span, .. }
            | Stmt::Alarm { span, .. } => *span,
        }
    }
}

#[derive(Debug, Clone, PartialEq, Eq)]
pub enum AsmOperand {
    None,
    Runtime(agc::runtime::Symbol),
    Slot(SlotId),
}

#[derive(Clone)]
pub enum Rvalue {
    Use(Operand),
    /// `-x`, on a number. It always fits: ones' complement is symmetric.
    Neg(Operand),
    /// `abs(x)`, on a number. It always fits, for the same reason.
    Abs(Operand),
    /// `+` or `-`: both operands and the result have the same number type.
    Binary {
        op: ArithOp,
        mode: ArithMode,
        l: Operand,
        r: Operand,
    },
    /// The exact product, a `dp` at the sum of the scales (semantics 3.1). At least one operand
    /// is an `sp`.
    Mul {
        l: Operand,
        r: Operand,
    },
    /// The quotient, an `sp` at the destination's scale. The divisor is an `sp`. A divisor of
    /// ±0, or a quotient the destination doesn't hold, is handled as `guard` says.
    Div {
        l: Operand,
        r: Operand,
        guard: Guard,
    },
    /// A number converted to the destination's number type: its value, rounded towards zero to
    /// the destination's resolution. `guard` is how a value the destination doesn't hold is
    /// handled, and `None` for a widening, which always fits.
    Convert {
        value: Operand,
        guard: Option<Guard>,
    },
    /// `$clock::now()`: the mission clock, a `time`.
    Now,
}

impl Rvalue {
    /// The same operation on the operands `f` gives for each of these.
    #[must_use]
    pub fn map_operands(self, mut f: impl FnMut(Operand) -> Operand) -> Rvalue {
        match self {
            Rvalue::Use(x) => Rvalue::Use(f(x)),
            Rvalue::Now => Rvalue::Now,
            Rvalue::Neg(x) => Rvalue::Neg(f(x)),
            Rvalue::Abs(x) => Rvalue::Abs(f(x)),
            Rvalue::Binary { op, mode, l, r } => Rvalue::Binary {
                op,
                mode,
                l: f(l),
                r: f(r),
            },
            Rvalue::Mul { l, r } => Rvalue::Mul { l: f(l), r: f(r) },
            Rvalue::Div { l, r, guard } => Rvalue::Div { l: f(l), r: f(r), guard },
            Rvalue::Convert { value, guard } => Rvalue::Convert { value: f(value), guard },
        }
    }
}

/// Words of a slot that hold a value of their own: a field of a record, or of a record in one,
/// or an `Option`'s payload or tag.
/// `word` is how far into the slot it starts, and `ty` is its type, which says how many words
/// it has.
#[derive(Debug, Clone, Copy, PartialEq, Eq)]
pub struct Part {
    pub slot: SlotId,
    pub word: u8,
    pub ty: TyId,
}

impl fmt::Display for Part {
    fn fmt(&self, f: &mut fmt::Formatter<'_>) -> fmt::Result {
        write!(f, "{}[{}]", self.slot, self.word)
    }
}

/// Where an assignment writes: a whole slot, or a part of one.
#[derive(Debug, Clone, Copy, PartialEq, Eq)]
pub enum Place {
    Slot(SlotId),
    Part(Part),
}

impl Place {
    /// The slot it's in.
    #[must_use]
    pub fn slot(self) -> SlotId {
        match self {
            Place::Slot(s) | Place::Part(Part { slot: s, .. }) => s,
        }
    }

    /// Reading it.
    #[must_use]
    pub fn operand(self) -> Operand {
        match self {
            Place::Slot(s) => Operand::Slot(s),
            Place::Part(p) => Operand::Part(p),
        }
    }
}

impl fmt::Display for Place {
    fn fmt(&self, f: &mut fmt::Formatter<'_>) -> fmt::Result {
        match self {
            Place::Slot(s) => s.fmt(f),
            Place::Part(p) => p.fmt(f),
        }
    }
}

#[derive(Debug, Clone, Copy, PartialEq, Eq)]
pub enum Operand {
    Slot(SlotId),
    Part(Part),
    Const(Const),
}

/// A value known when the program is compiled.
#[derive(Debug, Clone, Copy, PartialEq, Eq)]
pub enum Const {
    Bool(bool),
    Num(Fixed),
    /// A variant of an enum, whose word is its index.
    Enum(EnumId, VariantIdx),
    /// `None` of an `Option` of this payload type, one that has a word to spare for it
    /// (`OptionLayout::Niche`). An `Option` with a tag has no constant: its `None` is its tag.
    None(TyId),
}

impl Operand {
    /// The slot it reads, if it reads one.
    #[must_use]
    pub fn slot(self) -> Option<SlotId> {
        match self {
            Operand::Slot(s) | Operand::Part(Part { slot: s, .. }) => Some(s),
            Operand::Const(_) => None,
        }
    }
}

impl Const {
    /// Its type.
    #[must_use]
    pub fn ty(self) -> Ty {
        match self {
            Const::Bool(_) => Ty::Bool,
            Const::Num(n) => Ty::Num(Num::plain(n.ty())),
            Const::Enum(e, _) => Ty::Enum(e),
            Const::None(payload) => Ty::Option(payload),
        }
    }
}

/// The condition of a branch. Architecture 5.6 sketches a branch on an operand; a comparison
/// is its own kind so that lowering can branch on the difference directly, without making a
/// `bool` first.
#[derive(Debug, Clone, Copy, PartialEq, Eq)]
pub enum Cond {
    /// A `bool`: true when it's +1.
    Test(Operand),
    /// Two numbers of one type, or two `bool`s for `==` and `!=`.
    Compare { op: CmpOp, l: Operand, r: Operand },
}

pub enum Terminator {
    Goto {
        target: BlockId,
        span: Span,
    },
    Branch {
        cond: Cond,
        then: BlockId,
        else_: BlockId,
        span: Span,
    },
    /// A sub returns to its caller.
    Return {
        value: Option<Operand>,
        span: Span,
    },
    /// A state is done: its job ends, with a commit to phase 0 so a restart doesn't start it
    /// again. With one job, that ends the program.
    Done {
        span: Span,
    },
    /// `goto state(args)`: a checkpoint. `args` are in the parameters' order of `state`'s
    /// initialisers, evaluated in the old state; then the initialisers stage the new values, a
    /// journaled commit makes them and the new restart phase current, and `state`'s body starts
    /// afresh (semantics 6.1, rule 4). A restart before the commit resumes the old state.
    GotoState {
        state: BodyId,
        args: Vec<Operand>,
        span: Span,
    },
    /// `yield;`, or `yield at t;` with `wait` the `Deadline` value holding `t`: a checkpoint, only
    /// in a state. A journaled commit makes the state's working values its committed ones (those
    /// `promote` made, and the deadline, too) and the yield's restart phase current; then the
    /// job gives way to a job of higher priority, or sleeps until the deadline; then `next`. A
    /// restart after the commit comes back here, with the committed values, and gives way or
    /// sleeps again: against the committed deadline, not from the restart.
    Yield {
        wait: Option<SlotId>,
        next: BlockId,
        span: Span,
    },
    /// No path reaches here. `span` is where the code would fall through: the end of the
    /// body, for a block after the last `return`.
    Unreachable {
        span: Span,
    },
}

impl Terminator {
    /// The blocks control can go to next.
    #[must_use]
    pub fn successors(&self) -> Vec<BlockId> {
        match self {
            Terminator::Goto { target, .. } | Terminator::Yield { next: target, .. } => vec![*target],
            Terminator::Branch { then, else_, .. } => vec![*then, *else_],
            Terminator::Return { .. }
            | Terminator::Done { .. }
            | Terminator::GotoState { .. }
            | Terminator::Unreachable { .. } => Vec::new(),
        }
    }

    #[must_use]
    pub fn span(&self) -> Span {
        match self {
            Terminator::Goto { span, .. }
            | Terminator::Branch { span, .. }
            | Terminator::Return { span, .. }
            | Terminator::Done { span }
            | Terminator::GotoState { span, .. }
            | Terminator::Yield { span, .. }
            | Terminator::Unreachable { span } => *span,
        }
    }
}

impl Block {
    /// An empty block whose terminator isn't known yet.
    #[must_use]
    pub fn new(span: Span) -> Self {
        Block {
            stmts: Vec::new(),
            term: Terminator::Unreachable { span },
        }
    }
}

impl Mir {
    /// The stable text form behind `--dump=mir`.
    #[must_use]
    pub fn dump(&self, interner: &Interner, types: &Types) -> String {
        let names = Names { interner, types };
        let mut out = String::new();
        for (id, body) in self.bodies.iter_enumerated() {
            let params: Vec<String> = body.params().map(|p| p.to_string()).collect();
            let ret = if body.ret == TyId::UNIT {
                String::new()
            } else {
                format!(" -> {}", types.display(body.ret))
            };
            let main = if id == self.main { "  // main" } else { "" };
            let _ = writeln!(
                out,
                "{id}: {} {}({}){ret}{main}",
                body.kind.keyword(),
                interner.get(body.name),
                params.join(", ")
            );
            for (slot, decl) in body.slots.iter_enumerated() {
                let what = match decl.kind {
                    SlotKind::Param(name) => format!("param {}", interner.get(name)),
                    SlotKind::Local(name) => format!("local {}", interner.get(name)),
                    SlotKind::Var(name) => format!("var {}", interner.get(name)),
                    SlotKind::Temp => "temp".to_string(),
                    SlotKind::Value(ValueOrigin::Declared(name)) => format!("value {}", interner.get(name)),
                    SlotKind::Value(ValueOrigin::Promoted(Promoted::Local(name))) => {
                        format!("value, promoted local {}", interner.get(name))
                    }
                    SlotKind::Value(ValueOrigin::Promoted(Promoted::Var(name))) => {
                        format!("value, promoted var {}", interner.get(name))
                    }
                    SlotKind::Value(ValueOrigin::Promoted(Promoted::Temp)) => "value, promoted temp".to_string(),
                    SlotKind::Value(ValueOrigin::Deadline) => "value, deadline".to_string(),
                };
                let _ = writeln!(out, "    {slot}: {}  // {what}", types.display(decl.ty));
            }
            for (block, b) in body.blocks.iter_enumerated() {
                let _ = writeln!(out, "  {block}:");
                for stmt in &b.stmts {
                    let _ = writeln!(out, "    {}", self.stmt_text(stmt, names));
                }
                let _ = writeln!(out, "    {}", term_text(&b.term, names));
            }
        }
        out
    }

    fn stmt_text(&self, stmt: &Stmt, names: Names<'_>) -> String {
        let interner = names.interner;
        match stmt {
            Stmt::Assign { dst, rv, .. } => match rv {
                Rvalue::Use(op) => format!("{dst} = {}", operand_text(op, Some(names))),
                Rvalue::Neg(op) => format!("{dst} = neg {}", operand_text(op, Some(names))),
                Rvalue::Abs(op) => format!("{dst} = abs {}", operand_text(op, Some(names))),
                Rvalue::Now => format!("{dst} = $clock::now"),
                Rvalue::Binary { op, mode, l, r } => {
                    let op = match op {
                        ArithOp::Add => "add",
                        ArithOp::Sub => "sub",
                    };
                    let mode = match mode {
                        ArithMode::Checked => "checked",
                        ArithMode::Saturate => "saturate",
                        ArithMode::Wrap => "wrap",
                    };
                    format!(
                        "{dst} = {op}.{mode} {}, {}",
                        operand_text(l, Some(names)),
                        operand_text(r, Some(names))
                    )
                }
                Rvalue::Mul { l, r } => format!(
                    "{dst} = mul {}, {}",
                    operand_text(l, Some(names)),
                    operand_text(r, Some(names))
                ),
                Rvalue::Div { l, r, guard } => {
                    let guard = guard_text(*guard);
                    format!(
                        "{dst} = div.{guard} {}, {}",
                        operand_text(l, Some(names)),
                        operand_text(r, Some(names))
                    )
                }
                Rvalue::Convert { value, guard: None } => format!("{dst} = convert {}", operand_text(value, Some(names))),
                Rvalue::Convert {
                    value,
                    guard: Some(guard),
                } => format!("{dst} = convert.{} {}", guard_text(*guard), operand_text(value, Some(names))),
            },
            Stmt::Call { dst, callee, args, .. } => {
                let args: Vec<String> = args.iter().map(|a| operand_text(a, Some(names))).collect();
                let call = format!(
                    "call {callee} {}({})",
                    interner.get(self.bodies[*callee].name),
                    args.join(", ")
                );
                match dst {
                    Some(dst) => format!("{dst} = {call}"),
                    None => call,
                }
            }
            Stmt::Asm { op, operand, effect, .. } => {
                let asm = match effect {
                    Effect::Once => "asm",
                    Effect::Repeatable => "asm(repeatable)",
                };
                match operand {
                    AsmOperand::None => format!("{asm} {op}"),
                    AsmOperand::Runtime(symbol) => format!("{asm} {op} {symbol}"),
                    AsmOperand::Slot(slot) => format!("{asm} {op} ({slot})"),
                }
            }
            Stmt::SetRaw { slot, value, .. } => format!("set_raw {slot}, {}", operand_text(value, Some(names))),
            Stmt::Fail { check, .. } => format!("fail {} ({:05o})", check.name(), check.code()),
            Stmt::Alarm { code, .. } => format!("alarm ({code})"),
        }
    }

    /// Checks the invariants later passes rely on, and returns every one that's broken. A
    /// failure is a compiler bug. Checking goes on after a broken statement or terminator.
    pub fn verify(&self, types: &Types) -> Vec<VerifyError> {
        let mut errors = Vec::new();
        if !self.bodies.contains(self.main) {
            errors.push(VerifyError::new(
                Where::Mir(None),
                format!("main {} doesn't exist", self.main),
            ));
        }
        for (id, body) in self.bodies.iter_enumerated() {
            let fail = |what: String| VerifyError::new(Where::Mir(Some(id)), what);
            // An initialiser's function is its state, whose body points at it.
            let owner = match body.kind {
                BodyKind::Init => body.origin.and_then(|f| self.body_of.get(f)).copied(),
                _ => Some(id),
            };
            if let Some(f) = body.origin
                && body.kind != BodyKind::Init
                && self.body_of.get(f) != Some(&id)
            {
                errors.push(fail(format!("isn't the body of its function {f}")));
            }
            if body.kind == BodyKind::Init && owner.and_then(|o| self.bodies.get(o)).and_then(|o| o.init) != Some(id) {
                errors.push(fail("is the initialisers of no state".to_string()));
            }
            if let Some(init) = body.init {
                let ok = body.kind == BodyKind::State
                    && self.bodies.get(init).is_some_and(|i| {
                        i.kind == BodyKind::Init
                            && i.origin == body.origin
                            && i.values().count() == body.values().count()
                            && i.values().zip(body.values()).all(|(a, b)| i.slots[a].ty == body.slots[b].ty)
                    });
                if !ok {
                    errors.push(fail(format!("{init} isn't initialisers for this state's values")));
                }
            }
            if body.kind != BodyKind::State && body.kind != BodyKind::Init && body.all_values().next().is_some() {
                errors.push(fail("only a state and its initialisers have values".to_string()));
            }
            if body.kind != BodyKind::State && body.all_values().count() != body.values().count() {
                errors.push(fail("a value of initialisers isn't declared".to_string()));
            }
            let is_param = |d: &SlotDecl| matches!(d.kind, SlotKind::Param(_));
            let params = body.slots.iter().take_while(|d| is_param(d)).count();
            if params != body.params().len() || body.slots.iter().skip(params).any(is_param) {
                errors.push(fail("the parameters aren't the first slots".to_string()));
            }
            if body.blocks.is_empty() {
                errors.push(fail("no entry block".to_string()));
            }
            let reachable = body.reachable();
            let v = BodyVerifier { mir: self, body, types };
            for (block, b) in body.blocks.iter_enumerated() {
                let checks = b.stmts.iter().map(|s| v.stmt(s)).chain([v.term(&b.term)]);
                for what in checks.filter_map(Result::err) {
                    errors.push(fail(what).in_block(block));
                }
                if reachable[block] && matches!(b.term, Terminator::Unreachable { .. }) {
                    errors.push(fail("a reachable block ends in unreachable".to_string()).in_block(block));
                }
            }
        }
        errors
    }
}

/// `ty` with no unit and no range. Units were checked by `typeck` and generate no code (semantics
/// 2.2), and a constant has none, so the MIR's types are compared without them. So are ranges:
/// `typeck` checked that a value converts to its place's range, and the MIR that puts one in a
/// narrower range (`clamp`, a ranged `as`) tests it first, which a type can't say.
fn erased(ty: Ty) -> Ty {
    match ty {
        Ty::Num(n) => Ty::Num(Num::plain(n.repr)),
        ty => ty,
    }
}

/// Checks one body's statements and terminators against its slots' types.
struct BodyVerifier<'a> {
    mir: &'a Mir,
    body: &'a Body,
    types: &'a Types,
}

impl BodyVerifier<'_> {
    /// A slot's type, without its unit: see [`erased`].
    fn slot(&self, s: SlotId) -> Result<Ty, String> {
        self.body
            .slots
            .get(s)
            .map(|d| erased(self.types.get(d.ty)))
            .ok_or_else(|| format!("unknown slot {s}"))
    }

    fn operand(&self, op: &Operand) -> Result<Ty, String> {
        match op {
            Operand::Slot(s) => self.slot(*s),
            Operand::Part(p) => self.part(*p),
            Operand::Const(Const::Enum(e, v)) if v.index() >= self.types.enum_def(*e).variants.len() => {
                Err(format!("{e} has no variant {v}"))
            }
            Operand::Const(Const::None(payload)) if !self.has_niche(*payload) => {
                Err(format!("an Option of {payload} has no None constant"))
            }
            Operand::Const(c) => Ok(c.ty()),
        }
    }

    /// The number type of an operand, or why it isn't one.
    fn num(&self, op: &Operand) -> Result<agc::arith::Ty, String> {
        self.operand(op)?
            .num()
            .ok_or_else(|| format!("{} isn't a number", operand_text(op, None)))
    }

    /// Whether an `Option` of `payload` keeps `None` in a word its payload doesn't use.
    fn has_niche(&self, payload: TyId) -> bool {
        matches!(self.types.option_layout(payload), OptionLayout::Niche { .. })
    }

    /// A part's type, without its unit, if it's a part of its slot.
    fn part(&self, p: Part) -> Result<Ty, String> {
        self.slot(p.slot)?;
        if !self.types.has_part(self.body.slots[p.slot].ty, u32::from(p.word), p.ty) {
            return Err(format!("{p} isn't a part of {}", p.slot));
        }
        Ok(erased(self.types.get(p.ty)))
    }

    fn written(&self, dst: Place) -> Result<Ty, String> {
        let s = dst.slot();
        let ty = self.operand(&dst.operand())?;
        if matches!(self.body.slots[s].kind, SlotKind::Param(_)) {
            return Err(format!("writes parameter {s}"));
        }
        Ok(ty)
    }

    fn stmt(&self, stmt: &Stmt) -> Result<(), String> {
        match stmt {
            Stmt::Assign { dst, rv, .. } => self.assign(*dst, rv),
            Stmt::Call { dst, callee, args, .. } => {
                let Some(callee_body) = self.mir.bodies.get(*callee) else {
                    return Err(format!("call to unknown {callee}"));
                };
                if args.len() != callee_body.params().len() {
                    return Err(format!("call to {callee} has the wrong number of arguments"));
                }
                if dst.is_some() != (callee_body.ret != TyId::UNIT) {
                    return Err(format!("call to {callee}: result slot doesn't match its return type"));
                }
                if let Some(dst) = dst
                    && self.written(Place::Slot(*dst))? != erased(self.types.get(callee_body.ret))
                {
                    return Err(format!("call to {callee}: result slot has the wrong type"));
                }
                for (arg, param) in args.iter().zip(callee_body.params()) {
                    if self.operand(arg)? != erased(self.types.get(callee_body.slots[param].ty)) {
                        return Err(format!("call to {callee}: an argument has the wrong type"));
                    }
                }
                Ok(())
            }
            Stmt::Asm { op, operand, .. } => {
                if let AsmOperand::Slot(s) = operand {
                    if op.writes_operand() {
                        self.written(Place::Slot(*s))?;
                    } else {
                        self.slot(*s)?;
                    }
                }
                Ok(())
            }
            Stmt::SetRaw { slot, value, .. } => {
                let words = Num::plain(self.num(value)?).words();
                if u32::from(*slot) + words > u32::from(crate::TEST_WORDS) {
                    return Err(format!("set_raw at {slot} goes past the test words"));
                }
                Ok(())
            }
            Stmt::Fail { .. } | Stmt::Alarm { .. } => Ok(()),
        }
    }

    fn assign(&self, dst: Place, rv: &Rvalue) -> Result<(), String> {
        let want = self.written(dst)?;
        let wrong = || Err(format!("assignment to {dst} has the wrong type"));
        match rv {
            Rvalue::Use(op) => {
                if self.operand(op)? != want {
                    return wrong();
                }
            }
            Rvalue::Now => {
                if want.num() != Some(Num::time().repr) {
                    return wrong();
                }
            }
            Rvalue::Neg(op) | Rvalue::Abs(op) | Rvalue::Binary { l: op, .. } => {
                if Ty::Num(Num::plain(self.num(op)?)) != want {
                    return wrong();
                }
                if let Rvalue::Binary { r, .. } = rv
                    && self.operand(r)? != want
                {
                    return wrong();
                }
            }
            Rvalue::Mul { l, r } => {
                let (a, b) = (self.num(l)?, self.num(r)?);
                if a.precision == Precision::Double && b.precision == Precision::Double {
                    return Err("a product of two dps".to_string());
                }
                let scale = i32::from(a.scale.exponent()) + i32::from(b.scale.exponent());
                if want
                    .num()
                    .is_none_or(|t| t.precision != Precision::Double || i32::from(t.scale.exponent()) != scale)
                {
                    return Err(format!("the product into {dst} isn't a dp at B{scale}"));
                }
            }
            Rvalue::Div { l, r, .. } => {
                self.num(l)?;
                if self.num(r)?.precision != Precision::Single {
                    return Err("a division by a dp".to_string());
                }
                if want.num().is_none_or(|t| t.precision != Precision::Single) {
                    return Err(format!("the quotient into {dst} isn't an sp"));
                }
            }
            Rvalue::Convert { value, guard } => {
                let from = self.num(value)?;
                let Some(to) = want.num() else {
                    return Err(format!("a conversion into {dst}, which isn't a number"));
                };
                if guard.is_none() && !to.holds(from) {
                    return Err(format!("an unguarded conversion from {from} to {to}"));
                }
            }
        }
        Ok(())
    }

    fn term(&self, term: &Terminator) -> Result<(), String> {
        let body = self.body;
        match (term, body.kind) {
            (Terminator::Return { .. }, BodyKind::State) => return Err("a state returns".to_string()),
            (Terminator::Done { .. }, BodyKind::Sub) => return Err("a sub is done".to_string()),
            (Terminator::Done { .. }, BodyKind::Init) => return Err("initialisers are done".to_string()),
            (Terminator::GotoState { .. }, BodyKind::Sub) => return Err("a sub has a goto".to_string()),
            (Terminator::GotoState { .. }, BodyKind::Init) => return Err("initialisers have a goto".to_string()),
            (Terminator::Yield { .. }, BodyKind::Sub | BodyKind::Init) => {
                return Err("only a state yields".to_string());
            }
            _ => {}
        }
        for target in term.successors() {
            if !body.blocks.contains(target) {
                return Err(format!("goes to unknown {target}"));
            }
        }
        match term {
            Terminator::Return { value, .. } => {
                if value.is_some() != (body.ret != TyId::UNIT) {
                    return Err("return doesn't match the return type".to_string());
                }
                if let Some(v) = value
                    && self.operand(v)? != erased(self.types.get(body.ret))
                {
                    return Err("return value has the wrong type".to_string());
                }
            }
            Terminator::Branch { cond, .. } => match cond {
                Cond::Test(op) => {
                    if self.operand(op)? != Ty::Bool {
                        return Err("a branch tests something that isn't a bool".to_string());
                    }
                }
                Cond::Compare { op, l, r } => {
                    let (l, r) = (self.operand(l)?, self.operand(r)?);
                    if l != r {
                        return Err("a comparison's operands have different types".to_string());
                    }
                    let fits = match l {
                        Ty::Num(_) => true,
                        Ty::Bool | Ty::Enum(_) => !op.is_ordering(),
                        // Only against `None`, which is a word no payload has.
                        Ty::Option(payload) => !op.is_ordering() && self.has_niche(payload),
                        Ty::Unit | Ty::Error | Ty::Unknown | Ty::Record(_) | Ty::Vec(_) => false,
                    };
                    if !fits {
                        return Err(format!("`{}` can't compare its operands' type", op.symbol()));
                    }
                }
            },
            Terminator::GotoState { state, args, .. } => {
                let Some(target) = self.mir.bodies.get(*state) else {
                    return Err(format!("goto to unknown {state}"));
                };
                if target.kind != BodyKind::State {
                    return Err(format!("goto to {state}, which isn't a state"));
                }
                let params: Vec<TyId> = match target.init {
                    Some(init) => {
                        let init = &self.mir.bodies[init];
                        init.params().map(|p| init.slots[p].ty).collect()
                    }
                    None => Vec::new(),
                };
                if args.len() != params.len() {
                    return Err(format!("goto to {state} has the wrong number of arguments"));
                }
                for (arg, ty) in args.iter().zip(params) {
                    if self.operand(arg)? != erased(self.types.get(ty)) {
                        return Err(format!("goto to {state}: an argument has the wrong type"));
                    }
                }
            }
            Terminator::Yield {
                wait: Some(deadline), ..
            } => {
                let Some(decl) = body.slots.get(*deadline) else {
                    return Err(format!("yield waits until unknown {deadline}"));
                };
                if decl.kind != SlotKind::Value(ValueOrigin::Deadline) || !self.types.is_time(decl.ty) {
                    return Err(format!("yield waits until {deadline}, which isn't a deadline"));
                }
            }
            Terminator::Goto { .. }
            | Terminator::Done { .. }
            | Terminator::Yield { wait: None, .. }
            | Terminator::Unreachable { .. } => {}
        }
        Ok(())
    }
}

fn guard_text(guard: Guard) -> &'static str {
    match guard {
        Guard::Checked => "checked",
        Guard::Saturate => "saturate",
    }
}

/// The names a dump writes enums' variants with.
#[derive(Clone, Copy)]
struct Names<'a> {
    interner: &'a Interner,
    types: &'a Types,
}

/// An operand as the dump writes it. Without `names`, a variant is written with ids.
fn operand_text(op: &Operand, names: Option<Names<'_>>) -> String {
    match op {
        Operand::Slot(s) => s.to_string(),
        Operand::Part(p) => p.to_string(),
        Operand::Const(Const::Bool(b)) => b.to_string(),
        Operand::Const(Const::Num(n)) => num_text(*n),
        Operand::Const(Const::None(_)) => "None".to_string(),
        Operand::Const(Const::Enum(e, v)) => match names {
            Some(n) => {
                let def = n.types.enum_def(*e);
                format!("{}::{}", def.text, n.interner.get(def.variants[*v]))
            }
            None => format!("{e}::{v}"),
        },
    }
}

fn cond_text(cond: &Cond, names: Names<'_>) -> String {
    match cond {
        Cond::Test(op) => operand_text(op, Some(names)),
        Cond::Compare { op, l, r } => format!(
            "{} {} {}",
            operand_text(l, Some(names)),
            op.symbol(),
            operand_text(r, Some(names))
        ),
    }
}

fn term_text(term: &Terminator, names: Names<'_>) -> String {
    match term {
        Terminator::Goto { target, .. } => format!("goto {target}"),
        Terminator::Branch { cond, then, else_, .. } => {
            format!("if {} goto {then} else {else_}", cond_text(cond, names))
        }
        Terminator::Return { value: None, .. } => "return".to_string(),
        Terminator::Return { value: Some(op), .. } => format!("return {}", operand_text(op, Some(names))),
        Terminator::Done { .. } => "done".to_string(),
        Terminator::GotoState { state, args, .. } => {
            let args: Vec<String> = args.iter().map(|a| operand_text(a, Some(names))).collect();
            format!("goto state {state}({})", args.join(", "))
        }
        Terminator::Yield { wait: None, next, .. } => format!("yield -> {next}"),
        Terminator::Yield {
            wait: Some(deadline),
            next,
            ..
        } => format!("yield at {deadline} -> {next}"),
        Terminator::Unreachable { .. } => "unreachable".to_string(),
    }
}
