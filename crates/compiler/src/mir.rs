//! MIR: one control-flow graph per function, over typed slots. Evaluation order is explicit:
//! every intermediate value has a slot, every call's arguments are operands that were computed
//! before it, and every `if`, loop, `and` and `or` is blocks joined by terminators. `build` makes
//! it from HIR.

use std::fmt::Write;

use agc::Op;
use syntax::{
    Span, define_id,
    index::{Idx, IndexVec},
};

use crate::{
    alarm::Check,
    hir::{ArithOp, CmpOp, FnId, FnKind},
    symbol::{Interner, Symbol},
    types::{TyId, Types},
    verify::{VerifyError, Where},
};

define_id!(pub struct SlotId, "s");
define_id!(pub struct BodyId, "body");
define_id!(pub struct BlockId, "bb");

/// The program as bodies of code. Each state and sub is one body today; tasks, verbs and
/// initialisers will be bodies too, and bodies the compiler makes have no HIR function.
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
    /// The parameters are the first slots, in order.
    pub param_count: u32,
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

/// What a body is the code of (architecture 5.5). Tasks, verbs and initialisers join with the
/// features that make them.
#[derive(Debug, Clone, Copy, PartialEq, Eq)]
pub enum BodyKind {
    State,
    Sub,
}

impl BodyKind {
    /// The keyword in dumps.
    #[must_use]
    pub fn keyword(self) -> &'static str {
        match self {
            BodyKind::State => "state",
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
    /// A `let`, a `var` or a `for` counter.
    Local(Symbol),
    /// An intermediate value: the result of an operator or a call, or a loop's bound.
    Temp,
}

/// Statements, then the terminator that says where control goes next. A block has no span of
/// its own: its statements and terminator each have one.
pub struct Block {
    pub stmts: Vec<Stmt>,
    pub term: Terminator,
}

pub enum Stmt {
    Assign {
        dst: SlotId,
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
    Asm {
        op: Op,
        operand: AsmOperand,
        span: Span,
    },
    /// A check failed: records its alarm. Under the abort policy the program ends here; under
    /// continue, it goes on with the next statement.
    Fail {
        check: Check,
        span: Span,
    },
}

#[derive(Debug, Clone, PartialEq, Eq)]
pub enum AsmOperand {
    None,
    Runtime(agc::runtime::Symbol),
    Slot(SlotId),
}

pub enum Rvalue {
    Use(Operand),
    /// `-x`, on an `int`. It always fits: ones' complement is symmetric.
    Neg(Operand),
    Binary {
        op: ArithOp,
        mode: ArithMode,
        l: Operand,
        r: Operand,
    },
}

/// What happens when a result doesn't fit. Phase 0 has only `Wrap`, which is what the hardware
/// does today; `Checked` and `Saturate` arrive with the arithmetic rules in phase 1.
#[derive(Debug, Clone, Copy, PartialEq, Eq)]
pub enum ArithMode {
    Wrap,
}

#[derive(Debug, Clone, Copy, PartialEq, Eq)]
pub enum Operand {
    Slot(SlotId),
    /// A whole number in one word: an `int`, or a `bool` as +0 or +1.
    Const(i16),
}

/// The condition of a branch. Architecture 5.6 sketches a branch on an operand; a comparison
/// is its own kind so that lowering can branch on the difference directly, without making a
/// `bool` first.
#[derive(Debug, Clone, Copy, PartialEq, Eq)]
pub enum Cond {
    /// A `bool`: true when it's +1.
    Test(Operand),
    /// Two `int`s, or two `bool`s for `==` and `!=`.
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
    /// A state is done: its job ends. With one job and no states to go to yet, that ends the
    /// program.
    Done {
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
            Terminator::Goto { target, .. } => vec![*target],
            Terminator::Branch { then, else_, .. } => vec![*then, *else_],
            Terminator::Return { .. } | Terminator::Done { .. } | Terminator::Unreachable { .. } => Vec::new(),
        }
    }

    #[must_use]
    pub fn span(&self) -> Span {
        match self {
            Terminator::Goto { span, .. }
            | Terminator::Branch { span, .. }
            | Terminator::Return { span, .. }
            | Terminator::Done { span }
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
                    SlotKind::Temp => "temp".to_string(),
                };
                let _ = writeln!(out, "    {slot}: {}  // {what}", types.get(decl.ty));
            }
            for (block, b) in body.blocks.iter_enumerated() {
                let _ = writeln!(out, "  {block}:");
                for stmt in &b.stmts {
                    let _ = writeln!(out, "    {}", self.stmt_text(stmt, interner));
                }
                let _ = writeln!(out, "    {}", term_text(&b.term));
            }
        }
        out
    }

    fn stmt_text(&self, stmt: &Stmt, interner: &Interner) -> String {
        match stmt {
            Stmt::Assign { dst, rv, .. } => match rv {
                Rvalue::Use(op) => format!("{dst} = {}", operand_text(op)),
                Rvalue::Neg(op) => format!("{dst} = neg {}", operand_text(op)),
                Rvalue::Binary { op, mode, l, r } => {
                    let op = match op {
                        ArithOp::Add => "add",
                        ArithOp::Sub => "sub",
                    };
                    let mode = match mode {
                        ArithMode::Wrap => "wrap",
                    };
                    format!("{dst} = {op}.{mode} {}, {}", operand_text(l), operand_text(r))
                }
            },
            Stmt::Call { dst, callee, args, .. } => {
                let args: Vec<String> = args.iter().map(operand_text).collect();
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
            Stmt::Asm { op, operand, .. } => match operand {
                AsmOperand::None => format!("asm {op}"),
                AsmOperand::Runtime(symbol) => format!("asm {op} {symbol}"),
                AsmOperand::Slot(slot) => format!("asm {op} ({slot})"),
            },
            Stmt::Fail { check, .. } => format!("fail {} ({:05o})", check.name(), check.code()),
        }
    }

    /// Checks the invariants later passes rely on, and returns every one that's broken. A
    /// failure is a compiler bug. Checking goes on after a broken statement or terminator.
    pub fn verify(&self) -> Vec<VerifyError> {
        let mut errors = Vec::new();
        if !self.bodies.contains(self.main) {
            errors.push(VerifyError::new(
                Where::Mir(None),
                format!("main {} doesn't exist", self.main),
            ));
        }
        for (id, body) in self.bodies.iter_enumerated() {
            let fail = |what: String| VerifyError::new(Where::Mir(Some(id)), what);
            if let Some(f) = body.origin
                && self.body_of.get(f) != Some(&id)
            {
                errors.push(fail(format!("isn't the body of its function {f}")));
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
            for (block, b) in body.blocks.iter_enumerated() {
                let checks = b
                    .stmts
                    .iter()
                    .map(|s| self.verify_stmt(body, s))
                    .chain([verify_term(body, &b.term)]);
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

    fn verify_stmt(&self, body: &Body, stmt: &Stmt) -> Result<(), String> {
        let slot = |s: SlotId| slot_ty(body, s);
        let operand = |op: &Operand| operand_ty(body, op);
        let written = |s: SlotId| -> Result<TyId, String> {
            let ty = slot(s)?;
            if matches!(body.slots[s].kind, SlotKind::Param(_)) {
                return Err(format!("writes parameter {s}"));
            }
            Ok(ty)
        };
        match stmt {
            Stmt::Assign { dst, rv, .. } => {
                let want = written(*dst)?;
                let tys = match rv {
                    Rvalue::Use(op) => vec![operand(op)?],
                    Rvalue::Neg(op) => {
                        if want != TyId::INT {
                            return Err(format!("negation into {dst} isn't an int"));
                        }
                        vec![operand(op)?]
                    }
                    Rvalue::Binary { l, r, .. } => {
                        if want != TyId::INT {
                            return Err(format!("arithmetic into {dst} isn't an int"));
                        }
                        vec![operand(l)?, operand(r)?]
                    }
                };
                if tys.iter().flatten().any(|&t| t != want) {
                    return Err(format!("assignment to {dst} has the wrong type"));
                }
            }
            Stmt::Call { dst, callee, args, .. } => {
                let Some(callee_body) = self.bodies.get(*callee) else {
                    return Err(format!("call to unknown {callee}"));
                };
                if args.len() != callee_body.params().len() {
                    return Err(format!("call to {callee} has the wrong number of arguments"));
                }
                if dst.is_some() != (callee_body.ret != TyId::UNIT) {
                    return Err(format!("call to {callee}: result slot doesn't match its return type"));
                }
                if let Some(dst) = dst
                    && written(*dst)? != callee_body.ret
                {
                    return Err(format!("call to {callee}: result slot has the wrong type"));
                }
                for (arg, param) in args.iter().zip(callee_body.params()) {
                    if operand(arg)?.is_some_and(|t| t != callee_body.slots[param].ty) {
                        return Err(format!("call to {callee}: an argument has the wrong type"));
                    }
                }
            }
            Stmt::Asm { op, operand, .. } => {
                if let AsmOperand::Slot(s) = operand {
                    if op.writes_operand() {
                        written(*s)?;
                    } else {
                        slot(*s)?;
                    }
                }
            }
            Stmt::Fail { .. } => {}
        }
        Ok(())
    }
}

fn verify_term(body: &Body, term: &Terminator) -> Result<(), String> {
    match (term, body.kind) {
        (Terminator::Return { .. }, BodyKind::State) => return Err("a state returns".to_string()),
        (Terminator::Done { .. }, BodyKind::Sub) => return Err("a sub is done".to_string()),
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
                && operand_ty(body, v)?.is_some_and(|t| t != body.ret)
            {
                return Err("return value has the wrong type".to_string());
            }
        }
        Terminator::Branch { cond, .. } => match cond {
            Cond::Test(op) => {
                if operand_ty(body, op)?.is_some_and(|t| t != TyId::BOOL) {
                    return Err("a branch tests something that isn't a bool".to_string());
                }
            }
            Cond::Compare { op, l, r } => {
                let (l, r) = (operand_ty(body, l)?, operand_ty(body, r)?);
                if let (Some(l), Some(r)) = (l, r)
                    && l != r
                {
                    return Err("a comparison's operands have different types".to_string());
                }
                let ty = l.or(r);
                let fits = match ty {
                    Some(TyId::INT) | None => true,
                    Some(TyId::BOOL) => !op.is_ordering(),
                    Some(_) => false,
                };
                if !fits {
                    return Err(format!("`{}` can't compare its operands' type", op.symbol()));
                }
            }
        },
        Terminator::Goto { .. } | Terminator::Done { .. } | Terminator::Unreachable { .. } => {}
    }
    Ok(())
}

fn slot_ty(body: &Body, s: SlotId) -> Result<TyId, String> {
    body.slots.get(s).map(|d| d.ty).ok_or_else(|| format!("unknown slot {s}"))
}

/// An operand's type. A constant is a word, which fits a slot of any type there is today.
fn operand_ty(body: &Body, op: &Operand) -> Result<Option<TyId>, String> {
    match op {
        Operand::Slot(s) => slot_ty(body, *s).map(Some),
        Operand::Const(n) => match agc::Word::from_i16(*n) {
            Some(_) => Ok(None),
            None => Err(format!("constant {n} doesn't fit in a word")),
        },
    }
}

fn operand_text(op: &Operand) -> String {
    match op {
        Operand::Slot(s) => s.to_string(),
        Operand::Const(n) => n.to_string(),
    }
}

fn cond_text(cond: &Cond) -> String {
    match cond {
        Cond::Test(op) => operand_text(op),
        Cond::Compare { op, l, r } => format!("{} {} {}", operand_text(l), op.symbol(), operand_text(r)),
    }
}

fn term_text(term: &Terminator) -> String {
    match term {
        Terminator::Goto { target, .. } => format!("goto {target}"),
        Terminator::Branch { cond, then, else_, .. } => {
            format!("if {} goto {then} else {else_}", cond_text(cond))
        }
        Terminator::Return { value: None, .. } => "return".to_string(),
        Terminator::Return { value: Some(op), .. } => format!("return {}", operand_text(op)),
        Terminator::Done { .. } => "done".to_string(),
        Terminator::Unreachable { .. } => "unreachable".to_string(),
    }
}
