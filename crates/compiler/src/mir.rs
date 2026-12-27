//! MIR: one control-flow graph per function, over typed slots. Evaluation order is explicit:
//! every intermediate value has a slot, every call's arguments are operands that were computed
//! before it. `build` makes it from HIR.
//!
//! Phase 0's bodies are straight-line, so each has one block, plus a dead block after each
//! `return` for the statements that follow it. Branches, checks and checkpoints come with the
//! language features that need them.

use std::fmt::Write;

use agc::Op;
use syntax::{
    Span, define_id,
    index::{Idx, IndexVec},
};

use crate::{
    hir::{BinOp, FnId, FnKind},
    symbol::{Interner, Symbol},
    types::{TyId, Types},
};

define_id!(pub struct SlotId, "s");
define_id!(pub struct BodyId, "body");
define_id!(pub struct BlockId, "bb");

/// The program as bodies of code. Each state and sub is one body today; tasks, verbs and
/// initialisers will be bodies too, with no HIR function of their own.
pub struct Mir {
    pub bodies: IndexVec<BodyId, Body>,
    /// The body of each HIR function.
    pub body_of: IndexVec<FnId, BodyId>,
    pub main: BodyId,
}

pub struct Body {
    pub kind: FnKind,
    /// The HIR function the body is the code of.
    pub func: FnId,
    /// `name` or `$module::name`, for dumps and listings.
    pub name: String,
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
}

pub struct SlotDecl {
    pub ty: TyId,
    pub kind: SlotKind,
    pub span: Span,
}

#[derive(Debug, Clone, Copy, PartialEq, Eq)]
pub enum SlotKind {
    Param(Symbol),
    Local(Symbol),
    /// An intermediate value: the result of an operator or a call.
    Temp,
}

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
}

#[derive(Debug, Clone, PartialEq, Eq)]
pub enum AsmOperand {
    None,
    Label(String),
    Slot(SlotId),
}

pub enum Rvalue {
    Use(Operand),
    Binary {
        op: BinOp,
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
    /// A whole number in one word.
    Const(i16),
}

pub enum Terminator {
    /// A sub returns to its caller.
    Return { value: Option<Operand>, span: Span },
    /// A state is done: its job ends. With one job and no states to go to yet, that ends the
    /// program.
    Done { span: Span },
    /// No path reaches here.
    Unreachable,
}

impl Block {
    pub fn new() -> Self {
        Block {
            stmts: Vec::new(),
            term: Terminator::Unreachable,
        }
    }
}

impl Default for Block {
    fn default() -> Self {
        Self::new()
    }
}

impl Mir {
    /// The stable text form behind `--dump=mir`.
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
                body.name,
                params.join(", ")
            );
            for (slot, decl) in body.slots.iter_enumerated() {
                let what = match decl.kind {
                    SlotKind::Param(name) => format!("param {}", interner.get(name)),
                    SlotKind::Local(name) => format!("let {}", interner.get(name)),
                    SlotKind::Temp => "temp".to_string(),
                };
                let _ = writeln!(out, "    {slot}: {}  // {what}", types.get(decl.ty));
            }
            for (block, b) in body.blocks.iter_enumerated() {
                let _ = writeln!(out, "  {block}:");
                for stmt in &b.stmts {
                    let _ = writeln!(out, "    {}", self.stmt_text(stmt));
                }
                let term = match &b.term {
                    Terminator::Return { value: None, .. } => "return".to_string(),
                    Terminator::Return { value: Some(op), .. } => format!("return {}", operand_text(op)),
                    Terminator::Done { .. } => "done".to_string(),
                    Terminator::Unreachable => "unreachable".to_string(),
                };
                let _ = writeln!(out, "    {term}");
            }
        }
        out
    }

    fn stmt_text(&self, stmt: &Stmt) -> String {
        match stmt {
            Stmt::Assign { dst, rv, .. } => match rv {
                Rvalue::Use(op) => format!("{dst} = {}", operand_text(op)),
                Rvalue::Binary { op, mode, l, r } => {
                    let op = match op {
                        BinOp::Add => "add",
                    };
                    let mode = match mode {
                        ArithMode::Wrap => "wrap",
                    };
                    format!("{dst} = {op}.{mode} {}, {}", operand_text(l), operand_text(r))
                }
            },
            Stmt::Call { dst, callee, args, .. } => {
                let args: Vec<String> = args.iter().map(operand_text).collect();
                let call = format!("call {callee} {}({})", self.bodies[*callee].name, args.join(", "));
                match dst {
                    Some(dst) => format!("{dst} = {call}"),
                    None => call,
                }
            }
            Stmt::Asm { op, operand, .. } => match operand {
                AsmOperand::None => format!("asm {op}"),
                AsmOperand::Label(label) => format!("asm {op} {label}"),
                AsmOperand::Slot(slot) => format!("asm {op} ({slot})"),
            },
        }
    }

    /// Checks the invariants LIR lowering relies on. A failure is a compiler bug.
    pub fn verify(&self) -> Result<(), String> {
        if !self.bodies.contains(self.main) {
            return Err(format!("MIR: main {} doesn't exist", self.main));
        }
        for (id, body) in self.bodies.iter_enumerated() {
            if self.body_of.get(body.func) != Some(&id) {
                return Err(format!("MIR {id}: isn't the body of its function {}", body.func));
            }
        }
        for (id, body) in self.bodies.iter_enumerated() {
            self.verify_body(body).map_err(|e| format!("MIR {id} {}: {e}", body.name))?;
        }
        Ok(())
    }

    fn verify_body(&self, body: &Body) -> Result<(), String> {
        let slot =
            |s: SlotId| -> Result<TyId, String> { body.slots.get(s).map(|d| d.ty).ok_or_else(|| format!("unknown slot {s}")) };
        // An operand's type. A constant is a word, which fits a slot of any type there is today.
        let operand = |op: &Operand| -> Result<Option<TyId>, String> {
            match op {
                Operand::Slot(s) => slot(*s).map(Some),
                Operand::Const(n) => match agc::Word::from_i16(*n) {
                    Some(_) => Ok(None),
                    None => Err(format!("constant {n} doesn't fit in a word")),
                },
            }
        };

        let is_param = |d: &SlotDecl| matches!(d.kind, SlotKind::Param(_));
        let params = body.slots.iter().take_while(|d| is_param(d)).count();
        if params != body.params().len() || body.slots.iter().skip(params).any(is_param) {
            return Err("the parameters aren't the first slots".to_string());
        }
        if body.blocks.is_empty() {
            return Err("no entry block".into());
        }

        for (block, b) in body.blocks.iter_enumerated() {
            for stmt in &b.stmts {
                match stmt {
                    Stmt::Assign { dst, rv, .. } => {
                        slot(*dst)?;
                        if matches!(body.slots[*dst].kind, SlotKind::Param(_)) {
                            return Err(format!("{block}: assigns to parameter {dst}"));
                        }
                        let want = body.slots[*dst].ty;
                        let tys = match rv {
                            Rvalue::Use(op) => vec![operand(op)?],
                            Rvalue::Binary { l, r, .. } => vec![operand(l)?, operand(r)?],
                        };
                        if tys.iter().flatten().any(|&t| t != want) {
                            return Err(format!("{block}: assignment to {dst} has the wrong type"));
                        }
                    }
                    Stmt::Call { dst, callee, args, .. } => {
                        let Some(callee_body) = self.bodies.get(*callee) else {
                            return Err(format!("{block}: call to unknown {callee}"));
                        };
                        if args.len() != callee_body.params().len() {
                            return Err(format!("{block}: call to {callee} has the wrong number of arguments"));
                        }
                        if dst.is_some() != (callee_body.ret != TyId::UNIT) {
                            return Err(format!(
                                "{block}: call to {callee}: result slot doesn't match its return type"
                            ));
                        }
                        if let Some(dst) = dst {
                            if slot(*dst)? != callee_body.ret {
                                return Err(format!("{block}: call to {callee}: result slot has the wrong type"));
                            }
                        }
                        for (arg, param) in args.iter().zip(callee_body.params()) {
                            if operand(arg)?.is_some_and(|t| t != callee_body.slots[param].ty) {
                                return Err(format!("{block}: call to {callee}: an argument has the wrong type"));
                            }
                        }
                    }
                    Stmt::Asm { operand, .. } => {
                        if let AsmOperand::Slot(s) = operand {
                            slot(*s)?;
                        }
                    }
                }
            }
            match (&b.term, body.kind) {
                (Terminator::Return { .. }, FnKind::State) => return Err(format!("{block}: a state returns")),
                (Terminator::Done { .. }, FnKind::Sub) => return Err(format!("{block}: a sub is done")),
                _ => {}
            }
            if let Terminator::Return { value, .. } = &b.term {
                if value.is_some() != (body.ret != TyId::UNIT) {
                    return Err(format!("{block}: return doesn't match the return type"));
                }
                if let Some(v) = value {
                    if operand(v)?.is_some_and(|t| t != body.ret) {
                        return Err(format!("{block}: return value has the wrong type"));
                    }
                }
            }
        }
        Ok(())
    }
}

fn operand_text(op: &Operand) -> String {
    match op {
        Operand::Slot(s) => s.to_string(),
        Operand::Const(n) => n.to_string(),
    }
}
