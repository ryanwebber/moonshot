//! HIR: the source with meaning attached. Names are resolved to ids, every expression has a type,
//! literals are values and arguments are matched to parameters. It is still shaped like the
//! source: nested expressions, statements in a block. `resolve` builds it from the AST.

use std::fmt::Write;

use agc::Op;
use syntax::{
    ErrorReported, Span, define_id,
    index::{Idx, IndexVec},
};

use crate::{
    symbol::{Interner, Symbol},
    types::{TyId, Types},
    verify::{VerifyError, Where},
};

define_id!(pub struct FnId, "fn");
define_id!(pub struct LocalId, "l");
define_id!(pub struct ParamIdx, "p");

/// The whole program: the entry file's functions, then the standard library's.
pub struct Hir {
    pub fns: IndexVec<FnId, Function>,
    pub main: FnId,
}

#[derive(Debug, Clone, Copy, PartialEq, Eq)]
pub enum FnKind {
    State,
    Sub,
}

impl FnKind {
    #[must_use]
    pub fn keyword(self) -> &'static str {
        match self {
            FnKind::State => "state",
            FnKind::Sub => "sub",
        }
    }
}

pub struct Function {
    pub kind: FnKind,
    /// The module it's in: `None` for the entry file, `$tests` for the standard library's.
    pub module: Option<Symbol>,
    pub name: Symbol,
    /// How many parameters it has. They are the first locals, in declaration order.
    pub param_count: u32,
    /// `Unit` for a state, or a sub that returns nothing.
    pub ret: TyId,
    pub locals: IndexVec<LocalId, Local>,
    pub body: Vec<Stmt>,
    /// The function's name where it's defined.
    pub span: Span,
    /// The closing brace of its body, where falling off the end returns.
    pub end: Span,
}

impl Function {
    /// The parameters' locals, in declaration order.
    pub fn params(&self) -> impl ExactSizeIterator<Item = LocalId> + use<> {
        (0..self.param_count as usize).map(LocalId::new)
    }

    /// The local of parameter `i`.
    #[must_use]
    pub fn param(&self, i: ParamIdx) -> LocalId {
        debug_assert!(i.index() < self.param_count as usize);
        LocalId::new(i.index())
    }
}

#[derive(Debug, Clone, Copy, PartialEq, Eq)]
pub enum LocalKind {
    Param,
    Let,
}

pub struct Local {
    pub name: Symbol,
    pub ty: TyId,
    pub kind: LocalKind,
    pub span: Span,
}

pub struct Stmt {
    pub kind: StmtKind,
    pub span: Span,
}

pub enum StmtKind {
    Let { local: LocalId, init: Expr },
    Expr(Expr),
    Return(Option<Expr>),
    Asm { op: Op, operand: AsmOperand },
}

pub enum AsmOperand {
    None,
    /// A symbol the runtime defines, such as `EXIT`.
    Runtime(agc::runtime::Symbol),
    Local(LocalId),
}

pub struct Expr {
    pub kind: ExprKind,
    /// `Unit` for a call to a sub that returns nothing, `Error` for `ExprKind::Error`.
    pub ty: TyId,
    pub span: Span,
}

pub enum ExprKind {
    Int(i16),
    Local(LocalId),
    /// Arguments in the order they're written, which is the order they're evaluated in.
    Call {
        callee: FnId,
        args: Vec<Arg>,
    },
    Binary {
        op: BinOp,
        lhs: Box<Expr>,
        rhs: Box<Expr>,
    },
    /// An expression that didn't resolve. Its error has been reported, and HIR with errors
    /// never goes on to MIR.
    Error(ErrorReported),
}

pub struct Arg {
    /// Which of the callee's parameters it's for.
    pub param: ParamIdx,
    pub value: Expr,
}

#[derive(Debug, Clone, Copy, PartialEq, Eq)]
pub enum BinOp {
    Add,
}

impl BinOp {
    #[must_use]
    pub fn symbol(self) -> &'static str {
        match self {
            BinOp::Add => "+",
        }
    }
}

impl Hir {
    /// `name` or `$module::name`.
    #[must_use]
    pub fn qualified_name(&self, f: FnId, interner: &Interner) -> String {
        let f = &self.fns[f];
        match f.module {
            Some(module) => format!("{}::{}", interner.get(module), interner.get(f.name)),
            None => interner.get(f.name).to_string(),
        }
    }

    /// The stable text form behind `--dump=hir`.
    #[must_use]
    pub fn dump(&self, interner: &Interner, types: &Types) -> String {
        let mut out = String::new();
        let ty = |t: TyId| types.get(t).to_string();
        for (id, f) in self.fns.iter_enumerated() {
            let params: Vec<String> = f
                .params()
                .map(|p| format!("{p} {}: {}", interner.get(f.locals[p].name), ty(f.locals[p].ty)))
                .collect();
            let ret = if f.ret == TyId::UNIT {
                String::new()
            } else {
                format!(" -> {}", ty(f.ret))
            };
            let main = if id == self.main { "  // main" } else { "" };
            let _ = writeln!(
                out,
                "{id}: {} {}({}){ret}{main}",
                f.kind.keyword(),
                self.qualified_name(id, interner),
                params.join(", ")
            );
            for stmt in &f.body {
                let _ = write!(out, "    ");
                match &stmt.kind {
                    StmtKind::Let { local, init } => {
                        let l = &f.locals[*local];
                        let _ = write!(out, "let {local} {}: {} = ", interner.get(l.name), ty(l.ty));
                        self.dump_expr(&mut out, init, interner);
                    }
                    StmtKind::Expr(e) => self.dump_expr(&mut out, e, interner),
                    StmtKind::Return(None) => out.push_str("return"),
                    StmtKind::Return(Some(e)) => {
                        out.push_str("return ");
                        self.dump_expr(&mut out, e, interner);
                    }
                    StmtKind::Asm { op, operand } => {
                        let _ = write!(out, "@asm {op}");
                        match operand {
                            AsmOperand::None => {}
                            AsmOperand::Runtime(symbol) => {
                                let _ = write!(out, " {symbol}");
                            }
                            AsmOperand::Local(l) => {
                                let _ = write!(out, " ({l})");
                            }
                        }
                    }
                }
                out.push('\n');
            }
        }
        out
    }

    fn dump_expr(&self, out: &mut String, e: &Expr, interner: &Interner) {
        match &e.kind {
            ExprKind::Int(n) => {
                let _ = write!(out, "{n}");
            }
            ExprKind::Local(l) => {
                let _ = write!(out, "{l}");
            }
            ExprKind::Call { callee, args } => {
                let _ = write!(out, "{callee} {}(", self.qualified_name(*callee, interner));
                for (i, arg) in args.iter().enumerate() {
                    if i > 0 {
                        out.push_str(", ");
                    }
                    let param = &self.fns[*callee].locals[self.fns[*callee].param(arg.param)];
                    let _ = write!(out, "{}: ", interner.get(param.name));
                    self.dump_expr(out, &arg.value, interner);
                }
                out.push(')');
            }
            ExprKind::Binary { op, lhs, rhs } => {
                out.push('(');
                self.dump_expr(out, lhs, interner);
                let _ = write!(out, " {} ", op.symbol());
                self.dump_expr(out, rhs, interner);
                out.push(')');
            }
            ExprKind::Error(_) => out.push_str("<error>"),
        }
    }

    /// Checks the invariants later passes rely on, and returns every one that's broken. A
    /// failure is a compiler bug. Within a statement, checking stops at the first broken
    /// expression, since what is under it may not make sense.
    #[must_use]
    pub fn verify(&self) -> Vec<VerifyError> {
        let mut errors = Vec::new();
        if !self.fns.contains(self.main) {
            errors.push(VerifyError::new(
                Where::Hir(None),
                format!("main {} doesn't exist", self.main),
            ));
        }
        for (id, f) in self.fns.iter_enumerated() {
            let mut fail = |what: String| errors.push(VerifyError::new(Where::Hir(Some(id)), what));
            let params = f.locals.iter().take_while(|l| l.kind == LocalKind::Param).count();
            if params != f.params().len() || f.locals.iter().skip(params).any(|l| l.kind == LocalKind::Param) {
                fail("the parameters aren't the first locals".to_string());
            }
            for stmt in &f.body {
                let checked = match &stmt.kind {
                    StmtKind::Let { local, init } => match f.locals.get(*local) {
                        Some(l) if l.kind == LocalKind::Let && init.ty == l.ty => self.verify_expr(f, init),
                        _ => Err(format!("bad let of {local}")),
                    },
                    StmtKind::Expr(e) => self.verify_expr(f, e),
                    StmtKind::Return(value) => match value {
                        None if f.ret == TyId::UNIT => Ok(()),
                        Some(e) if f.ret != TyId::UNIT && e.ty == f.ret => self.verify_expr(f, e),
                        _ => Err("return doesn't match the return type".to_string()),
                    },
                    StmtKind::Asm { operand, .. } => match operand {
                        AsmOperand::Local(l) if !f.locals.contains(*l) => Err(format!("@asm names unknown {l}")),
                        _ => Ok(()),
                    },
                };
                if let Err(what) = checked {
                    fail(what);
                }
            }
            if f.ret != TyId::UNIT && !f.body.iter().any(|s| matches!(s.kind, StmtKind::Return(Some(_)))) {
                fail("returns a value but has no return".to_string());
            }
        }
        errors
    }

    fn verify_expr(&self, f: &Function, e: &Expr) -> Result<(), String> {
        match &e.kind {
            ExprKind::Int(_) => Ok(()),
            ExprKind::Local(l) => match f.locals.get(*l) {
                Some(local) if local.ty == e.ty => Ok(()),
                _ => Err(format!("bad use of {l}")),
            },
            ExprKind::Call { callee, args } => {
                let Some(callee_fn) = self.fns.get(*callee) else {
                    return Err(format!("call to unknown {callee}"));
                };
                if e.ty != callee_fn.ret {
                    return Err(format!("call to {callee} has the wrong type"));
                }
                let mut given = vec![false; callee_fn.params().len()];
                for arg in args {
                    match given.get_mut(arg.param.index()) {
                        Some(seen @ false) => *seen = true,
                        _ => return Err(format!("call to {callee}: bad parameter {}", arg.param)),
                    }
                    let param_ty = callee_fn.locals[callee_fn.param(arg.param)].ty;
                    if arg.value.ty != param_ty {
                        return Err(format!("call to {callee}: argument {} has the wrong type", arg.param));
                    }
                    self.verify_expr(f, &arg.value)?;
                }
                if given.contains(&false) {
                    return Err(format!("call to {callee} is missing an argument"));
                }
                Ok(())
            }
            ExprKind::Binary { lhs, rhs, .. } => {
                if lhs.ty == TyId::UNIT || lhs.ty != rhs.ty || lhs.ty != e.ty {
                    return Err("binary operands have mismatched types".to_string());
                }
                self.verify_expr(f, lhs)?;
                self.verify_expr(f, rhs)
            }
            ExprKind::Error(_) => Err("error expression".to_string()),
        }
    }
}
