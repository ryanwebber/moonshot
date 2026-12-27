//! HIR: the source with meaning attached. Names are resolved to ids, every expression has a type,
//! literals are values and arguments are matched to parameters. It is still shaped like the
//! source: nested expressions, statements in nested blocks. `resolve` builds it from the AST.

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
    pub body: Block,
    /// The function's name where it's defined.
    pub span: Span,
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
    /// The only kind that can be assigned.
    Var,
    /// A `for` loop's counter: the loop sets it, the body only reads it.
    For,
}

pub struct Local {
    pub name: Symbol,
    pub ty: TyId,
    pub kind: LocalKind,
    pub span: Span,
}

/// Statements between braces.
pub struct Block {
    pub stmts: Vec<Stmt>,
    /// The closing brace, where falling off the end of the block happens.
    pub end: Span,
}

pub struct Stmt {
    pub kind: StmtKind,
    pub span: Span,
}

pub enum StmtKind {
    /// `let` or `var`: the local's kind says which.
    Let {
        local: LocalId,
        init: Expr,
    },
    /// Assigns a `var`.
    Assign {
        local: LocalId,
        value: Expr,
    },
    Expr(Expr),
    If {
        cond: Expr,
        then: Block,
        else_: Option<Block>,
    },
    /// `for local in lo..hi`, both ends included, `lo <= hi`.
    For {
        local: LocalId,
        lo: i16,
        hi: i16,
        body: Block,
    },
    /// Runs `body` while `cond` holds, at most `bound` times. If `cond` still holds after that,
    /// `else_` runs, or without one, the check fails.
    While {
        cond: Expr,
        bound: u16,
        body: Block,
        else_: Option<Block>,
    },
    /// Only in a sub.
    Return(Option<Expr>),
    /// Only in a state.
    Done,
    Asm {
        op: Op,
        operand: AsmOperand,
    },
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
    Bool(bool),
    Local(LocalId),
    /// Arguments in the order they're written, which is the order they're evaluated in.
    Call {
        callee: FnId,
        args: Vec<Arg>,
    },
    Unary {
        op: UnOp,
        operand: Box<Expr>,
    },
    /// Arithmetic: both sides and the result have the same type.
    Binary {
        op: ArithOp,
        lhs: Box<Expr>,
        rhs: Box<Expr>,
    },
    /// Both sides have the same type; the result is a `bool`.
    Compare {
        op: CmpOp,
        lhs: Box<Expr>,
        rhs: Box<Expr>,
    },
    /// `and` and `or` on `bool`s. The right side is only evaluated when it decides the result.
    Logic {
        op: LogicOp,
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
pub enum UnOp {
    /// `-x`, on an `int`.
    Neg,
    /// `not b`, on a `bool`.
    Not,
}

#[derive(Debug, Clone, Copy, PartialEq, Eq)]
pub enum ArithOp {
    Add,
    Sub,
}

#[derive(Debug, Clone, Copy, PartialEq, Eq)]
pub enum CmpOp {
    Lt,
    Le,
    Gt,
    Ge,
    Eq,
    Ne,
}

#[derive(Debug, Clone, Copy, PartialEq, Eq)]
pub enum LogicOp {
    And,
    Or,
}

impl UnOp {
    #[must_use]
    pub fn symbol(self) -> &'static str {
        match self {
            UnOp::Neg => "-",
            UnOp::Not => "not ",
        }
    }
}

impl ArithOp {
    #[must_use]
    pub fn symbol(self) -> &'static str {
        match self {
            ArithOp::Add => "+",
            ArithOp::Sub => "-",
        }
    }
}

impl CmpOp {
    #[must_use]
    pub fn symbol(self) -> &'static str {
        match self {
            CmpOp::Lt => "<",
            CmpOp::Le => "<=",
            CmpOp::Gt => ">",
            CmpOp::Ge => ">=",
            CmpOp::Eq => "==",
            CmpOp::Ne => "!=",
        }
    }

    /// Whether it compares order, which only numbers have. `==` and `!=` work on any value.
    #[must_use]
    pub fn is_ordering(self) -> bool {
        !matches!(self, CmpOp::Eq | CmpOp::Ne)
    }

    /// The comparison that holds exactly when this one doesn't.
    #[must_use]
    pub fn negated(self) -> CmpOp {
        match self {
            CmpOp::Lt => CmpOp::Ge,
            CmpOp::Le => CmpOp::Gt,
            CmpOp::Gt => CmpOp::Le,
            CmpOp::Ge => CmpOp::Lt,
            CmpOp::Eq => CmpOp::Ne,
            CmpOp::Ne => CmpOp::Eq,
        }
    }

    /// Whether it holds for `l` and `r`, for constant folding and tests.
    #[must_use]
    pub fn holds(self, l: i16, r: i16) -> bool {
        match self {
            CmpOp::Lt => l < r,
            CmpOp::Le => l <= r,
            CmpOp::Gt => l > r,
            CmpOp::Ge => l >= r,
            CmpOp::Eq => l == r,
            CmpOp::Ne => l != r,
        }
    }
}

impl LogicOp {
    #[must_use]
    pub fn symbol(self) -> &'static str {
        match self {
            LogicOp::And => "and",
            LogicOp::Or => "or",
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
        let mut d = Dumper {
            hir: self,
            interner,
            types,
            out: String::new(),
        };
        for (id, f) in self.fns.iter_enumerated() {
            let params: Vec<String> = f.params().map(|p| d.local(f, p)).collect();
            let ret = if f.ret == TyId::UNIT {
                String::new()
            } else {
                format!(" -> {}", types.display(f.ret))
            };
            let main = if id == self.main { "  // main" } else { "" };
            let _ = writeln!(
                d.out,
                "{id}: {} {}({}){ret}{main}",
                f.kind.keyword(),
                self.qualified_name(id, interner),
                params.join(", ")
            );
            d.block(f, &f.body, 1);
        }
        d.out
    }
}

struct Dumper<'a> {
    hir: &'a Hir,
    interner: &'a Interner,
    types: &'a Types,
    out: String,
}

impl Dumper<'_> {
    /// `l0 name: type`.
    fn local(&self, f: &Function, l: LocalId) -> String {
        let local = &f.locals[l];
        format!("{l} {}: {}", self.interner.get(local.name), self.types.display(local.ty))
    }

    fn block(&mut self, f: &Function, block: &Block, depth: usize) {
        for stmt in &block.stmts {
            self.stmt(f, stmt, depth);
        }
    }

    /// ` {`, the block's statements, and the indented `}`.
    fn braced(&mut self, f: &Function, block: &Block, depth: usize) {
        self.out.push_str(" {\n");
        self.block(f, block, depth + 1);
        let _ = write!(self.out, "{}}}", "    ".repeat(depth));
    }

    fn stmt(&mut self, f: &Function, stmt: &Stmt, depth: usize) {
        self.out.push_str(&"    ".repeat(depth));
        match &stmt.kind {
            StmtKind::Let { local, init } => {
                let keyword = if f.locals[*local].kind == LocalKind::Var {
                    "var"
                } else {
                    "let"
                };
                let _ = write!(self.out, "{keyword} {} = ", self.local(f, *local));
                self.expr(init);
            }
            StmtKind::Assign { local, value } => {
                let _ = write!(self.out, "{local} = ");
                self.expr(value);
            }
            StmtKind::Expr(e) => self.expr(e),
            StmtKind::If { cond, then, else_ } => {
                self.out.push_str("if ");
                self.expr(cond);
                self.braced(f, then, depth);
                if let Some(else_) = else_ {
                    self.out.push_str(" else");
                    self.braced(f, else_, depth);
                }
            }
            StmtKind::For { local, lo, hi, body } => {
                let _ = write!(self.out, "for {} in {lo}..{hi}", self.local(f, *local));
                self.braced(f, body, depth);
            }
            StmtKind::While {
                cond,
                bound,
                body,
                else_,
            } => {
                self.out.push_str("while ");
                self.expr(cond);
                let _ = write!(self.out, " bound {bound}");
                self.braced(f, body, depth);
                if let Some(else_) = else_ {
                    self.out.push_str(" else");
                    self.braced(f, else_, depth);
                }
            }
            StmtKind::Return(None) => self.out.push_str("return"),
            StmtKind::Return(Some(e)) => {
                self.out.push_str("return ");
                self.expr(e);
            }
            StmtKind::Done => self.out.push_str("done"),
            StmtKind::Asm { op, operand } => {
                let _ = write!(self.out, "@asm {op}");
                match operand {
                    AsmOperand::None => {}
                    AsmOperand::Runtime(symbol) => {
                        let _ = write!(self.out, " {symbol}");
                    }
                    AsmOperand::Local(l) => {
                        let _ = write!(self.out, " ({l})");
                    }
                }
            }
        }
        self.out.push('\n');
    }

    fn expr(&mut self, e: &Expr) {
        match &e.kind {
            ExprKind::Int(n) => {
                let _ = write!(self.out, "{n}");
            }
            ExprKind::Bool(b) => {
                let _ = write!(self.out, "{b}");
            }
            ExprKind::Local(l) => {
                let _ = write!(self.out, "{l}");
            }
            ExprKind::Call { callee, args } => {
                let _ = write!(self.out, "{callee} {}(", self.hir.qualified_name(*callee, self.interner));
                let callee = &self.hir.fns[*callee];
                for (i, arg) in args.iter().enumerate() {
                    if i > 0 {
                        self.out.push_str(", ");
                    }
                    let param = &callee.locals[callee.param(arg.param)];
                    let _ = write!(self.out, "{}: ", self.interner.get(param.name));
                    self.expr(&arg.value);
                }
                self.out.push(')');
            }
            ExprKind::Unary { op, operand } => {
                self.out.push_str(op.symbol());
                self.expr(operand);
            }
            ExprKind::Binary { op, lhs, rhs } => self.infix(lhs, op.symbol(), rhs),
            ExprKind::Compare { op, lhs, rhs } => self.infix(lhs, op.symbol(), rhs),
            ExprKind::Logic { op, lhs, rhs } => self.infix(lhs, op.symbol(), rhs),
            ExprKind::Error(_) => self.out.push_str("<error>"),
        }
    }

    fn infix(&mut self, lhs: &Expr, op: &str, rhs: &Expr) {
        self.out.push('(');
        self.expr(lhs);
        let _ = write!(self.out, " {op} ");
        self.expr(rhs);
        self.out.push(')');
    }
}

impl Hir {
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
            self.verify_block(f, &f.body, &mut fail);
        }
        errors
    }

    fn verify_block(&self, f: &Function, block: &Block, fail: &mut impl FnMut(String)) {
        for stmt in &block.stmts {
            if let Err(what) = self.verify_stmt(f, stmt, fail) {
                fail(what);
            }
        }
    }

    /// Checks one statement. Errors in the blocks it holds go to `fail`, so each is reported.
    fn verify_stmt(&self, f: &Function, stmt: &Stmt, fail: &mut impl FnMut(String)) -> Result<(), String> {
        let local = |l: LocalId, kinds: &[LocalKind]| match f.locals.get(l) {
            Some(local) if kinds.contains(&local.kind) => Ok(local.ty),
            _ => Err(format!("{l} isn't a local of the right kind")),
        };
        let cond = |e: &Expr| match e.ty {
            TyId::BOOL => self.verify_expr(f, e),
            _ => Err("a condition isn't a bool".to_string()),
        };
        match &stmt.kind {
            StmtKind::Let { local: l, init } => {
                if local(*l, &[LocalKind::Let, LocalKind::Var])? != init.ty {
                    return Err(format!("bad let of {l}"));
                }
                self.verify_expr(f, init)
            }
            StmtKind::Assign { local: l, value } => {
                if local(*l, &[LocalKind::Var])? != value.ty {
                    return Err(format!("assignment to {l} has the wrong type"));
                }
                self.verify_expr(f, value)
            }
            StmtKind::Expr(e) => self.verify_expr(f, e),
            StmtKind::If { cond: c, then, else_ } => {
                self.verify_block(f, then, fail);
                if let Some(else_) = else_ {
                    self.verify_block(f, else_, fail);
                }
                cond(c)
            }
            StmtKind::For { local: l, lo, hi, body } => {
                self.verify_block(f, body, fail);
                if local(*l, &[LocalKind::For])? != TyId::INT {
                    return Err(format!("the counter {l} isn't an int"));
                }
                if lo > hi {
                    return Err(format!("the range {lo}..{hi} is empty"));
                }
                Ok(())
            }
            StmtKind::While {
                cond: c,
                bound,
                body,
                else_,
            } => {
                self.verify_block(f, body, fail);
                if let Some(else_) = else_ {
                    self.verify_block(f, else_, fail);
                }
                if *bound == 0 {
                    return Err("a while has bound 0".to_string());
                }
                cond(c)
            }
            StmtKind::Return(value) => match value {
                _ if f.kind == FnKind::State => Err("a state returns".to_string()),
                None if f.ret == TyId::UNIT => Ok(()),
                Some(e) if f.ret != TyId::UNIT && e.ty == f.ret => self.verify_expr(f, e),
                _ => Err("return doesn't match the return type".to_string()),
            },
            StmtKind::Done if f.kind == FnKind::Sub => Err("a sub is done".to_string()),
            StmtKind::Done => Ok(()),
            StmtKind::Asm { op, operand } => match operand {
                AsmOperand::Local(l) if !f.locals.contains(*l) => Err(format!("@asm names unknown {l}")),
                AsmOperand::Local(l) if op.writes_operand() && f.locals[*l].kind != LocalKind::Var => {
                    Err(format!("@asm writes {l}, which isn't a var"))
                }
                _ => Ok(()),
            },
        }
    }

    fn verify_expr(&self, f: &Function, e: &Expr) -> Result<(), String> {
        let both = |lhs: &Expr, rhs: &Expr| {
            self.verify_expr(f, lhs)?;
            self.verify_expr(f, rhs)
        };
        match &e.kind {
            ExprKind::Int(_) if e.ty == TyId::INT => Ok(()),
            ExprKind::Bool(_) if e.ty == TyId::BOOL => Ok(()),
            ExprKind::Int(_) | ExprKind::Bool(_) => Err("a literal has the wrong type".to_string()),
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
            ExprKind::Unary { op, operand } => {
                let want = match op {
                    UnOp::Neg => TyId::INT,
                    UnOp::Not => TyId::BOOL,
                };
                if operand.ty != want || e.ty != want {
                    return Err(format!("`{}` has the wrong types", op.symbol().trim()));
                }
                self.verify_expr(f, operand)
            }
            ExprKind::Binary { lhs, rhs, .. } => {
                if lhs.ty != TyId::INT || rhs.ty != TyId::INT || e.ty != TyId::INT {
                    return Err("binary operands have mismatched types".to_string());
                }
                both(lhs, rhs)
            }
            ExprKind::Compare { op, lhs, rhs } => {
                let comparable = match lhs.ty {
                    TyId::INT => true,
                    TyId::BOOL => !op.is_ordering(),
                    _ => false,
                };
                if !comparable || lhs.ty != rhs.ty || e.ty != TyId::BOOL {
                    return Err(format!("`{}` compares the wrong types", op.symbol()));
                }
                both(lhs, rhs)
            }
            ExprKind::Logic { op, lhs, rhs } => {
                if lhs.ty != TyId::BOOL || rhs.ty != TyId::BOOL || e.ty != TyId::BOOL {
                    return Err(format!("`{}` has operands that aren't bools", op.symbol()));
                }
                both(lhs, rhs)
            }
            ExprKind::Error(_) => Err("error expression".to_string()),
        }
    }
}
