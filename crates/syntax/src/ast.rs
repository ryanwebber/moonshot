//! The parse tree. Every node has a span; nothing here is resolved or checked.

use crate::source::Span;

#[derive(Debug, Clone, PartialEq, Eq)]
pub struct Ident {
    pub name: String,
    pub span: Span,
}

/// One source file.
#[derive(Debug, Clone)]
pub struct Module {
    pub items: Vec<Item>,
}

#[derive(Debug, Clone)]
pub struct Item {
    pub kind: ItemKind,
    pub span: Span,
}

#[derive(Debug, Clone)]
pub enum ItemKind {
    State {
        name: Ident,
        params: Vec<Param>,
        values: Vec<ValueDef>,
        body: Block,
    },
    Sub {
        name: Ident,
        params: Vec<Param>,
        ret: Option<TypeRef>,
        body: Block,
    },
}

impl Item {
    #[must_use]
    pub fn name(&self) -> &Ident {
        match &self.kind {
            ItemKind::State { name, .. } | ItemKind::Sub { name, .. } => name,
        }
    }
}

/// A type as written. Phase 0 has one: `WORD`.
#[derive(Debug, Clone)]
pub struct TypeRef {
    pub name: Ident,
}

#[derive(Debug, Clone)]
pub struct Param {
    pub name: Ident,
    pub ty: TypeRef,
    pub span: Span,
}

/// A state's value, `[x: WORD = 1;]`. Parsed, but not yet given a meaning.
#[derive(Debug, Clone)]
pub struct ValueDef {
    pub name: Ident,
    pub ty: TypeRef,
    pub init: Expr,
    pub span: Span,
}

#[derive(Debug, Clone)]
pub struct Block {
    pub stmts: Vec<Stmt>,
    pub span: Span,
}

#[derive(Debug, Clone)]
pub struct Stmt {
    pub kind: StmtKind,
    pub span: Span,
}

#[derive(Debug, Clone)]
pub enum StmtKind {
    Let {
        name: Ident,
        ty: TypeRef,
        init: Expr,
    },
    Expr(Expr),
    Asm(Asm),
    Return(Option<Expr>),
    /// A statement that didn't parse. Its error has been reported.
    Error,
}

/// `@asm OP`, `@asm OP LABEL` or `@asm OP (local)`.
#[derive(Debug, Clone)]
pub struct Asm {
    pub op: Ident,
    pub operand: Option<AsmOperand>,
}

#[derive(Debug, Clone)]
pub enum AsmOperand {
    /// A label in the runtime, such as `EXIT` or `ASSRTVAL`.
    Label(Ident),
    /// A local or parameter of the enclosing body: `(value)`.
    Local(Ident),
}

#[derive(Debug, Clone)]
pub struct Expr {
    pub kind: ExprKind,
    pub span: Span,
}

#[derive(Debug, Clone)]
pub enum ExprKind {
    /// A number token as written, unit and all.
    Number(String),
    Name(Path),
    Call {
        callee: Path,
        args: Vec<Arg>,
    },
    Binary {
        op: BinOp,
        lhs: Box<Expr>,
        rhs: Box<Expr>,
    },
}

#[derive(Debug, Clone, Copy, PartialEq, Eq)]
pub enum BinOp {
    Add,
}

/// `name` or `module::name`.
#[derive(Debug, Clone)]
pub struct Path {
    pub module: Option<Ident>,
    pub name: Ident,
    pub span: Span,
}

/// A named argument: `value: a + 1`.
#[derive(Debug, Clone)]
pub struct Arg {
    pub name: Ident,
    pub value: Expr,
    pub span: Span,
}
