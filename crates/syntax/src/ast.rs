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
    /// `type X = …;`.
    Type { name: Ident, def: TypeDef },
}

impl Item {
    #[must_use]
    pub fn name(&self) -> &Ident {
        match &self.kind {
            ItemKind::State { name, .. } | ItemKind::Sub { name, .. } | ItemKind::Type { name, .. } => name,
        }
    }
}

/// What a `type` item defines.
#[derive(Debug, Clone)]
pub enum TypeDef {
    /// `type Rate = sp<B9>;`: another name for a type.
    Alias(TypeRef),
}

/// A type as written: `int`, `sp<B3>`, `dp<B-6>`.
#[derive(Debug, Clone)]
pub struct TypeRef {
    pub name: Ident,
    pub args: Vec<TypeArg>,
    pub span: Span,
}

/// One argument between a type's `<` and `>`.
#[derive(Debug, Clone)]
pub enum TypeArg {
    /// A name, such as the scale `B3`.
    Name(Ident),
    /// A name, a minus and a number, as in the scale `B-6`.
    Minus { name: Ident, number: Number },
}

impl TypeArg {
    #[must_use]
    pub fn span(&self) -> Span {
        match self {
            TypeArg::Name(name) => name.span,
            TypeArg::Minus { name, number } => name.span.to(number.span),
        }
    }
}

#[derive(Debug, Clone)]
pub struct Param {
    pub name: Ident,
    pub ty: TypeRef,
    pub span: Span,
}

/// A state's value, `[x: int = 1;]`. Parsed, but not yet given a meaning.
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

/// Whether a binding can be assigned after it's made.
#[derive(Debug, Clone, Copy, PartialEq, Eq)]
pub enum Binding {
    Let,
    Var,
}

#[derive(Debug, Clone)]
pub enum StmtKind {
    /// `let x: T = e` or `var x: T = e`; the type may be left out.
    Let {
        binding: Binding,
        name: Ident,
        ty: Option<TypeRef>,
        init: Expr,
    },
    /// `x = e`.
    Assign {
        target: Ident,
        value: Expr,
    },
    Expr(Expr),
    Asm(Asm),
    Return(Option<Expr>),
    /// `done`: the program has finished.
    Done,
    /// `if c { … } else { … }`. An `else if` is an `else` block holding one `if`.
    If {
        cond: Expr,
        then: Block,
        else_: Option<Block>,
    },
    /// `for i in lo..hi { … }`, both ends included.
    For {
        var: Ident,
        lo: Expr,
        hi: Expr,
        body: Block,
    },
    /// `while c bound n { … } else { … }`.
    While {
        cond: Expr,
        bound: Expr,
        body: Block,
        else_: Option<Block>,
    },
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
    Number(Number),
    Bool(bool),
    Name(Path),
    Call {
        callee: Path,
        args: Vec<Arg>,
    },
    Unary {
        op: UnOp,
        operand: Box<Expr>,
    },
    Binary {
        op: BinOp,
        lhs: Box<Expr>,
        rhs: Box<Expr>,
    },
    /// `e as T`.
    Cast {
        expr: Box<Expr>,
        ty: TypeRef,
    },
}

/// An exact decimal number: `digits` × 10^−`frac_digits`. `frac_digits` is 0 only when the
/// number was written without a point.
#[derive(Debug, Clone, Copy, PartialEq, Eq, Hash)]
pub struct Decimal {
    pub digits: u128,
    pub frac_digits: u32,
}

impl Decimal {
    /// Whether the number was written without a fraction.
    #[must_use]
    pub fn is_whole(self) -> bool {
        self.frac_digits == 0
    }
}

/// A number literal: its value and the unit glued to it, `2.5m/s`.
#[derive(Debug, Clone)]
pub struct Number {
    pub value: Decimal,
    pub unit: Option<Ident>,
    pub span: Span,
}

#[derive(Debug, Clone, Copy, PartialEq, Eq)]
pub enum UnOp {
    Neg,
    Not,
}

#[derive(Debug, Clone, Copy, PartialEq, Eq)]
pub enum BinOp {
    Add,
    Sub,
    Mul,
    Div,
    Lt,
    Le,
    Gt,
    Ge,
    Eq,
    Ne,
    And,
    Or,
}

impl BinOp {
    #[must_use]
    pub fn as_str(self) -> &'static str {
        match self {
            BinOp::Add => "+",
            BinOp::Sub => "-",
            BinOp::Mul => "*",
            BinOp::Div => "/",
            BinOp::Lt => "<",
            BinOp::Le => "<=",
            BinOp::Gt => ">",
            BinOp::Ge => ">=",
            BinOp::Eq => "==",
            BinOp::Ne => "!=",
            BinOp::And => "and",
            BinOp::Or => "or",
        }
    }
}

/// `name` or `module::name`.
#[derive(Debug, Clone)]
pub struct Path {
    pub module: Option<Ident>,
    pub name: Ident,
    pub span: Span,
}

/// An argument: `value: a + 1`, or just `a + 1` where position says what it is.
#[derive(Debug, Clone)]
pub struct Arg {
    pub name: Option<Ident>,
    pub value: Expr,
    pub span: Span,
}

/// `lhs op rhs`, spanning `lo..hi`. For the grammar.
pub(crate) fn binary(file: crate::source::FileId, lo: u32, hi: u32, op: BinOp, lhs: Expr, rhs: Expr) -> Expr {
    Expr {
        kind: ExprKind::Binary {
            op,
            lhs: Box::new(lhs),
            rhs: Box::new(rhs),
        },
        span: Span::new(file, lo, hi),
    }
}

/// `op operand`, spanning `lo..hi`. For the grammar.
pub(crate) fn unary(file: crate::source::FileId, lo: u32, hi: u32, op: UnOp, operand: Expr) -> Expr {
    Expr {
        kind: ExprKind::Unary {
            op,
            operand: Box::new(operand),
        },
        span: Span::new(file, lo, hi),
    }
}

impl std::fmt::Display for Decimal {
    /// The number as it would be written, without separators: `1500.25`.
    fn fmt(&self, f: &mut std::fmt::Formatter<'_>) -> std::fmt::Result {
        let digits = self.digits.to_string();
        let frac = self.frac_digits as usize;
        if frac == 0 {
            return f.write_str(&digits);
        }
        let digits = format!("{digits:0>width$}", width = frac + 1);
        let (int, frac) = digits.split_at(digits.len() - frac);
        write!(f, "{int}.{frac}")
    }
}

impl std::fmt::Display for Number {
    fn fmt(&self, f: &mut std::fmt::Formatter<'_>) -> std::fmt::Result {
        write!(f, "{}", self.value)?;
        if let Some(unit) = &self.unit {
            f.write_str(&unit.name)?;
        }
        Ok(())
    }
}
