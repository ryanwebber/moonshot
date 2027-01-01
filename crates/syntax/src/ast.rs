//! The parse tree. Every node has a span; nothing here is resolved or checked.

use crate::source::{FileId, Span};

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
    /// The annotations written before it, in order: `@budget(10ms)`.
    pub annotations: Vec<Annotation>,
    pub kind: ItemKind,
    /// From its keyword, not its annotations.
    pub span: Span,
}

/// `@budget(10ms)`: a name, and the values in its parentheses. `resolve` says which names there
/// are, and where each can go.
#[derive(Debug, Clone)]
pub struct Annotation {
    /// Without the `@`.
    pub name: Ident,
    pub args: Vec<Expr>,
    pub span: Span,
}

#[derive(Debug, Clone)]
pub enum ItemKind {
    State {
        name: Ident,
        params: Vec<Param>,
        /// `state s(…) requires { a, b } { … }`: what the arguments of a `goto` into it must
        /// meet, every one of them. One clause, but the parser takes several, and bare ones, for
        /// resolve to report (E0814).
        requires: Vec<RequiresClause>,
        /// `exits { locked(alt: Altitude), timed_out }`: the ways the state can end, each taken
        /// by `exit`. One clause, but the parser takes several, for resolve to report (E0814).
        exits: Vec<ExitsClause>,
        body: Block,
    },
    Sub {
        name: Ident,
        params: Vec<Param>,
        /// The effects between `)` and `->`, as written: `sub f(x: int) once -> int`. The words
        /// are contextual, so `resolve` checks them.
        effects: Vec<Ident>,
        ret: Option<TypeRef>,
        body: Block,
    },
    /// `type X = …;`.
    Type { name: Ident, def: TypeDef },
    /// `const X: T = …;`: a named value, known at compile time.
    Const { name: Ident, ty: TypeRef, value: Expr },
    /// `var X: T = …;` at module level: data the module's jobs share, with one writer. `pad var X:
    /// T;` has no value: the ground loads it (proposal pad-load).
    Var { name: Ident, ty: TypeRef, value: Option<Expr> },
    /// `job NAME(priority: 20) { … }`: a job, its header the values of its fields and its block
    /// its states and subs. The parser takes any items in the block, for resolve to report.
    Job {
        name: Ident,
        header: Vec<Arg>,
        items: Vec<Item>,
    },
    /// `task NAME(every: 10cs) { … }`: a task, its header the values of its fields, which may be
    /// left out with none, and its block its subs. The parser takes any items in the block, for
    /// resolve to report.
    Task {
        name: Ident,
        header: Vec<Arg>,
        items: Vec<Item>,
    },
    /// `program NAME(number: 63) { A, B }`: a program, its header the values of its fields and
    /// its body the jobs and tasks it lists, which resolve looks up.
    Program {
        name: Ident,
        header: Vec<Arg>,
        roots: Vec<Ident>,
    },
    /// `downlist { RN: nav.r, TTF8: ttf }`: the module vars, or fields of them, that the program
    /// puts in the runtime's downlist slots. `keyword` is the `downlist` word, the item's name.
    Downlist { keyword: Ident, entries: Vec<DownlistEntry> },
}

/// One slot of a `downlist` block: `RN: nav.r`, the slot's name and the place that fills it.
#[derive(Debug, Clone)]
pub struct DownlistEntry {
    pub slot: Ident,
    pub var: Ident,
    /// The fields after the var, in order: `nav.r` has `r`.
    pub fields: Vec<Ident>,
    pub span: Span,
}

impl Item {
    #[must_use]
    pub fn name(&self) -> &Ident {
        match &self.kind {
            ItemKind::State { name, .. }
            | ItemKind::Sub { name, .. }
            | ItemKind::Type { name, .. }
            | ItemKind::Const { name, .. }
            | ItemKind::Var { name, .. }
            | ItemKind::Job { name, .. }
            | ItemKind::Task { name, .. }
            | ItemKind::Program { name, .. }
            | ItemKind::Downlist { keyword: name, .. } => name,
        }
    }
}

/// What a `type` item defines.
#[derive(Debug, Clone)]
pub enum TypeDef {
    /// `type Rate = sp<B9>;`: another name for a type.
    Alias(TypeRef),
    /// `enum Phase { Braking, Approach }`: its variants, at least one, in order.
    Enum(Vec<Ident>),
    /// `type NavState = { at: time, … };`: its fields, at least one, in order.
    Record(Vec<FieldDef>),
}

/// A record's field: `at: time`.
#[derive(Debug, Clone)]
pub struct FieldDef {
    pub name: Ident,
    pub ty: TypeRef,
    pub span: Span,
}

/// A type as written: `int`, `sp<B3>`, `dp<B-6>`, `sp<B9, m/s>`, `int in 0..7`, `$pinball::Key`.
#[derive(Debug, Clone)]
pub struct TypeRef {
    /// The module that declares it, as in `$pinball::Key`. `None` is the module it is written in.
    pub module: Option<Ident>,
    pub name: Ident,
    pub args: Vec<TypeArg>,
    /// The range it declares (semantics 2.5), if any. Not after `as`.
    pub range: Option<Box<TypeRange>>,
    pub span: Span,
}

/// `in lo..hi` after a type: inclusive, and the bounds are constants.
#[derive(Debug, Clone)]
pub struct TypeRange {
    pub lo: Expr,
    pub hi: Expr,
    pub span: Span,
}

/// One argument between a type's `<` and `>`.
#[derive(Debug, Clone)]
pub enum TypeArg {
    /// A name, such as the scale `B3`.
    Name(Ident),
    /// A name, a minus and a number, as in the scale `B-6`.
    Minus { name: Ident, number: Number },
    /// A unit of more than one name, or one starting `1/`: `m/s`, `kg*m/s2`, `1/s`. A unit of
    /// one name, `m`, is a [`TypeArg::Name`].
    Unit(UnitRef),
    /// A type, as in `vec<sp<B9, m/s>>`: one with arguments of its own. A type with none is a
    /// [`TypeArg::Name`].
    Type(Box<TypeRef>),
}

impl TypeArg {
    #[must_use]
    pub fn span(&self) -> Span {
        match self {
            TypeArg::Name(name) => name.span,
            TypeArg::Minus { name, number } => name.span.to(number.span),
            TypeArg::Unit(unit) => unit.span,
            TypeArg::Type(ty) => ty.span,
        }
    }
}

#[derive(Debug, Clone)]
pub struct Param {
    pub name: Ident,
    pub ty: TypeRef,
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
    /// `x = e` or `x.f = e`. The parser takes any operand as the target, so a statement needs
    /// one token of lookahead; `resolve` rejects one that isn't a variable or its field.
    Assign {
        target: Expr,
        value: Expr,
    },
    Expr(Expr),
    Asm(Asm),
    Return(Option<Expr>),
    /// `done`: the program has finished.
    Done,
    /// `goto S(args)`: save state `S` with these arguments, named as in a call, and run it.
    /// `rest` is the span of a `..` after them, which keeps every parameter not named. With
    /// `else_`, `goto S(…) else { … }`: the block runs instead when the arguments don't meet
    /// `S`'s `requires`.
    Goto {
        state: Path,
        args: Vec<Arg>,
        /// Written `goto S;`, with no parentheses, which gives no arguments.
        bare: bool,
        rest: Option<Span>,
        else_: Option<Block>,
        /// `then { … }` or `then goto X(…);`: what runs after `S` takes one of its exits.
        then: Option<Then>,
    },
    /// `exit name(values)`: ends a state that declares the exit, with these values.
    Exit {
        name: Ident,
        args: Vec<Arg>,
    },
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
    /// `commit { … }`: permission for the `once` actions in the block. It has no value.
    Commit(Block),
    /// A statement that didn't parse. Its error has been reported.
    Error,
}

/// `@asm OP`, `@asm OP LABEL` or `@asm OP (local)`, optionally with declarations first:
/// `@asm(effect: repeatable) TC EXIT`.
#[derive(Debug, Clone)]
pub struct Asm {
    /// What the instruction declares about itself, as written: `resolve` checks the names.
    pub decls: Vec<AsmDecl>,
    pub op: Ident,
    pub operand: Option<AsmOperand>,
}

/// `name: value` in an `@asm` declaration list, such as `effect: repeatable`.
#[derive(Debug, Clone)]
pub struct AsmDecl {
    pub name: Ident,
    pub value: Ident,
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
    /// `commit f(…)`: a call with permission for its `once` action. Its value is the call's.
    Commit {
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
    /// `e.f`: a record's field.
    Field {
        base: Box<Expr>,
        field: Ident,
    },
    /// `v[i]`: a component of a `vec`.
    Index {
        base: Box<Expr>,
        index: Box<Expr>,
    },
    /// `[a, b, c]`: a `vec`'s components, as written: the compiler checks there are three.
    Vector(Vec<Expr>),
    /// `NavState { at: t, … }`: a record, with its fields in any order.
    Record {
        ty: Ident,
        fields: Vec<FieldInit>,
    },
    /// `match scrutinee { pattern => arm, … }`. As a statement, its arms' values are dropped.
    Match {
        scrutinee: Box<Expr>,
        arms: Vec<Arm>,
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
    pub unit: Option<UnitRef>,
    /// Written with a `~` in front: its rounding to its type is accepted.
    pub approx: bool,
    pub span: Span,
}

/// A unit as written, in a type or glued to a literal: names, each with an optional power, joined
/// by `*` and `/` and read left to right, so `kg*m/s2` is kg·m·s⁻². What the names mean is the
/// compiler's business: here a unit is only its spelling.
#[derive(Debug, Clone)]
pub struct UnitRef {
    pub terms: Vec<UnitTerm>,
    pub span: Span,
}

/// One name of a unit and the operator before it; the first term's is `*`.
#[derive(Debug, Clone)]
pub struct UnitTerm {
    pub op: UnitOp,
    /// The name with its power, as written: `s2`, `m`, or `1` in `1/s`.
    pub name: Ident,
}

#[derive(Debug, Clone, Copy, PartialEq, Eq)]
pub enum UnitOp {
    Mul,
    Div,
}

impl UnitRef {
    /// A unit glued to a literal, `m/s2` in `1.0m/s2`, split at its `/`s. `start` is where
    /// `text` starts in `file`. A literal's unit has no `*` (the lexer stops at one).
    #[must_use]
    pub fn glued(text: &str, file: FileId, start: u32) -> UnitRef {
        let mut terms = Vec::new();
        let mut offset = start;
        for (i, name) in text.split('/').enumerate() {
            let len = u32::try_from(name.len()).expect("a unit is shorter than its file");
            terms.push(UnitTerm {
                op: if i == 0 { UnitOp::Mul } else { UnitOp::Div },
                name: Ident {
                    name: name.to_string(),
                    span: Span::new(file, offset, offset + len),
                },
            });
            offset += len + 1;
        }
        let end = start + u32::try_from(text.len()).expect("a unit is shorter than its file");
        UnitRef {
            terms,
            span: Span::new(file, start, end),
        }
    }
}

impl std::fmt::Display for UnitRef {
    fn fmt(&self, f: &mut std::fmt::Formatter<'_>) -> std::fmt::Result {
        for (i, term) in self.terms.iter().enumerate() {
            match (i, term.op) {
                (0, _) => {}
                (_, UnitOp::Mul) => f.write_str("*")?,
                (_, UnitOp::Div) => f.write_str("/")?,
            }
            f.write_str(&term.name.name)?;
        }
        Ok(())
    }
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

/// `name`, `module::name` or `Enum::Variant`, or `$module::Enum::Variant`.
#[derive(Debug, Clone)]
pub struct Path {
    /// The module of the enum in `$module::Enum::Variant`, where `module` is the enum. Only a
    /// value or a pattern takes that form.
    pub enum_module: Option<Ident>,
    pub module: Option<Ident>,
    pub name: Ident,
    pub span: Span,
}

/// `pattern => body`.
#[derive(Debug, Clone)]
pub struct Arm {
    pub pattern: Pattern,
    pub body: ArmBody,
    pub span: Span,
}

#[derive(Debug, Clone)]
pub enum ArmBody {
    Expr(Expr),
    Block(Block),
}

#[derive(Debug, Clone)]
pub struct Pattern {
    pub kind: PatternKind,
    pub span: Span,
}

#[derive(Debug, Clone)]
pub enum PatternKind {
    /// `_`: anything.
    Wild,
    Bool(bool),
    /// `Phase::Braking`, or a name: `None`.
    Path(Path),
    /// `Some(x)`: a path applied to a pattern.
    Apply {
        path: Path,
        inner: Box<Pattern>,
    },
}

/// An argument: `value: a + 1`, or just `a + 1` where position says what it is.
#[derive(Debug, Clone)]
pub struct Arg {
    pub name: Option<Ident>,
    pub value: Expr,
    pub span: Span,
}

/// A field of a record literal: `at: t`.
#[derive(Debug, Clone)]
pub struct FieldInit {
    pub name: Ident,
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
        if self.approx {
            f.write_str("~")?;
        }
        write!(f, "{}", self.value)?;
        if let Some(unit) = &self.unit {
            write!(f, "{unit}")?;
        }
        Ok(())
    }
}

/// `first` and then `rest`. For the grammar.
pub(crate) fn prepend<T>(first: T, rest: Option<Vec<T>>) -> Vec<T> {
    let mut v = rest.unwrap_or_default();
    v.insert(0, first);
    v
}

/// A clause of a state's header, as the parser meets them.
#[derive(Debug, Clone)]
pub enum StateClause {
    Requires(RequiresClause),
    Exits(ExitsClause),
}

/// `exits { … }` in a state's header.
#[derive(Debug, Clone)]
pub struct ExitsClause {
    pub exits: Vec<ExitDecl>,
    pub span: Span,
}

/// One exit: `locked(alt: Altitude)`, or `timed_out` with no values.
#[derive(Debug, Clone)]
pub struct ExitDecl {
    pub name: Ident,
    pub values: Vec<Param>,
    pub span: Span,
}

/// What follows a `goto` into a state with exits.
#[derive(Debug, Clone)]
pub enum Then {
    /// `then { locked(alt) => { … } timed_out => { … } }`.
    Arms(Vec<ThenArm>, Span),
    /// `then goto X(…);`, the one arm of a target with a single exit that has no values. The
    /// statement is that `goto`.
    Goto(Box<Stmt>),
}

/// `locked(alt, _) => { … }`, `locked(..) => { … }` or `timed_out => { … }`.
#[derive(Debug, Clone)]
pub struct ThenArm {
    pub exit: Ident,
    pub binds: ArmBinds,
    pub body: Block,
    pub span: Span,
}

/// The names an arm gives an exit's values, in order.
#[derive(Debug, Clone)]
pub enum ArmBinds {
    /// `name(a, _)`, or just `name`: one for each value, `None` for `_`.
    Each(Vec<Option<Ident>>),
    /// `name(..)`: none of them.
    Ignore(Span),
}

/// `requires { a, b }` in a state's header, or the bare `requires a`, which is an error.
#[derive(Debug, Clone)]
pub struct RequiresClause {
    pub conds: Vec<Expr>,
    pub braced: bool,
    pub span: Span,
}
