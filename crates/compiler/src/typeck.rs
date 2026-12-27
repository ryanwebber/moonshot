//! Type checking: gives every expression in the HIR its type (semantics 2 and 3).
//!
//! `resolve` leaves the types `UNKNOWN`, literals as written and `as` unchecked. This pass walks
//! each body in order and, for each expression, checks it against the type its context expects.
//! A literal takes its type from that context (semantics 2.3), a number widens implicitly to a
//! type that holds its range (2.4), and an `as` becomes a `Convert`. Every error is reported, and
//! an expression that fails becomes `ExprKind::Error`, so one mistake doesn't cause others.

use std::{cmp::Ordering, mem};

use agc::arith::{self, Fixed, Precision};
use syntax::{
    Code, Diagnostic, Diagnostics, ErrorReported, Span,
    index::{Idx, IndexVec},
};

use crate::{
    TEST_WORDS,
    hir::{
        Arg, ArithMode, ArithOp, Block, CmpOp, Conversion, Expr, ExprKind, FnId, Function, Guard, Hir, Local, LocalId, LogicOp,
        Stmt, StmtKind, UnOp,
    },
    literal::{self, Literal},
    symbol::{Interner, Symbol},
    types::{self, TyId, Types, scale_in_range},
};

/// Checks every body in `hir`, filling in the types `resolve` left unknown.
pub fn check(hir: &mut Hir, interner: &Interner, types: &mut Types, diagnostics: &mut Diagnostics) {
    // Every parameter has a written type, so calls can be checked before their callee's body is,
    // and a body can call itself.
    let params: IndexVec<FnId, Vec<(Symbol, TyId)>> = hir
        .fns
        .iter()
        .map(|f| f.params().map(|p| (f.locals[p].name, f.locals[p].ty)).collect())
        .collect();
    for id in hir.fns.ids() {
        let f = &mut hir.fns[id];
        let mut locals = mem::take(&mut f.locals);
        let end = f.body.end;
        let body = mem::replace(&mut f.body, Block { stmts: Vec::new(), end });
        let body = Checker {
            fns: &hir.fns,
            params: &params,
            interner,
            types,
            diagnostics,
            f: id,
            locals: &mut locals,
        }
        .block(body);
        let f = &mut hir.fns[id];
        f.locals = locals;
        f.body = body;
    }
}

struct Checker<'a> {
    /// Every function's signature. The one being checked has its locals and body taken out.
    fns: &'a IndexVec<FnId, Function>,
    /// Each function's parameters' names and types.
    params: &'a IndexVec<FnId, Vec<(Symbol, TyId)>>,
    interner: &'a Interner,
    types: &'a mut Types,
    diagnostics: &'a mut Diagnostics,
    f: FnId,
    locals: &'a mut IndexVec<LocalId, Local>,
}

/// What a literal takes its type from (semantics 2.3), and a quotient its scale (3.1).
#[derive(Debug, Clone, Copy)]
enum Hint {
    /// Nothing: a whole literal is an `int`, and a fraction is an error.
    None,
    /// The type of the place it goes, or of the other operand.
    Num(arith::Ty),
    /// An operand of `*` or `/`: a literal gets the smallest `sp` that holds it.
    Factor,
}

impl Checker<'_> {
    fn error(&mut self, diagnostic: Diagnostic) -> ErrorReported {
        self.diagnostics.emit(diagnostic)
    }

    /// Proof of the error behind a type that failed to resolve.
    fn reported(&self) -> ErrorReported {
        self.diagnostics
            .error_reported()
            .expect("a type that failed to resolve was reported")
    }

    fn name(&self, symbol: Symbol) -> &str {
        self.interner.get(symbol)
    }

    fn block(&mut self, block: Block) -> Block {
        Block {
            stmts: block.stmts.into_iter().map(|s| self.stmt(s)).collect(),
            end: block.end,
        }
    }

    fn stmt(&mut self, stmt: Stmt) -> Stmt {
        let span = stmt.span;
        let kind = match stmt.kind {
            StmtKind::Let { local, init } => {
                let ty = self.locals[local].ty;
                let init = if ty == TyId::UNKNOWN {
                    let init = self.value(init, Hint::None);
                    self.locals[local].ty = init.ty;
                    init
                } else {
                    let init = self.value(init, self.hint(ty));
                    let label = format!(
                        "`{}` is declared `{}`",
                        self.name(self.locals[local].name),
                        self.types.display(ty)
                    );
                    self.coerce(init, ty, label)
                };
                StmtKind::Let { local, init }
            }
            StmtKind::Assign { local, value } => {
                let ty = self.locals[local].ty;
                let value = self.value(value, self.hint(ty));
                let label = format!("`{}` is a `{}`", self.name(self.locals[local].name), self.types.display(ty));
                StmtKind::Assign {
                    local,
                    value: self.coerce(value, ty, label),
                }
            }
            StmtKind::Expr(e) => StmtKind::Expr(self.expr(e, Hint::None)),
            StmtKind::If { cond, then, else_ } => StmtKind::If {
                cond: self.condition(cond),
                then: self.block(then),
                else_: else_.map(|b| self.block(b)),
            },
            StmtKind::For { local, lo, hi, body } => StmtKind::For {
                local,
                lo,
                hi,
                body: self.block(body),
            },
            StmtKind::While {
                cond,
                bound,
                body,
                else_,
            } => StmtKind::While {
                cond: self.condition(cond),
                bound,
                body: self.block(body),
                else_: else_.map(|b| self.block(b)),
            },
            StmtKind::Return(value) => StmtKind::Return(self.return_value(value, span)),
            kind @ (StmtKind::Done | StmtKind::Asm { .. }) => kind,
        };
        Stmt { kind, span }
    }

    /// The value a sub returns, which must match its return type. `resolve` has already reported
    /// a `return` in a state.
    fn return_value(&mut self, value: Option<Expr>, span: Span) -> Option<Expr> {
        let f = &self.fns[self.f];
        let (name, ret) = (self.name(f.name).to_string(), f.ret);
        match (value, ret == TyId::UNIT) {
            (Some(v), true) => {
                let v = self.value(v, Hint::None);
                let ty = self.types.display(v.ty);
                self.error(
                    Diagnostic::error(
                        Code::UnexpectedReturnValue,
                        format!("`{name}` doesn't return a value"),
                        v.span,
                        "this value has nowhere to go",
                    )
                    .with_help(format!("declare the return type: `sub {name}(…) -> {ty}`")),
                );
                Some(v)
            }
            (None, false) => {
                self.error(Diagnostic::error(
                    Code::MissingReturnValue,
                    format!("`{name}` must return a value"),
                    span,
                    "returns nothing",
                ));
                None
            }
            (Some(v), false) => {
                let v = self.value(v, self.hint(ret));
                let label = format!("`{name}` returns `{}`", self.types.display(ret));
                Some(self.coerce(v, ret, label))
            }
            (None, true) => None,
        }
    }

    /// A condition, which must be a `bool`.
    fn condition(&mut self, e: Expr) -> Expr {
        let cond = self.value(e, Hint::None);
        self.expect(cond, TyId::BOOL, "a condition must be a `bool`".to_string())
    }

    /// What a literal or a quotient in an expression whose place has type `ty` takes its type
    /// from.
    fn hint(&self, ty: TyId) -> Hint {
        self.types.get(ty).num().map_or(Hint::None, Hint::Num)
    }

    /// `e`, converted to `want` if that's implicit (semantics 2.4): a number widens to a type that
    /// holds its range. Otherwise the error says how to convert it, or that it's the wrong type.
    fn coerce(&mut self, e: Expr, want: TyId, label: String) -> Expr {
        let (Some(from), Some(to)) = (self.types.get(e.ty).num(), self.types.get(want).num()) else {
            return self.expect(e, want, label);
        };
        if from == to {
            return e;
        }
        if to.holds(from) {
            return widen(e, want);
        }
        let (want_name, got_name) = (self.types.display(want), self.types.display(e.ty));
        let reported = self.error(
            Diagnostic::error(
                Code::NoImplicitConversion,
                format!("`{got_name}` doesn't implicitly convert to `{want_name}`"),
                e.span,
                format!("this is `{got_name}`"),
            )
            .with_note(label)
            .with_note(format!("`{want_name}` doesn't hold every value of `{got_name}`"))
            .with_help(format!("convert it with `as {want_name}`, which checks that the value fits")),
        );
        error_expr(reported, e.span)
    }

    /// `e`, if it has type `want`. Otherwise reports the mismatch, with `label` saying why `want`
    /// was expected, and gives an error expression. An expression that already failed is passed
    /// through, so one mistake isn't reported twice.
    fn expect(&mut self, e: Expr, want: TyId, label: String) -> Expr {
        if e.ty == want || e.ty == TyId::ERROR || want == TyId::ERROR {
            return e;
        }
        let (want_name, got_name) = (self.types.display(want), self.types.display(e.ty));
        let reported = self.error(
            Diagnostic::error(
                Code::TypeMismatch,
                format!("expected `{want_name}`, found `{got_name}`"),
                e.span,
                format!("this is `{got_name}`"),
            )
            .with_note(label),
        );
        error_expr(reported, e.span)
    }

    /// Checks an expression whose value is used: one with no value, such as a call to a sub that
    /// returns nothing, is an error here.
    fn value(&mut self, e: Expr, hint: Hint) -> Expr {
        let value = self.expr(e, hint);
        if value.ty != TyId::UNIT {
            return value;
        }
        let d = match &value.kind {
            ExprKind::Call { callee, .. } => {
                let callee = &self.fns[*callee];
                Diagnostic::error(
                    Code::NoValue,
                    format!("`{}` doesn't return a value, but its result is used", self.name(callee.name)),
                    value.span,
                    "used as a value here",
                )
                .with_secondary(callee.span, "declared with no return type here")
            }
            _ => Diagnostic::error(
                Code::NoValue,
                "this has no value, but it's used as one",
                value.span,
                "used as a value here",
            ),
        };
        error_expr(self.error(d), value.span)
    }

    fn expr(&mut self, e: Expr, hint: Hint) -> Expr {
        let span = e.span;
        match e.kind {
            ExprKind::Literal(literal) => self.literal(literal, span, hint),
            ExprKind::Bool(b) => self.typed(ExprKind::Bool(b), TyId::BOOL, span),
            ExprKind::Local(l) => {
                let ty = self.locals[l].ty;
                self.typed(ExprKind::Local(l), ty, span)
            }
            ExprKind::Call { callee, args } => self.call(callee, args, span),
            ExprKind::Unary {
                op: op @ (UnOp::Neg | UnOp::Abs),
                operand,
            } => {
                let operand = self.value(*operand, hint);
                self.number_op(op, operand, span)
            }
            ExprKind::Unary { op: UnOp::Not, operand } => {
                let operand = self.value(*operand, Hint::None);
                let operand = self.expect(operand, TyId::BOOL, "`not` works on `bool`".to_string());
                if let ExprKind::Error(reported) = operand.kind {
                    return error_expr(reported, span);
                }
                let operand = Box::new(operand);
                self.typed(ExprKind::Unary { op: UnOp::Not, operand }, TyId::BOOL, span)
            }
            ExprKind::Binary { op, mode, lhs, rhs } => self.sum(op, mode, *lhs, *rhs, span, hint),
            ExprKind::Mul { lhs, rhs } => self.product(*lhs, *rhs, span),
            ExprKind::Div { lhs, rhs, guard } => self.quotient(*lhs, *rhs, guard, span, hint),
            ExprKind::Compare { op, lhs, rhs } => {
                let (lhs, rhs) = self.operands(*lhs, *rhs, Hint::None);
                self.compare(op, lhs, rhs, span)
            }
            ExprKind::Logic { op, lhs, rhs } => self.logic(op, *lhs, *rhs, span),
            ExprKind::As { operand, to, guard } => self.cast(*operand, to, guard, span),
            ExprKind::SetRaw { slot, value } => self.set_raw(slot, *value, span),
            ExprKind::Alarm(code) => self.typed(ExprKind::Alarm(code), TyId::UNIT, span),
            ExprKind::Check { cond, code } => {
                let cond = self.condition(*cond);
                if let ExprKind::Error(reported) = cond.kind {
                    return error_expr(reported, span);
                }
                let cond = Box::new(cond);
                self.typed(ExprKind::Check { cond, code }, TyId::UNIT, span)
            }
            ExprKind::Clamp { value, lo, hi } => self.clamp(*value, *lo, *hi, span, hint),
            ExprKind::Error(reported) => error_expr(reported, span),
            ExprKind::Num(_) | ExprKind::Convert { .. } => unreachable!("only typeck makes numbers and conversions"),
        }
    }

    /// An expression of type `ty`. A local or a call whose type failed to resolve is an error
    /// expression, so everything that has type `Error` is `ExprKind::Error`.
    fn typed(&self, kind: ExprKind, ty: TyId, span: Span) -> Expr {
        if ty == TyId::ERROR {
            return error_expr(self.reported(), span);
        }
        Expr { kind, ty, span }
    }

    /// The number type of an operand, or the error that it isn't one. `label` says what needs a
    /// number.
    fn operand_num(&mut self, e: &Expr, label: impl FnOnce() -> String) -> Result<arith::Ty, ErrorReported> {
        if let ExprKind::Error(reported) = e.kind {
            return Err(reported);
        }
        match self.types.get(e.ty).num() {
            Some(ty) => Ok(ty),
            None => {
                let got = self.types.display(e.ty);
                Err(self.error(
                    Diagnostic::error(
                        Code::TypeMismatch,
                        format!("expected a number, found `{got}`"),
                        e.span,
                        format!("this is `{got}`"),
                    )
                    .with_note(label()),
                ))
            }
        }
    }

    /// Both operands of an arithmetic operator, as numbers.
    fn operand_nums(&mut self, lhs: &Expr, rhs: &Expr, symbol: &str) -> Result<(arith::Ty, arith::Ty), ErrorReported> {
        let label = || format!("`{symbol}` works on numbers");
        match (self.operand_num(lhs, label), self.operand_num(rhs, label)) {
            (Ok(a), Ok(b)) => Ok((a, b)),
            (Err(reported), _) | (_, Err(reported)) => Err(reported),
        }
    }

    /// `-x` or `abs(x)`: a number of the same type.
    fn number_op(&mut self, op: UnOp, operand: Expr, span: Span) -> Expr {
        let ty = operand.ty;
        if let Err(reported) = self.operand_num(&operand, || format!("`{}` works on numbers", op.symbol())) {
            return error_expr(reported, span);
        }
        let operand = Box::new(operand);
        Expr {
            kind: ExprKind::Unary { op, operand },
            ty,
            span,
        }
    }

    /// The two operands of `+`, `-` or a comparison. A literal takes its type from the other
    /// operand (semantics 2.3), so that one is checked first.
    fn operands(&mut self, lhs: Expr, rhs: Expr, hint: Hint) -> (Expr, Expr) {
        let from = |cx: &Self, e: &Expr| cx.types.get(e.ty).num().map_or(hint, Hint::Num);
        let is_literal = |e: &Expr| matches!(e.kind, ExprKind::Literal(_));
        match (is_literal(&lhs), is_literal(&rhs)) {
            (false, true) => {
                let lhs = self.value(lhs, hint);
                let rhs = self.value(rhs, from(self, &lhs));
                (lhs, rhs)
            }
            (true, false) => {
                let rhs = self.value(rhs, hint);
                let lhs = self.value(lhs, from(self, &rhs));
                (lhs, rhs)
            }
            _ => (self.value(lhs, hint), self.value(rhs, hint)),
        }
    }

    /// `a + b` or `a - b`: at the larger scale, and `dp` if either is (semantics 3.1).
    fn sum(&mut self, op: ArithOp, mode: ArithMode, lhs: Expr, rhs: Expr, span: Span, hint: Hint) -> Expr {
        let (lhs, rhs) = self.operands(lhs, rhs, hint);
        let (a, b) = match self.operand_nums(&lhs, &rhs, op.symbol()) {
            Ok(tys) => tys,
            Err(reported) => return error_expr(reported, span),
        };
        let ty = self.types.num(arith::Ty::common(a, b));
        let (lhs, rhs) = (Box::new(widen(lhs, ty)), Box::new(widen(rhs, ty)));
        Expr {
            kind: ExprKind::Binary { op, mode, lhs, rhs },
            ty,
            span,
        }
    }

    /// `a * b`: a `dp` at the sum of the scales.
    fn product(&mut self, lhs: Expr, rhs: Expr, span: Span) -> Expr {
        let lhs = self.value(lhs, Hint::Factor);
        let rhs = self.value(rhs, Hint::Factor);
        let (a, b) = match self.operand_nums(&lhs, &rhs, "*") {
            Ok(tys) => tys,
            Err(reported) => return error_expr(reported, span),
        };
        if a.precision == Precision::Double && b.precision == Precision::Double {
            let reported = self.error(
                Diagnostic::error(
                    Code::Unsupported,
                    "`dp` times `dp` isn't supported yet",
                    span,
                    "not supported yet",
                )
                .with_note("it's the interpreter's `DMP` (semantics 3.4)")
                .with_help("convert one side to an `sp` with `as`"),
            );
            return error_expr(reported, span);
        }
        let k = i64::from(a.scale.exponent()) + i64::from(b.scale.exponent());
        let Some(scale) = scale_in_range(k) else {
            let reported = self.error(scale_out_of_range(
                format!("the product's scale, B{k}, is out of range"),
                span,
            ));
            return error_expr(reported, span);
        };
        let (lhs, rhs) = (Box::new(lhs), Box::new(rhs));
        Expr {
            kind: ExprKind::Mul { lhs, rhs },
            ty: self.types.num(arith::Ty::dp(scale)),
            span,
        }
    }

    /// `a / b`: an `sp` at the scale of what the quotient goes into, or B(a−b) (semantics 3.1).
    fn quotient(&mut self, lhs: Expr, rhs: Expr, guard: Guard, span: Span, hint: Hint) -> Expr {
        let lhs = self.value(lhs, Hint::Factor);
        let rhs = self.value(rhs, Hint::Factor);
        let (a, b) = match self.operand_nums(&lhs, &rhs, "/") {
            Ok(tys) => tys,
            Err(reported) => return error_expr(reported, span),
        };
        if b.precision == Precision::Double {
            let reported = self.error(
                Diagnostic::error(
                    Code::Unsupported,
                    "dividing by a `dp` isn't supported yet",
                    span,
                    "not supported yet",
                )
                .with_note("it's the interpreter's `DDV` (semantics 3.4)")
                .with_help("convert the divisor to an `sp` with `as`"),
            );
            return error_expr(reported, span);
        }
        let scale = match hint {
            Hint::Num(ty) => ty.scale,
            Hint::None | Hint::Factor => {
                let k = i64::from(a.scale.exponent()) - i64::from(b.scale.exponent());
                let Some(scale) = scale_in_range(k) else {
                    let reported = self.error(scale_out_of_range(
                        format!("the quotient's scale, B{k}, is out of range"),
                        span,
                    ));
                    return error_expr(reported, span);
                };
                scale
            }
        };
        let (lhs, rhs) = (Box::new(lhs), Box::new(rhs));
        Expr {
            kind: ExprKind::Div { lhs, rhs, guard },
            ty: self.types.num(arith::Ty::sp(scale)),
            span,
        }
    }

    /// `a and b`, `a or b`: on `bool`s.
    fn logic(&mut self, op: LogicOp, lhs: Expr, rhs: Expr, span: Span) -> Expr {
        let label = || format!("`{}` works on `bool`", op.symbol());
        let lhs = self.value(lhs, Hint::None);
        let rhs = self.value(rhs, Hint::None);
        let lhs = self.expect(lhs, TyId::BOOL, label());
        let rhs = self.expect(rhs, TyId::BOOL, label());
        for side in [&lhs, &rhs] {
            if let ExprKind::Error(reported) = side.kind {
                return error_expr(reported, span);
            }
        }
        let (lhs, rhs) = (Box::new(lhs), Box::new(rhs));
        Expr {
            kind: ExprKind::Logic { op, lhs, rhs },
            ty: TyId::BOOL,
            span,
        }
    }

    /// A comparison. Numbers of different types are compared exactly, both converted to a type
    /// that holds each exactly; `==` and `!=` also compare two `bool`s.
    fn compare(&mut self, op: CmpOp, lhs: Expr, rhs: Expr, span: Span) -> Expr {
        let symbol = op.symbol();
        for side in [&lhs, &rhs] {
            if let ExprKind::Error(reported) = side.kind {
                return error_expr(reported, span);
            }
        }
        let (lhs, rhs) = match (self.types.get(lhs.ty).num(), self.types.get(rhs.ty).num()) {
            (Some(a), Some(b)) => {
                let Some(exact) = exact_common(a, b) else {
                    let reported = self.error(
                        Diagnostic::error(
                            Code::Unsupported,
                            format!("comparing an `{a}` with a `{b}` exactly needs more than two words"),
                            span,
                            "not supported",
                        )
                        .with_help("convert one side with `as` first"),
                    );
                    return error_expr(reported, span);
                };
                let ty = self.types.num(exact);
                (widen(lhs, ty), widen(rhs, ty))
            }
            _ if op.is_ordering() => {
                let label = || format!("`{symbol}` compares numbers");
                for side in [&lhs, &rhs] {
                    if let Err(reported) = self.operand_num(side, label) {
                        return error_expr(reported, span);
                    }
                }
                unreachable!("one side isn't a number")
            }
            _ => {
                let rhs = self.expect(rhs, lhs.ty, format!("`{symbol}` compares two values of one type"));
                if let ExprKind::Error(reported) = rhs.kind {
                    return error_expr(reported, span);
                }
                (lhs, rhs)
            }
        };
        let (lhs, rhs) = (Box::new(lhs), Box::new(rhs));
        Expr {
            kind: ExprKind::Compare { op, lhs, rhs },
            ty: TyId::BOOL,
            span,
        }
    }

    /// `value as to`: a conversion between numbers, checked when it can lose range (semantics
    /// 2.4). `resolve` has reported a `to` that failed to resolve.
    fn cast(&mut self, value: Expr, to: TyId, guard: Guard, span: Span) -> Expr {
        // `saturate(a / b as T)` saturates the quotient, which the `as` gives its type; around
        // another `as`, it applies to that one only.
        let of_division = matches!(value.kind, ExprKind::Div { .. });
        let mut value = self.value(value, self.hint(to));
        if let ExprKind::Error(reported) = value.kind {
            return error_expr(reported, span);
        }
        let (Some(from_num), Some(to_num)) = (self.types.get(value.ty).num(), self.types.get(to).num()) else {
            let (from, to) = (self.types.display(value.ty), self.types.display(to));
            let reported = self.error(
                Diagnostic::error(
                    Code::BadCast,
                    format!("`as` can't convert `{from}` to `{to}`"),
                    span,
                    "`as` converts a number to a number",
                )
                .with_help("use an `if` to choose a number for each value"),
            );
            return error_expr(reported, span);
        };
        if from_num == to_num {
            if guard == Guard::Saturate
                && of_division
                && let ExprKind::Div { guard: g, .. } = &mut value.kind
            {
                *g = guard;
            }
            return Expr { span, ..value };
        }
        let kind = if to_num.holds(from_num) {
            Conversion::Widen
        } else {
            Conversion::Narrow(guard)
        };
        Expr {
            kind: ExprKind::Convert {
                operand: Box::new(value),
                kind,
            },
            ty: to,
            span,
        }
    }

    /// A call: `resolve` has matched its arguments to parameters, each of which they must convert
    /// to.
    fn call(&mut self, callee: FnId, args: Vec<Arg>, span: Span) -> Expr {
        let callee_name = self.name(self.fns[callee].name).to_string();
        let mut reported = None;
        let args = args
            .into_iter()
            .map(|arg| {
                let (name, ty) = self.params[callee][arg.param.index()];
                let label = format!(
                    "parameter `{}` of `{callee_name}` is `{}`",
                    self.name(name),
                    self.types.display(ty)
                );
                let value = self.value(arg.value, self.hint(ty));
                let value = self.coerce(value, ty, label);
                if let ExprKind::Error(r) = value.kind {
                    reported = Some(r);
                }
                Arg { param: arg.param, value }
            })
            .collect();
        if let Some(reported) = reported {
            return error_expr(reported, span);
        }
        self.typed(ExprKind::Call { callee, args }, self.fns[callee].ret, span)
    }

    /// `clamp(x, lo: a, hi: b)`: `x`'s type, which `a` and `b` convert to. Constant ends must be
    /// in order; ends known only as the program runs give `b` when they aren't.
    fn clamp(&mut self, value: Expr, lo: Expr, hi: Expr, span: Span, hint: Hint) -> Expr {
        let value = self.value(value, hint);
        let ty = match self.operand_num(&value, || "`clamp` works on numbers".to_string()) {
            Ok(ty) => self.types.num(ty),
            Err(reported) => {
                // The ends, for the errors in them.
                self.value(lo, Hint::None);
                self.value(hi, Hint::None);
                return error_expr(reported, span);
            }
        };
        let end = |cx: &mut Self, e: Expr, which: &str| {
            let e = cx.value(e, cx.hint(ty));
            let label = format!("`clamp`'s `{which}` converts to its value's type, `{}`", cx.types.display(ty));
            cx.coerce(e, ty, label)
        };
        let lo = end(self, lo, "lo");
        let hi = end(self, hi, "hi");
        for e in [&lo, &hi] {
            if let ExprKind::Error(reported) = e.kind {
                return error_expr(reported, span);
            }
        }
        if let (ExprKind::Num(a), ExprKind::Num(b)) = (&lo.kind, &hi.kind)
            && Fixed::compare(*a, *b) == Ordering::Greater
        {
            let reported = self.error(
                Diagnostic::error(
                    Code::EmptyClamp,
                    "`clamp`'s `lo` is above its `hi`",
                    span,
                    "no value is between these",
                )
                .with_secondary(lo.span, "`lo`")
                .with_secondary(hi.span, "`hi`"),
            );
            return error_expr(reported, span);
        }
        Expr {
            kind: ExprKind::Clamp {
                value: Box::new(value),
                lo: Box::new(lo),
                hi: Box::new(hi),
            },
            ty,
            span,
        }
    }

    /// `$tests::set_raw(slot: n, value: e)`: `e` must be a number whose words fit from `slot` on.
    fn set_raw(&mut self, slot: u8, value: Expr, span: Span) -> Expr {
        let value = self.value(value, Hint::None);
        let ty = match self.operand_num(&value, || "`set_raw` stores a number's words".to_string()) {
            Ok(ty) => ty,
            Err(reported) => return error_expr(reported, span),
        };
        let words = types::Ty::Num(ty).words();
        if u32::from(slot) + words > u32::from(TEST_WORDS) {
            let reported = self.error(Diagnostic::error(
                Code::LiteralOutOfRange,
                format!("a `{ty}` at slot {slot} doesn't fit in the {TEST_WORDS} test words"),
                value.span,
                format!("{words} words, and the last slot is {}", TEST_WORDS - 1),
            ));
            return error_expr(reported, span);
        }
        Expr {
            kind: ExprKind::SetRaw {
                slot,
                value: Box::new(value),
            },
            ty: TyId::UNIT,
            span,
        }
    }

    /// A number literal, rounded to the type `hint` gives it (semantics 2.3).
    fn literal(&mut self, literal: Literal, span: Span, hint: Hint) -> Expr {
        let ty = match hint {
            Hint::Num(ty) => ty,
            Hint::Factor => match literal::smallest_sp(literal.value) {
                Some(ty) => ty,
                None => {
                    let reported = self.error(scale_out_of_range(format!("`{literal}` is beyond every scale"), span));
                    return error_expr(reported, span);
                }
            },
            Hint::None if literal.value.is_whole() => arith::Ty::INT,
            Hint::None => {
                let reported = self.error(
                    Diagnostic::error(
                        Code::UntypedLiteral,
                        format!("`{literal}` needs a type"),
                        span,
                        "a fraction could have any scale",
                    )
                    .with_help(format!("give it one, as in `let a: sp<B0> = {literal};`, or with `as`")),
                );
                return error_expr(reported, span);
            }
        };
        match literal::typed(literal, ty, span, self.diagnostics) {
            Ok(value) => Expr {
                kind: ExprKind::Num(value),
                ty: self.types.num(ty),
                span,
            },
            Err(reported) => error_expr(reported, span),
        }
    }
}

pub(crate) fn error_expr(reported: ErrorReported, span: Span) -> Expr {
    Expr {
        kind: ExprKind::Error(reported),
        ty: TyId::ERROR,
        span,
    }
}

/// `e` converted to the number type `ty`, which holds its range, if it isn't one already.
fn widen(e: Expr, ty: TyId) -> Expr {
    if e.ty == ty {
        return e;
    }
    let span = e.span;
    Expr {
        kind: ExprKind::Convert {
            operand: Box::new(e),
            kind: Conversion::Widen,
        },
        ty,
        span,
    }
}

/// The type that holds both `a` and `b` exactly, for comparing them: the larger scale, and enough
/// fraction bits for the finer resolution. `None` if that takes more than two words.
fn exact_common(a: arith::Ty, b: arith::Ty) -> Option<arith::Ty> {
    let finest = |t: arith::Ty| i32::from(t.scale.exponent()) - t.precision.fraction_bits() as i32;
    let scale = a.scale.max(b.scale);
    let bits = i32::from(scale.exponent()) - finest(a).min(finest(b));
    let precision = [Precision::Single, Precision::Double]
        .into_iter()
        .find(|p| bits <= p.fraction_bits() as i32)?;
    Some(arith::Ty { precision, scale })
}

pub(crate) fn scale_out_of_range(message: String, span: Span) -> Diagnostic {
    Diagnostic::error(Code::ScaleOutOfRange, message, span, "out of range").with_note(format!(
        "scales are B-{} to B{}, far more than any quantity needs",
        types::MAX_SCALE,
        types::MAX_SCALE
    ))
}
