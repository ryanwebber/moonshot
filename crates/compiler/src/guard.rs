//! The `goto`s whose state's `requires` an enclosing `if` has already tested (semantics 6.5): `if
//! ok(r: x) { goto s(r: x); }` into `state s(r: int) requires ok(r: r)`. The test must be the
//! `requires` itself, with each parameter replaced by the `goto`'s argument for it, and nothing
//! it reads may be assigned in the branch. That's all: no logic, so `if a and b` doesn't prove
//! `requires a`. Each `requires` clause of a state is proven on its own, by an `if` or by range
//! analysis.

use std::collections::HashSet;

use syntax::{Span, index::Idx};

use crate::hir::{self, Arg, Block, Expr, ExprKind, FnId, Hir, LocalId, Stmt, StmtKind, UnOp};

/// Each `goto` statement in `f`, by its span, with the `requires` clauses of its state that an
/// enclosing `if` tests, by their index.
pub fn guarded(hir: &Hir, f: FnId) -> HashSet<(Span, usize)> {
    let mut g = Guards {
        hir,
        tests: Vec::new(),
        proven: HashSet::new(),
    };
    g.block(&hir.fns[f].body);
    g.proven
}

struct Guards<'a> {
    hir: &'a Hir,
    /// The conditions known to hold here: those of the enclosing `if`s whose branch tests them
    /// and doesn't assign what they read.
    tests: Vec<&'a Expr>,
    proven: HashSet<(Span, usize)>,
}

impl<'a> Guards<'a> {
    fn block(&mut self, block: &'a Block) {
        for stmt in &block.stmts {
            self.stmt(stmt);
        }
    }

    /// Runs `block` with `test` known to hold, if nothing in the block changes it.
    fn under(&mut self, test: &'a Expr, block: &'a Block) {
        let mut reads = Vec::new();
        locals(test, &mut reads);
        let holds = !writes_any(block, &reads);
        if holds {
            self.tests.push(test);
        }
        self.block(block);
        if holds {
            self.tests.pop();
        }
    }

    fn stmt(&mut self, stmt: &'a Stmt) {
        match &stmt.kind {
            StmtKind::If { cond, then, else_ } => {
                self.under(cond, then);
                if let Some(else_) = else_ {
                    match &cond.kind {
                        ExprKind::Unary { op: UnOp::Not, operand } => self.under(operand, else_),
                        _ => self.block(else_),
                    }
                }
            }
            StmtKind::For { body, .. } => self.block(body),
            StmtKind::While { body, else_, .. } => {
                self.block(body);
                if let Some(else_) = else_ {
                    self.block(else_);
                }
            }
            StmtKind::Match { arms, .. } => {
                for arm in arms {
                    self.block(&arm.body);
                }
            }
            StmtKind::Goto { state, args, else_, .. } => {
                // Each condition is proven on its own: `requires { a, b }` takes `if a` around
                // `if b`, but not `if a and b`.
                for (i, requires) in self.hir.fns[*state].requires.iter().enumerate() {
                    if self.tests.iter().any(|test| self.same(requires, test, Some(args))) {
                        self.proven.insert((stmt.span, i));
                    }
                }
                if let Some(else_) = else_ {
                    self.block(else_);
                }
            }
            StmtKind::Let { .. }
            | StmtKind::Assign { .. }
            | StmtKind::Expr(_)
            | StmtKind::Return(_)
            | StmtKind::Done
            | StmtKind::GotoRuntime { .. }
            | StmtKind::GotoTest(_)
            | StmtKind::Exit { .. }
            | StmtKind::Asm { .. } => {}
        }
    }

    /// Whether `a` is `b`, written the same way. With `args`, `a` is a `requires`, and each of
    /// its state's parameters stands for its argument there; without, both are in one function.
    fn same(&self, a: &Expr, b: &Expr, args: Option<&[Arg]>) -> bool {
        if let (Some(args), ExprKind::Local(l)) = (args, &a.kind) {
            return args
                .iter()
                .find(|arg| arg.param.index() == l.index())
                .is_some_and(|arg| self.same(&arg.value, b, None));
        }
        if a.ty != b.ty {
            return false;
        }
        let same = |x: &Expr, y: &Expr| self.same(x, y, args);
        match (&a.kind, &b.kind) {
            (ExprKind::Num(x), ExprKind::Num(y)) => x == y,
            (ExprKind::Bool(x), ExprKind::Bool(y)) => x == y,
            // Only in one function: a local of the `requires` that isn't a parameter is one a
            // `match` binds, and isn't the guard's.
            (ExprKind::Local(x), ExprKind::Local(y)) => x == y,
            (ExprKind::Variant { of, variant }, ExprKind::Variant { of: of2, variant: v2 }) => of == of2 && variant == v2,
            (ExprKind::Field { base, field }, ExprKind::Field { base: b2, field: f2 }) => field == f2 && same(base, b2),
            (ExprKind::Component { base, component }, ExprKind::Component { base: b2, component: c2 }) => {
                component == c2 && same(base, b2)
            }
            (ExprKind::Some(x), ExprKind::Some(y)) => same(x, y),
            (ExprKind::None, ExprKind::None) => true,
            (ExprKind::Call { callee, args: xs }, ExprKind::Call { callee: c2, args: ys }) => {
                callee == c2
                    && xs.len() == ys.len()
                    && xs
                        .iter()
                        .all(|x| ys.iter().any(|y| y.param == x.param && same(&x.value, &y.value)))
            }
            (ExprKind::Unary { op, operand }, ExprKind::Unary { op: o2, operand: x2 }) => op == o2 && same(operand, x2),
            (
                ExprKind::Binary { op, mode, lhs, rhs },
                ExprKind::Binary {
                    op: o2,
                    mode: m2,
                    lhs: l2,
                    rhs: r2,
                },
            ) => op == o2 && mode == m2 && same(lhs, l2) && same(rhs, r2),
            (ExprKind::Mul { lhs, rhs }, ExprKind::Mul { lhs: l2, rhs: r2 }) => same(lhs, l2) && same(rhs, r2),
            (
                ExprKind::VecProduct { op, lhs, rhs },
                ExprKind::VecProduct {
                    op: o2,
                    lhs: l2,
                    rhs: r2,
                },
            ) => op == o2 && same(lhs, l2) && same(rhs, r2),
            (
                ExprKind::Div { lhs, rhs, guard },
                ExprKind::Div {
                    lhs: l2,
                    rhs: r2,
                    guard: g2,
                },
            ) => guard == g2 && same(lhs, l2) && same(rhs, r2),
            (ExprKind::Convert { operand, kind }, ExprKind::Convert { operand: x2, kind: k2 }) => kind == k2 && same(operand, x2),
            (
                ExprKind::Compare { op, lhs, rhs },
                ExprKind::Compare {
                    op: o2,
                    lhs: l2,
                    rhs: r2,
                },
            ) => op == o2 && same(lhs, l2) && same(rhs, r2),
            (
                ExprKind::Logic { op, lhs, rhs },
                ExprKind::Logic {
                    op: o2,
                    lhs: l2,
                    rhs: r2,
                },
            ) => op == o2 && same(lhs, l2) && same(rhs, r2),
            (
                ExprKind::Clamp { value, lo, hi },
                ExprKind::Clamp {
                    value: v2,
                    lo: lo2,
                    hi: hi2,
                },
            ) => same(value, v2) && same(lo, lo2) && same(hi, hi2),
            // Anything else isn't recognised: `$clock::now()` changes, and the rest is rare.
            _ => false,
        }
    }
}

/// Adds the locals `e` reads to `out`.
fn locals(e: &Expr, out: &mut Vec<LocalId>) {
    match &e.kind {
        ExprKind::Local(l) => out.push(*l),
        ExprKind::Field { base, .. } | ExprKind::Component { base, .. } => locals(base, out),
        ExprKind::Some(x) | ExprKind::Unary { operand: x, .. } | ExprKind::Convert { operand: x, .. } => locals(x, out),
        ExprKind::Call { args, .. } => args.iter().for_each(|a| locals(&a.value, out)),
        ExprKind::Binary { lhs, rhs, .. }
        | ExprKind::Mul { lhs, rhs }
        | ExprKind::VecProduct { lhs, rhs, .. }
        | ExprKind::Div { lhs, rhs, .. }
        | ExprKind::Compare { lhs, rhs, .. }
        | ExprKind::Logic { lhs, rhs, .. } => {
            locals(lhs, out);
            locals(rhs, out);
        }
        ExprKind::Clamp { value, lo, hi } => {
            locals(value, out);
            locals(lo, out);
            locals(hi, out);
        }
        // What `same` doesn't recognise never proves a `goto`, so what it reads doesn't matter.
        _ => {}
    }
}

/// Whether anything in `block` may assign one of `locals`.
fn writes_any(block: &Block, locals: &[LocalId]) -> bool {
    block.stmts.iter().any(|stmt| match &stmt.kind {
        StmtKind::Assign { target, .. } => {
            let mut root = target;
            while let ExprKind::Field { base, .. } | ExprKind::Component { base, .. } = &root.kind {
                root = base;
            }
            matches!(root.kind, ExprKind::Local(l) if locals.contains(&l))
        }
        StmtKind::Asm { op, operand, .. } => {
            matches!(operand, hir::AsmOperand::Local(l) if op.writes_operand() && locals.contains(l))
        }
        StmtKind::If { then, else_, .. } => writes_any(then, locals) || else_.as_ref().is_some_and(|e| writes_any(e, locals)),
        StmtKind::For { body, .. } => writes_any(body, locals),
        StmtKind::While { body, else_, .. } => writes_any(body, locals) || else_.as_ref().is_some_and(|e| writes_any(e, locals)),
        StmtKind::Match { arms, .. } => arms.iter().any(|arm| writes_any(&arm.body, locals)),
        StmtKind::Goto { else_, .. } => else_.as_ref().is_some_and(|e| writes_any(e, locals)),
        StmtKind::Let { .. }
        | StmtKind::Expr(_)
        | StmtKind::Return(_)
        | StmtKind::Done
        | StmtKind::GotoRuntime { .. }
        | StmtKind::GotoTest(_)
        | StmtKind::Exit { .. } => false,
    })
}
