//! HIR → MIR: flattens expressions into slots and statements, in evaluation order, and control
//! flow into blocks. It also reports the paths that run off the end of a body without a
//! `return` value or a `done` (E0207, E0503).

use agc::arith::{self, Fixed};
use syntax::{
    Code, Diagnostic, Diagnostics, Span,
    index::{Idx, IndexVec},
};

use crate::{
    alarm::Check,
    hir::{
        self, ArithMode, ArithOp, CmpOp, Conversion, ExprKind, FnId, FnKind, Guard, Hir, LocalId, LocalKind, LogicOp, StmtKind,
        UnOp,
    },
    mir::{self, Block, BlockId, Body, BodyId, Cond, Const, Mir, Operand, Rvalue, SlotDecl, SlotId, SlotKind, Stmt, Terminator},
    symbol::Interner,
    types::{TyId, Types},
};

#[must_use]
pub fn build(hir: &Hir, types: &Types, interner: &mut Interner, diagnostics: &mut Diagnostics) -> Mir {
    // One body per function, in the same order.
    let body_of: IndexVec<FnId, BodyId> = hir.fns.ids().map(|f| BodyId::new(f.index())).collect();
    let bodies = hir
        .fns
        .ids()
        .map(|id| build_body(hir, types, &body_of, id, interner, diagnostics))
        .collect();
    let main = body_of[hir.main];
    Mir { bodies, body_of, main }
}

struct Builder<'a> {
    hir: &'a Hir,
    types: &'a Types,
    body_of: &'a IndexVec<FnId, BodyId>,
    f: &'a hir::Function,
    slots: IndexVec<SlotId, SlotDecl>,
    /// The slot of each HIR local, once its `let` has been reached.
    locals: Vec<Option<SlotId>>,
    blocks: IndexVec<BlockId, Block>,
    current: BlockId,
}

fn build_body(
    hir: &Hir,
    types: &Types,
    body_of: &IndexVec<FnId, BodyId>,
    id: FnId,
    interner: &mut Interner,
    diagnostics: &mut Diagnostics,
) -> Body {
    let f = &hir.fns[id];
    let mut b = Builder {
        hir,
        types,
        body_of,
        f,
        slots: IndexVec::new(),
        locals: vec![None; f.locals.len()],
        blocks: IndexVec::new(),
        current: BlockId::new(0),
    };
    b.current = b.blocks.push(Block::new(f.body.end));

    for p in f.params() {
        let local = &f.locals[p];
        let slot = b.slots.push(SlotDecl {
            ty: local.ty,
            kind: SlotKind::Param(local.name),
            span: local.span,
        });
        b.locals[p.index()] = Some(slot);
    }

    b.block(&f.body);
    // Falling off the end of a sub that returns nothing returns. Anywhere else, it's an error
    // if a path gets there; the block is left `Unreachable` for the check below.
    let end = f.body.end;
    if f.kind == FnKind::Sub && f.ret == TyId::UNIT {
        b.terminate(Terminator::Return { value: None, span: end });
    }
    let fall_off = b.current;

    let body = Body {
        kind: f.kind.into(),
        origin: Some(id),
        name: interner.intern(&hir.qualified_name(id, interner)),
        ret: f.ret,
        param_count: f.param_count,
        slots: b.slots,
        blocks: b.blocks,
        span: f.span,
    };
    if matches!(body.blocks[fall_off].term, Terminator::Unreachable { .. }) && body.reachable()[fall_off] {
        diagnostics.emit(falls_off(f, interner, end));
    }
    body
}

/// A path reaches the end of a sub that returns a value, or of a state.
fn falls_off(f: &hir::Function, interner: &Interner, end: Span) -> Diagnostic {
    let name = interner.get(f.name);
    match f.kind {
        FnKind::Sub => Diagnostic::error(
            Code::MissingReturn,
            format!("`{name}` can reach its end without returning a value"),
            end,
            "a path gets here",
        )
        .with_secondary(f.span, "declared to return a value")
        .with_help("end every path with `return <value>;`"),
        FnKind::State => Diagnostic::error(
            Code::MissingDone,
            format!("state `{name}` can reach its end without being `done`"),
            end,
            "a path gets here",
        )
        .with_help("end every path with `done;`"),
    }
}

impl Builder<'_> {
    fn push(&mut self, stmt: Stmt) {
        self.blocks[self.current].stmts.push(stmt);
    }

    fn new_block(&mut self, span: Span) -> BlockId {
        self.blocks.push(Block::new(span))
    }

    /// Ends the current block with `term`.
    fn terminate(&mut self, term: Terminator) {
        self.blocks[self.current].term = term;
    }

    fn goto(&mut self, target: BlockId, span: Span) {
        self.terminate(Terminator::Goto { target, span });
    }

    /// Ends the current block with `term`, after which nothing is reachable. Whatever follows
    /// is dead, but still compiled and checked, in a new block.
    fn end_path(&mut self, term: Terminator) {
        let span = term.span();
        self.terminate(term);
        self.current = self.new_block(span);
    }

    fn temp(&mut self, ty: TyId, span: Span) -> SlotId {
        self.slots.push(SlotDecl {
            ty,
            kind: SlotKind::Temp,
            span,
        })
    }

    fn local(&self, l: LocalId) -> SlotId {
        self.locals[l.index()].expect("a local is used after its `let`")
    }

    /// Gives `l` its slot.
    fn declare(&mut self, l: LocalId) -> SlotId {
        let decl = &self.f.locals[l];
        let slot = self.slots.push(SlotDecl {
            ty: decl.ty,
            kind: match decl.kind {
                LocalKind::Var => SlotKind::Var(decl.name),
                LocalKind::Let | LocalKind::For | LocalKind::Param => SlotKind::Local(decl.name),
            },
            span: decl.span,
        });
        self.locals[l.index()] = Some(slot);
        slot
    }

    fn block(&mut self, block: &hir::Block) {
        for stmt in &block.stmts {
            self.stmt(stmt);
        }
    }

    fn stmt(&mut self, stmt: &hir::Stmt) {
        let span = stmt.span;
        match &stmt.kind {
            StmtKind::Let { local, init } => {
                // The initialiser is evaluated before the local exists: `let x = x` can't
                // resolve, so it never reads its own slot.
                let slot = self.declare(*local);
                self.assign(slot, init);
            }
            StmtKind::Assign { local, value } => {
                let slot = self.local(*local);
                self.assign(slot, value);
            }
            StmtKind::Expr(e) => {
                self.expr(e);
            }
            StmtKind::If { cond, then, else_ } => {
                let then_bb = self.new_block(then.end);
                let join = self.new_block(span);
                let else_bb = match else_ {
                    Some(e) => self.new_block(e.end),
                    None => join,
                };
                self.cond(cond, then_bb, else_bb);
                self.current = then_bb;
                self.block(then);
                self.goto(join, then.end);
                if let Some(e) = else_ {
                    self.current = else_bb;
                    self.block(e);
                    self.goto(join, e.end);
                }
                self.current = join;
            }
            StmtKind::For { local, lo, hi, body } => {
                // i = lo; loop: body; if i == hi exit, else i += 1 and loop again. Both ends
                // are included and lo <= hi, so the body runs at least once and `i + 1` is
                // never past `hi`.
                let i = self.declare(*local);
                self.push(Stmt::Assign {
                    dst: i,
                    rv: Rvalue::Use(int(*lo)),
                    span,
                });
                let body_bb = self.new_block(body.end);
                let latch = self.new_block(body.end);
                let step = self.new_block(body.end);
                let exit = self.new_block(span);
                self.goto(body_bb, span);
                self.current = body_bb;
                self.block(body);
                self.goto(latch, body.end);
                self.current = latch;
                self.terminate(Terminator::Branch {
                    cond: Cond::Compare {
                        op: CmpOp::Eq,
                        l: Operand::Slot(i),
                        r: int(*hi),
                    },
                    then: exit,
                    else_: step,
                    span: body.end,
                });
                self.current = step;
                self.push(Stmt::Assign {
                    dst: i,
                    rv: Rvalue::Binary {
                        op: ArithOp::Add,
                        mode: ArithMode::Wrap,
                        l: Operand::Slot(i),
                        r: int(1),
                    },
                    span: body.end,
                });
                self.goto(body_bb, body.end);
                self.current = exit;
            }
            StmtKind::While {
                cond,
                bound,
                body,
                else_,
            } => {
                // left = bound; header: if !cond exit; if left == 0 ran out; left -= 1; body;
                // back to header. The body runs at most `bound` times.
                let left = self.temp(TyId::INT, span);
                let bound = i16::try_from(*bound).expect("a bound fits in a word");
                self.push(Stmt::Assign {
                    dst: left,
                    rv: Rvalue::Use(int(bound)),
                    span,
                });
                let header = self.new_block(span);
                let check = self.new_block(span);
                let step = self.new_block(body.end);
                let ran_out = self.new_block(span);
                let exit = self.new_block(span);
                self.goto(header, span);
                self.current = header;
                self.cond(cond, check, exit);
                self.current = check;
                self.terminate(Terminator::Branch {
                    cond: Cond::Compare {
                        op: CmpOp::Eq,
                        l: Operand::Slot(left),
                        r: int(0),
                    },
                    then: ran_out,
                    else_: step,
                    span,
                });
                self.current = step;
                self.push(Stmt::Assign {
                    dst: left,
                    rv: Rvalue::Binary {
                        op: ArithOp::Sub,
                        mode: ArithMode::Wrap,
                        l: Operand::Slot(left),
                        r: int(1),
                    },
                    span,
                });
                self.block(body);
                self.goto(header, body.end);
                // Running out without an `else` is a failed check. Under the continue policy
                // the loop is left, as with an `else`.
                self.current = ran_out;
                match else_ {
                    Some(e) => {
                        self.block(e);
                        self.goto(exit, e.end);
                    }
                    None => {
                        self.push(Stmt::Fail {
                            check: Check::LoopBound,
                            span,
                        });
                        self.goto(exit, span);
                    }
                }
                self.current = exit;
            }
            StmtKind::Return(value) => {
                let value = value.as_ref().map(|v| self.value(v));
                self.end_path(Terminator::Return { value, span });
            }
            StmtKind::Done => self.end_path(Terminator::Done { span }),
            StmtKind::Asm { op, operand } => {
                let operand = match operand {
                    hir::AsmOperand::None => mir::AsmOperand::None,
                    hir::AsmOperand::Runtime(symbol) => mir::AsmOperand::Runtime(*symbol),
                    hir::AsmOperand::Local(l) => mir::AsmOperand::Slot(self.local(*l)),
                };
                self.push(Stmt::Asm { op: *op, operand, span });
            }
        }
    }

    /// Branches to `then` if `e`, a `bool`, holds, and to `else_` if not. `and` and `or` only
    /// evaluate their right side when it decides.
    fn cond(&mut self, e: &hir::Expr, then: BlockId, else_: BlockId) {
        let span = e.span;
        match &e.kind {
            ExprKind::Bool(b) => self.goto(if *b { then } else { else_ }, span),
            ExprKind::Unary { op: UnOp::Not, operand } => self.cond(operand, else_, then),
            ExprKind::Logic { op, lhs, rhs } => {
                let rhs_bb = self.new_block(rhs.span);
                match op {
                    LogicOp::And => self.cond(lhs, rhs_bb, else_),
                    LogicOp::Or => self.cond(lhs, then, rhs_bb),
                }
                self.current = rhs_bb;
                self.cond(rhs, then, else_);
            }
            ExprKind::Compare { op, lhs, rhs } => {
                let l = self.value(lhs);
                let r = self.value(rhs);
                self.compare(*op, l, r, then, else_, span);
            }
            _ => {
                let v = self.value(e);
                self.terminate(Terminator::Branch {
                    cond: Cond::Test(v),
                    then,
                    else_,
                    span,
                });
            }
        }
    }

    /// Branches to `then` if `l op r` holds, and to `else_` if not; straight there when both are
    /// constants.
    fn compare(&mut self, op: CmpOp, l: Operand, r: Operand, then: BlockId, else_: BlockId, span: Span) {
        match (l, r) {
            (Operand::Const(l), Operand::Const(r)) => {
                let order = match (l, r) {
                    (Const::Num(l), Const::Num(r)) => Fixed::compare(l, r),
                    (l, r) => (l == Const::Bool(true)).cmp(&(r == Const::Bool(true))),
                };
                self.goto(if op.holds(order) { then } else { else_ }, span);
            }
            (l, r) => self.terminate(Terminator::Branch {
                cond: Cond::Compare { op, l, r },
                then,
                else_,
                span,
            }),
        }
    }

    /// `dst = clamp(value, lo, hi)`. The ends are evaluated before anything is written.
    fn clamp(&mut self, dst: SlotId, ty: TyId, value: &hir::Expr, lo: &hir::Expr, hi: &hir::Expr, span: Span) {
        let value = self.value(value);
        let lo = self.value(lo);
        let hi = self.value(hi);
        self.bound(dst, ty, value, Some(lo), Some(hi), None, span);
    }

    /// `dst = value as ty` into a ranged type of the same representation: `value`, moved into
    /// the range if it's outside it, which is a failed `Narrowing` check unless it saturates.
    /// Only the ends `value`'s type can be past are tested.
    fn range_check(&mut self, dst: SlotId, ty: TyId, value: &hir::Expr, guard: Guard, span: Span) {
        let from = self.types.get(value.ty).number().expect("HIR checked this converts a number");
        let into = self.types.get(ty).number().expect("HIR checked this converts to a number");
        let value = self.value(value);
        let ((from_lo, from_hi), (lo, hi)) = (from.bounds(), into.bounds());
        let lo = Fixed::compare(from_lo, lo).is_lt().then_some(Operand::Const(Const::Num(lo)));
        let hi = Fixed::compare(from_hi, hi).is_gt().then_some(Operand::Const(Const::Num(hi)));
        let fail = (guard == Guard::Checked).then_some(Check::Narrowing);
        self.bound(dst, ty, value, lo, hi, fail, span);
    }

    /// `dst = value`, raised to `lo` if it's below it, then lowered to `hi` if it's above it, so
    /// when `lo > hi` the result is `hi`. Each end is tested only if there is one, and moving the
    /// value to it is the failed check `fail`, if there is one. The result goes through a
    /// temporary when `hi` reads `dst`, which is written before `hi` is compared, and when `dst`
    /// is a `var`, whose every write is its final value.
    #[expect(clippy::too_many_arguments, reason = "each end is optional, so they don't group")]
    fn bound(
        &mut self,
        dst: SlotId,
        ty: TyId,
        value: Operand,
        lo: Option<Operand>,
        hi: Option<Operand>,
        fail: Option<Check>,
        span: Span,
    ) {
        let is_var = matches!(self.slots[dst].kind, SlotKind::Var(_));
        let result = if hi == Some(Operand::Slot(dst)) || is_var {
            self.temp(ty, span)
        } else {
            dst
        };
        let failed = |cx: &mut Self| {
            if let Some(check) = fail {
                cx.push(Stmt::Fail { check, span });
            }
        };
        match lo {
            Some(lo) => {
                let raise = self.new_block(span);
                let keep = self.new_block(span);
                let upper = self.new_block(span);
                self.compare(CmpOp::Lt, value, lo, raise, keep, span);
                for (block, from) in [(raise, lo), (keep, value)] {
                    self.current = block;
                    self.push(Stmt::Assign {
                        dst: result,
                        rv: Rvalue::Use(from),
                        span,
                    });
                    if block == raise {
                        failed(self);
                    }
                    self.goto(upper, span);
                }
                self.current = upper;
            }
            None => self.push(Stmt::Assign {
                dst: result,
                rv: Rvalue::Use(value),
                span,
            }),
        }
        if let Some(hi) = hi {
            let lower = self.new_block(span);
            let join = self.new_block(span);
            self.compare(CmpOp::Gt, Operand::Slot(result), hi, lower, join, span);
            self.current = lower;
            self.push(Stmt::Assign {
                dst: result,
                rv: Rvalue::Use(hi),
                span,
            });
            failed(self);
            self.goto(join, span);
            self.current = join;
        }
        if result != dst {
            self.push(Stmt::Assign {
                dst,
                rv: Rvalue::Use(Operand::Slot(result)),
                span,
            });
        }
    }

    fn value(&mut self, e: &hir::Expr) -> Operand {
        self.expr(e).expect("HIR checked that this expression has a value")
    }

    /// Lowers `e`, returning where its value is, or `None` for a call that returns nothing.
    fn expr(&mut self, e: &hir::Expr) -> Option<Operand> {
        match &e.kind {
            ExprKind::Num(n) => Some(Operand::Const(Const::Num(*n))),
            ExprKind::Bool(b) => Some(Operand::Const(Const::Bool(*b))),
            // A change of unit alone is the value itself: the MIR doesn't see units.
            ExprKind::Convert {
                operand,
                kind: Conversion::Widen,
            } if self.types.get(operand.ty).num() == self.types.get(e.ty).num() => Some(self.value(operand)),
            ExprKind::SetRaw { slot, value } => {
                let value = self.value(value);
                self.push(Stmt::SetRaw {
                    slot: *slot,
                    value,
                    span: e.span,
                });
                None
            }
            ExprKind::Alarm(code) => {
                self.push(Stmt::Alarm {
                    code: *code,
                    span: e.span,
                });
                None
            }
            ExprKind::Check { cond, code } => {
                // A failed check under the continue policy goes on after it, as one that held.
                let fail = self.new_block(e.span);
                let ok = self.new_block(e.span);
                self.cond(cond, ok, fail);
                self.current = fail;
                self.push(Stmt::Fail {
                    check: Check::User(*code),
                    span: e.span,
                });
                self.goto(ok, e.span);
                self.current = ok;
                None
            }
            ExprKind::Local(l) => Some(Operand::Slot(self.local(*l))),
            ExprKind::Call { .. } if e.ty == TyId::UNIT => {
                self.call(None, e);
                None
            }
            _ => {
                let dst = self.temp(e.ty, e.span);
                self.assign(dst, e);
                Some(Operand::Slot(dst))
            }
        }
    }

    /// Evaluates `e` into `dst`. `dst` is written last, so `e` may read it.
    fn assign(&mut self, dst: SlotId, e: &hir::Expr) {
        let span = e.span;
        let rv = match &e.kind {
            ExprKind::Num(_) | ExprKind::Bool(_) | ExprKind::Local(_) => Rvalue::Use(self.value(e)),
            ExprKind::Unary { op: UnOp::Neg, operand } => Rvalue::Neg(self.value(operand)),
            ExprKind::Unary { op: UnOp::Abs, operand } => Rvalue::Abs(self.value(operand)),
            ExprKind::Mul { lhs, rhs } => {
                let l = self.value(lhs);
                let r = self.value(rhs);
                Rvalue::Mul { l, r }
            }
            ExprKind::Div { lhs, rhs, guard } => {
                let l = self.value(lhs);
                let r = self.value(rhs);
                Rvalue::Div { l, r, guard: *guard }
            }
            // Into a range of the same representation: a compare and pick, which the range
            // analysis sees through, not a conversion.
            ExprKind::Convert {
                operand,
                kind: Conversion::Narrow(guard),
            } if self.types.get(operand.ty).num() == self.types.get(e.ty).num() => {
                return self.range_check(dst, e.ty, operand, *guard, span);
            }
            ExprKind::Convert { operand, kind } => match self.value(operand) {
                // A widened constant is a constant: no bits are lost when the type holds it.
                Operand::Const(Const::Num(n)) if self.types.get(e.ty).num().is_some_and(|t| t.holds(n.ty())) => {
                    let ty = self.types.get(e.ty).num().expect("checked above");
                    Rvalue::Use(Operand::Const(Const::Num(n.widen(ty))))
                }
                value => Rvalue::Convert {
                    value,
                    guard: match kind {
                        Conversion::Widen => None,
                        Conversion::Narrow(guard) => Some(*guard),
                    },
                },
            },
            ExprKind::Binary { op, mode, lhs, rhs } => {
                let l = self.value(lhs);
                let r = self.value(rhs);
                Rvalue::Binary {
                    op: *op,
                    mode: *mode,
                    l,
                    r,
                }
            }
            ExprKind::Call { .. } => return self.call(Some(dst), e),
            ExprKind::Clamp { value, lo, hi } => return self.clamp(dst, e.ty, value, lo, hi, span),
            ExprKind::Unary { op: UnOp::Not, .. } | ExprKind::Compare { .. } | ExprKind::Logic { .. } => {
                // A `bool` value: branch, and write +1 or +0 on each side.
                let yes = self.new_block(span);
                let no = self.new_block(span);
                let join = self.new_block(span);
                self.cond(e, yes, no);
                for (block, value) in [(yes, true), (no, false)] {
                    self.current = block;
                    self.push(Stmt::Assign {
                        dst,
                        rv: Rvalue::Use(Operand::Const(Const::Bool(value))),
                        span,
                    });
                    self.goto(join, span);
                }
                self.current = join;
                return;
            }
            ExprKind::SetRaw { .. } | ExprKind::Alarm(_) | ExprKind::Check { .. } => unreachable!("this has no value"),
            ExprKind::Literal(_) | ExprKind::As { .. } => unreachable!("typeck replaces these"),
            ExprKind::Error(_) => unreachable!("HIR with errors doesn't reach MIR"),
        };
        self.push(Stmt::Assign { dst, rv, span });
    }

    fn call(&mut self, dst: Option<SlotId>, e: &hir::Expr) {
        let ExprKind::Call { callee, args } = &e.kind else {
            unreachable!("only called for calls");
        };
        // Every argument is evaluated, in the order written, before any parameter is
        // written: an argument may call the same sub and overwrite its parameters.
        let mut values: Vec<Option<Operand>> = vec![None; self.hir.fns[*callee].params().len()];
        for arg in args {
            values[arg.param.index()] = Some(self.value(&arg.value));
        }
        let args = values
            .into_iter()
            .map(|v| v.expect("HIR checked every parameter is given"))
            .collect();
        self.push(Stmt::Call {
            dst,
            callee: self.body_of[*callee],
            args,
            span: e.span,
        });
    }
}

/// The `int` constant `n`.
fn int(n: i16) -> Operand {
    let n = Fixed::from_units(arith::Ty::INT, i32::from(n)).expect("an `i16` in a loop is a word");
    Operand::Const(Const::Num(n))
}
