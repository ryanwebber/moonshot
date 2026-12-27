//! HIR → MIR: flattens expressions into slots and statements, in evaluation order.

use syntax::{
    Span,
    index::{Idx, IndexVec},
};

use crate::{
    hir::{self, ExprKind, FnId, FnKind, Hir, LocalId, StmtKind},
    mir::{self, Block, BlockId, Body, BodyId, Mir, Operand, Rvalue, SlotDecl, SlotId, SlotKind, Stmt, Terminator},
    symbol::Interner,
    types::TyId,
};

pub fn build(hir: &Hir, interner: &Interner) -> Mir {
    // One body per function, in the same order.
    let body_of: IndexVec<FnId, BodyId> = hir.fns.ids().map(|f| BodyId::new(f.index())).collect();
    let bodies = hir.fns.ids().map(|id| build_body(hir, &body_of, id, interner)).collect();
    let main = body_of[hir.main];
    Mir { bodies, body_of, main }
}

struct Builder<'a> {
    hir: &'a Hir,
    body_of: &'a IndexVec<FnId, BodyId>,
    f: &'a hir::Function,
    slots: IndexVec<SlotId, SlotDecl>,
    /// The slot of each HIR local, once its `let` has been reached.
    locals: Vec<Option<SlotId>>,
    blocks: IndexVec<BlockId, Block>,
    current: BlockId,
}

fn build_body(hir: &Hir, body_of: &IndexVec<FnId, BodyId>, id: FnId, interner: &Interner) -> Body {
    let f = &hir.fns[id];
    let mut b = Builder {
        hir,
        body_of,
        f,
        slots: IndexVec::new(),
        locals: vec![None; f.locals.len()],
        blocks: IndexVec::new(),
        current: BlockId::new(0),
    };
    b.current = b.blocks.push(Block::new());

    let params: Vec<SlotId> = f
        .params
        .iter()
        .map(|&p| {
            let local = &f.locals[p];
            let slot = b.slots.push(SlotDecl {
                ty: local.ty,
                kind: SlotKind::Param(local.name),
                span: local.span,
            });
            b.locals[p.index()] = Some(slot);
            slot
        })
        .collect();

    for stmt in &f.body {
        b.stmt(stmt);
    }
    // Falling off the end returns. A body that returns a value always has a `return`, so its
    // last block is the dead one after it.
    if f.ret == TyId::UNIT {
        b.blocks[b.current].term = b.end(None, f.end);
    }

    Body {
        kind: f.kind,
        func: id,
        name: hir.qualified_name(id, interner),
        ret: f.ret,
        params,
        slots: b.slots,
        blocks: b.blocks,
        span: f.span,
    }
}

impl Builder<'_> {
    /// How the body ends: a sub returns, and a state is done. Its job ends.
    fn end(&self, value: Option<Operand>, span: Span) -> Terminator {
        match self.f.kind {
            FnKind::Sub => Terminator::Return { value, span },
            FnKind::State => Terminator::Done { span },
        }
    }

    fn push(&mut self, stmt: Stmt) {
        self.blocks[self.current].stmts.push(stmt);
    }

    fn temp(&mut self, e: &hir::Expr) -> SlotId {
        self.slots.push(SlotDecl {
            ty: e.ty,
            kind: SlotKind::Temp,
            span: e.span,
        })
    }

    fn local(&self, l: LocalId) -> SlotId {
        self.locals[l.index()].expect("a local is used after its `let`")
    }

    fn stmt(&mut self, stmt: &hir::Stmt) {
        let span = stmt.span;
        match &stmt.kind {
            StmtKind::Let { local, init } => {
                let value = self.value(init);
                let decl = &self.f.locals[*local];
                let slot = self.slots.push(SlotDecl {
                    ty: decl.ty,
                    kind: SlotKind::Local(decl.name),
                    span: decl.span,
                });
                self.locals[local.index()] = Some(slot);
                self.push(Stmt::Assign {
                    dst: slot,
                    rv: Rvalue::Use(value),
                    span,
                });
            }
            StmtKind::Expr(e) => {
                self.expr(e);
            }
            StmtKind::Return(value) => {
                let value = value.as_ref().map(|v| self.value(v));
                self.blocks[self.current].term = self.end(value, span);
                // Whatever follows a `return` is dead, but still compiled and checked.
                self.current = self.blocks.push(Block::new());
            }
            StmtKind::Asm { op, operand } => {
                let operand = match operand {
                    hir::AsmOperand::None => mir::AsmOperand::None,
                    hir::AsmOperand::Label(label) => mir::AsmOperand::Label(label.clone()),
                    hir::AsmOperand::Local(l) => mir::AsmOperand::Slot(self.local(*l)),
                };
                self.push(Stmt::Asm { op: *op, operand, span });
            }
        }
    }

    fn value(&mut self, e: &hir::Expr) -> Operand {
        self.expr(e).expect("HIR checked that this expression has a value")
    }

    /// Lowers `e`, returning where its value is, or `None` for a call that returns nothing.
    fn expr(&mut self, e: &hir::Expr) -> Option<Operand> {
        Some(match &e.kind {
            ExprKind::Int(n) => Operand::Const(*n),
            ExprKind::Local(l) => Operand::Slot(self.local(*l)),
            ExprKind::Binary { op, lhs, rhs } => {
                let l = self.value(lhs);
                let r = self.value(rhs);
                let dst = self.temp(e);
                self.push(Stmt::Assign {
                    dst,
                    rv: Rvalue::Binary {
                        op: *op,
                        mode: mir::ArithMode::Wrap,
                        l,
                        r,
                    },
                    span: e.span,
                });
                Operand::Slot(dst)
            }
            ExprKind::Call { callee, args } => {
                // Every argument is evaluated, in the order written, before any parameter is
                // written: an argument may call the same sub and overwrite its parameters.
                let mut values: Vec<Option<Operand>> = vec![None; self.hir.fns[*callee].params.len()];
                for arg in args {
                    values[arg.param] = Some(self.value(&arg.value));
                }
                let args = values
                    .into_iter()
                    .map(|v| v.expect("HIR checked every parameter is given"))
                    .collect();
                let dst = (e.ty != TyId::UNIT).then(|| self.temp(e));
                self.push(Stmt::Call {
                    dst,
                    callee: self.body_of[*callee],
                    args,
                    span: e.span,
                });
                return dst.map(Operand::Slot);
            }
            ExprKind::Error => unreachable!("HIR with errors doesn't reach MIR"),
        })
    }
}
