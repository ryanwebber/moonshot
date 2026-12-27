//! MIR → LIR: picks the instructions for each statement.
//!
//! The calling convention, for now: each body has a static frame (its workspace). The caller
//! writes the arguments into the callee's parameter slots and does `TC`, which leaves the return
//! address in Q. The callee saves Q in its frame, and to return, puts the result in its return
//! value slot, restores Q and does `RETURN`. The caller copies the result out before anything
//! else can call the callee again.

use agc::Op;
use syntax::{Span, index::IndexVec};

use crate::{
    hir::{BinOp, FnId, FnKind},
    lir::{ConstId, FrameSlot, Item, Label, Lir, LirBody, Operand, SlotRef},
    mir::{self, AsmOperand, Body, Mir, Rvalue, SlotId, Stmt, Terminator},
};

pub fn lower(mir: &Mir) -> Lir {
    let mut consts = IndexVec::new();
    let bodies = mir
        .bodies
        .iter_enumerated()
        .map(|(id, body)| lower_body(mir, id, body, &mut consts))
        .collect();

    let start = vec![
        Item::Label(Label::Start("SYSMAIN")),
        insn(Op::Tc, Operand::Label(Label::Entry(mir.main)), None),
        Item::Label(Label::Start("SYSEXIT")),
        insn(Op::Tc, Operand::Extern("EXIT".to_string()), None),
    ];
    Lir { bodies, start, consts }
}

fn insn(op: Op, operand: Operand, span: Option<Span>) -> Item {
    Item::Insn { op, operand, span }
}

struct Lowerer<'a> {
    mir: &'a Mir,
    id: FnId,
    items: Vec<Item>,
    consts: &'a mut IndexVec<ConstId, i16>,
}

fn lower_body(mir: &Mir, id: FnId, body: &Body, consts: &mut IndexVec<ConstId, i16>) -> LirBody {
    let mut l = Lowerer {
        mir,
        id,
        items: vec![Item::Label(Label::Entry(id))],
        consts,
    };
    // A sub's prologue keeps its return address. A state is never called, so has none.
    if body.kind == FnKind::Sub {
        l.emit(Op::Qxch, l.frame(FrameSlot::ReturnAddress), body.span);
    }

    for block in body.blocks.iter() {
        for stmt in &block.stmts {
            l.stmt(stmt);
        }
        match &block.term {
            Terminator::Return { value, span } => {
                if let Some(value) = value {
                    l.load(value, *span);
                    l.emit(Op::Xch, l.frame(FrameSlot::ReturnValue), *span);
                }
                l.emit(Op::Qxch, l.frame(FrameSlot::ReturnAddress), *span);
                l.emit(Op::Return, Operand::None, *span);
            }
            Terminator::Done { span } => {
                l.emit(Op::Tc, Operand::Label(Label::Start("SYSEXIT")), *span);
            }
            // Nothing reaches it, so there's nothing to emit.
            Terminator::Unreachable => {}
        }
    }

    LirBody {
        kind: body.kind,
        name: body.name.clone(),
        slots: body.slots.len(),
        items: l.items,
        span: body.span,
    }
}

impl Lowerer<'_> {
    fn emit(&mut self, op: Op, operand: Operand, span: Span) {
        self.items.push(insn(op, operand, Some(span)));
    }

    fn frame(&self, slot: FrameSlot) -> Operand {
        Operand::Slot(SlotRef { body: self.id, slot })
    }

    fn slot(&self, slot: SlotId) -> Operand {
        self.frame(FrameSlot::Mir(slot))
    }

    /// Loads an operand into A: `CAF` from the constant pool, or `CAE` from erasable.
    fn load(&mut self, op: &mir::Operand, span: Span) {
        match op {
            mir::Operand::Const(value) => {
                let found = self.consts.iter_enumerated().find(|(_, v)| *v == value).map(|(k, _)| k);
                let k = match found {
                    Some(k) => k,
                    None => self.consts.push(*value),
                };
                self.emit(Op::Caf, Operand::Const(k), span);
            }
            mir::Operand::Slot(s) => self.emit(Op::Cae, self.slot(*s), span),
        }
    }

    fn stmt(&mut self, stmt: &Stmt) {
        match stmt {
            Stmt::Assign { dst, rv, span } => match rv {
                Rvalue::Use(value) => {
                    self.load(value, *span);
                    self.emit(Op::Xch, self.slot(*dst), *span);
                }
                Rvalue::Binary {
                    op: BinOp::Add,
                    mode: mir::ArithMode::Wrap,
                    l,
                    r,
                } => {
                    // ADS adds A into memory, so get one operand into `dst` and add the other.
                    let dst_op = mir::Operand::Slot(*dst);
                    let other = if *l == dst_op {
                        r
                    } else if *r == dst_op {
                        l
                    } else {
                        self.load(r, *span);
                        self.emit(Op::Xch, self.slot(*dst), *span);
                        l
                    };
                    self.load(other, *span);
                    self.emit(Op::Ads, self.slot(*dst), *span);
                }
            },
            Stmt::Call { dst, callee, args, span } => {
                for (i, arg) in args.iter().enumerate() {
                    self.load(arg, *span);
                    let param = Operand::Slot(SlotRef {
                        body: *callee,
                        slot: FrameSlot::Mir(self.mir.bodies[*callee].params[i]),
                    });
                    self.emit(Op::Xch, param, *span);
                }
                self.emit(Op::Tc, Operand::Label(Label::Entry(*callee)), *span);
                if let Some(dst) = dst {
                    // The callee's return value slot is overwritten by its next call.
                    let rv = Operand::Slot(SlotRef {
                        body: *callee,
                        slot: FrameSlot::ReturnValue,
                    });
                    self.emit(Op::Cae, rv, *span);
                    self.emit(Op::Xch, self.slot(*dst), *span);
                }
            }
            Stmt::Asm { op, operand, span } => {
                let operand = match operand {
                    AsmOperand::None => Operand::None,
                    AsmOperand::Label(label) => Operand::Extern(label.clone()),
                    AsmOperand::Slot(s) => self.slot(*s),
                };
                self.emit(*op, operand, *span);
            }
        }
    }
}
