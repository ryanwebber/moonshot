//! MIR → LIR: picks the instructions for each statement and terminator.
//!
//! The calling convention, for now: each body has a static frame (its workspace). The caller
//! writes the arguments into the callee's parameter slots and does `TC`, which leaves the return
//! address in Q. The callee saves Q in its frame, and to return, puts the result in its return
//! value slot, restores Q and does `RETURN`. The caller copies the result out before anything
//! else can call the callee again.
//!
//! Blocks are laid out in MIR order, skipping those no path reaches. A jump to the block that
//! comes next is left out, and so is a label nothing jumps to.

use std::collections::HashSet;

use agc::{Op, Word};
use syntax::{
    Span,
    index::{Idx, IndexVec},
};

use crate::{
    hir::{ArithOp, CmpOp},
    lir::{
        CallHeader, ConstId, Frame, FrameSlot, FrameSlotInfo, InstanceId, Item, Label, Lir, LirBody, Operand, SlotRef, SlotUse,
        StartLabel,
    },
    mir::{self, AsmOperand, BlockId, Body, BodyId, BodyKind, Cond, Mir, Rvalue, SlotId, SlotKind, Stmt, Terminator},
    types::{TyId, Types},
};

#[must_use]
pub fn lower(mir: &Mir, types: &Types) -> Lir {
    let mut consts = IndexVec::new();
    // One instance per body, until phase 4 gives subs one per context.
    let instance_of: IndexVec<BodyId, InstanceId> = mir.bodies.ids().map(|b| InstanceId::new(b.index())).collect();
    let instances = mir
        .bodies
        .iter_enumerated()
        .map(|(id, body)| LirBody {
            body: id,
            kind: body.kind,
            name: body.name,
            frame: frame(body, types),
            items: lower_body(mir, &instance_of, id, body, &mut consts),
            span: body.span,
        })
        .collect();

    let start = vec![
        Item::Label(Label::Start(StartLabel::Main)),
        insn(Op::Tc, Operand::Label(Label::Entry(instance_of[mir.main])), None),
        Item::Label(Label::Start(StartLabel::Exit)),
        insn(Op::Tc, Operand::Runtime(agc::runtime::Symbol::Exit), None),
    ];
    Lir {
        main: instance_of[mir.main],
        instances,
        start,
        consts,
    }
}

fn insn(op: Op, operand: Operand, span: Option<Span>) -> Item {
    Item::Insn { op, operand, span }
}

/// The frame's parts, each as big as its type.
fn frame(body: &Body, types: &Types) -> Frame {
    let words = |ty: TyId| u8::try_from(types.get(ty).words()).expect("a type is a few words");
    let header = (body.kind == BodyKind::Sub).then(|| CallHeader {
        ret_words: words(body.ret),
    });
    let slots = body
        .slots
        .iter()
        .map(|decl| FrameSlotInfo {
            words: words(decl.ty),
            what: match decl.kind {
                SlotKind::Param(name) => SlotUse::Param(name),
                SlotKind::Local(name) => SlotUse::Local(name),
                SlotKind::Temp => SlotUse::Temp,
            },
        })
        .collect();
    Frame { header, slots }
}

struct Lowerer<'a> {
    mir: &'a Mir,
    instance_of: &'a IndexVec<BodyId, InstanceId>,
    instance: InstanceId,
    items: Vec<Item>,
    consts: &'a mut IndexVec<ConstId, i16>,
}

fn lower_body(
    mir: &Mir,
    instance_of: &IndexVec<BodyId, InstanceId>,
    id: BodyId,
    body: &Body,
    consts: &mut IndexVec<ConstId, i16>,
) -> Vec<Item> {
    let instance = instance_of[id];
    let mut l = Lowerer {
        mir,
        instance_of,
        instance,
        items: vec![Item::Label(Label::Entry(instance))],
        consts,
    };
    // A sub's prologue keeps its return address. A state is never called, so has none.
    if body.kind == BodyKind::Sub {
        l.emit(Op::Qxch, l.frame(FrameSlot::ReturnAddress), body.span);
    }

    let reachable = body.reachable();
    let order: Vec<BlockId> = body.blocks.ids().filter(|&b| reachable[b]).collect();
    for (i, &block) in order.iter().enumerate() {
        let next = order.get(i + 1).copied();
        l.items.push(Item::Label(l.block_label(block)));
        let b = &body.blocks[block];
        for stmt in &b.stmts {
            l.stmt(stmt);
        }
        l.term(&b.term, next);
    }

    // Keep only the block labels something jumps to.
    let used: HashSet<Label> = l
        .items
        .iter()
        .filter_map(|item| match item {
            Item::Insn {
                operand: Operand::Label(label),
                ..
            } => Some(*label),
            _ => None,
        })
        .collect();
    l.items
        .retain(|item| !matches!(item, Item::Label(label @ Label::Block(..)) if !used.contains(label)));
    l.items
}

impl Lowerer<'_> {
    fn emit(&mut self, op: Op, operand: Operand, span: Span) {
        self.items.push(insn(op, operand, Some(span)));
    }

    fn frame(&self, slot: FrameSlot) -> Operand {
        Operand::Slot(SlotRef {
            instance: self.instance,
            slot,
        })
    }

    fn slot(&self, slot: SlotId) -> Operand {
        self.frame(FrameSlot::Mir(slot))
    }

    fn block_label(&self, block: BlockId) -> Label {
        Label::Block(self.instance, block)
    }

    fn constant(&mut self, value: i16) -> Operand {
        let found = self.consts.iter_enumerated().find(|(_, v)| **v == value).map(|(k, _)| k);
        Operand::Const(found.unwrap_or_else(|| self.consts.push(value)))
    }

    /// Loads an operand into A: `CAF` from the constant pool, or `CAE` from erasable.
    fn load(&mut self, op: &mir::Operand, span: Span) {
        match op {
            mir::Operand::Const(value) => {
                let k = self.constant(*value);
                self.emit(Op::Caf, k, span);
            }
            mir::Operand::Slot(s) => self.emit(Op::Cae, self.slot(*s), span),
        }
    }

    /// Loads minus an operand into A: the negated constant, or `CS`.
    fn load_negated(&mut self, op: &mir::Operand, span: Span) {
        match op {
            mir::Operand::Const(value) => {
                let k = self.constant(-*value);
                self.emit(Op::Caf, k, span);
            }
            mir::Operand::Slot(s) => self.emit(Op::Cs, self.slot(*s), span),
        }
    }

    /// Subtracts an operand from A: `AD` of the negated constant, or `SU`. Subtracting zero
    /// leaves A as it is.
    fn subtract(&mut self, op: &mir::Operand, span: Span) {
        match op {
            mir::Operand::Const(0) => {}
            mir::Operand::Const(value) => {
                let k = self.constant(-*value);
                self.emit(Op::Ad, k, span);
            }
            mir::Operand::Slot(s) => self.emit(Op::Su, self.slot(*s), span),
        }
    }

    fn stmt(&mut self, stmt: &Stmt) {
        match stmt {
            Stmt::Assign { dst, rv, span } => match rv {
                Rvalue::Use(value) => {
                    self.load(value, *span);
                    self.emit(Op::Xch, self.slot(*dst), *span);
                }
                Rvalue::Neg(value) => {
                    self.load_negated(value, *span);
                    self.emit(Op::Xch, self.slot(*dst), *span);
                }
                Rvalue::Binary {
                    op,
                    mode: mir::ArithMode::Wrap,
                    l,
                    r,
                } => self.add(*dst, *op, l, r, *span),
            },
            Stmt::Call { dst, callee, args, span } => {
                let target = self.instance_of[*callee];
                for (arg, param) in args.iter().zip(self.mir.bodies[*callee].params()) {
                    self.load(arg, *span);
                    let param = Operand::Slot(SlotRef {
                        instance: target,
                        slot: FrameSlot::Mir(param),
                    });
                    self.emit(Op::Xch, param, *span);
                }
                self.emit(Op::Tc, Operand::Label(Label::Entry(target)), *span);
                if let Some(dst) = dst {
                    // The callee's return value slot is overwritten by its next call.
                    let rv = Operand::Slot(SlotRef {
                        instance: target,
                        slot: FrameSlot::ReturnValue,
                    });
                    self.emit(Op::Cae, rv, *span);
                    self.emit(Op::Xch, self.slot(*dst), *span);
                }
            }
            Stmt::Asm { op, operand, span } => {
                let operand = match operand {
                    AsmOperand::None => Operand::None,
                    AsmOperand::Runtime(symbol) => Operand::Runtime(*symbol),
                    AsmOperand::Slot(s) => self.slot(*s),
                };
                self.emit(*op, operand, *span);
            }
            Stmt::Fail { check, span } => {
                self.emit(Op::Tc, Operand::Runtime(agc::runtime::Symbol::Chkfail), *span);
                self.items.push(Item::Data(Word::from_bits(check.code())));
            }
        }
    }

    /// `dst = l + r` or `dst = l - r`, wrapping. `ADS` adds A into memory, so one operand goes
    /// into `dst` and the other, negated for `-`, is added to it.
    fn add(&mut self, dst: SlotId, op: ArithOp, l: &mir::Operand, r: &mir::Operand, span: Span) {
        let dst_op = mir::Operand::Slot(dst);
        match op {
            ArithOp::Add if *l == dst_op => self.load(r, span),
            ArithOp::Add if *r == dst_op => self.load(l, span),
            ArithOp::Sub if *l == dst_op => self.load_negated(r, span),
            ArithOp::Add => {
                self.load(r, span);
                self.emit(Op::Xch, self.slot(dst), span);
                self.load(l, span);
            }
            ArithOp::Sub => {
                // `dst` may be `r`: put minus `r` in it first, then add `l`.
                self.load_negated(r, span);
                self.emit(Op::Xch, self.slot(dst), span);
                self.load(l, span);
            }
        }
        self.emit(Op::Ads, self.slot(dst), span);
    }

    fn jump(&mut self, target: BlockId, next: Option<BlockId>, span: Span) {
        if Some(target) != next {
            self.emit(Op::Tcf, Operand::Label(self.block_label(target)), span);
        }
    }

    fn term(&mut self, term: &Terminator, next: Option<BlockId>) {
        match term {
            Terminator::Goto { target, span } => self.jump(*target, next, *span),
            Terminator::Branch { cond, then, else_, span } => match cond {
                Cond::Test(op) => {
                    // false is +0: BZF goes to `else_` on it.
                    self.load(op, *span);
                    self.emit(Op::Bzf, Operand::Label(self.block_label(*else_)), *span);
                    self.jump(*then, next, *span);
                }
                Cond::Compare { op, l, r } => self.compare(*op, (l, r), *then, *else_, next, *span),
            },
            Terminator::Return { value, span } => {
                if let Some(value) = value {
                    self.load(value, *span);
                    self.emit(Op::Xch, self.frame(FrameSlot::ReturnValue), *span);
                }
                self.emit(Op::Qxch, self.frame(FrameSlot::ReturnAddress), *span);
                self.emit(Op::Return, Operand::None, *span);
            }
            Terminator::Done { span } => {
                self.emit(Op::Tcf, Operand::Label(Label::Start(StartLabel::Exit)), *span);
            }
            Terminator::Unreachable { .. } => unreachable!("only reachable blocks are lowered"),
        }
    }

    /// Branches on `l op r`, both one-word integers or `bool`s, going to `then` by the jump and
    /// to `else_` by falling through (or a `TCF`). The difference goes in A, and `BZF` (taken
    /// on ±0) or `BZMF` (taken on ±0 or negative) decides. A keeps the overflow bit, so the
    /// sign is right even when the difference doesn't fit in a word, and `x - x` is −0, which
    /// both take as zero.
    fn compare(
        &mut self,
        op: CmpOp,
        (l, r): (&mir::Operand, &mir::Operand),
        then: BlockId,
        else_: BlockId,
        next: Option<BlockId>,
        span: Span,
    ) {
        // (minuend, subtrahend, instruction, whether its jump goes to `then`)
        let (a, b, branch, to_then) = match op {
            CmpOp::Le => (l, r, Op::Bzmf, true),
            CmpOp::Gt => (l, r, Op::Bzmf, false),
            CmpOp::Ge => (r, l, Op::Bzmf, true),
            CmpOp::Lt => (r, l, Op::Bzmf, false),
            CmpOp::Eq => (l, r, Op::Bzf, true),
            CmpOp::Ne => (l, r, Op::Bzf, false),
        };
        self.load(a, span);
        self.subtract(b, span);
        let (taken, fall) = if to_then { (then, else_) } else { (else_, then) };
        self.emit(branch, Operand::Label(self.block_label(taken)), span);
        self.jump(fall, next, span);
    }
}

#[cfg(test)]
mod tests {
    use syntax::SourceMap;

    use super::*;
    use crate::{Compilation, compile};

    fn compiled(text: &str) -> Compilation {
        let mut sources = SourceMap::new();
        let entry = sources.add("main.moon", text);
        let c = compile(sources, entry);
        assert!(!c.has_errors(), "{}", c.render_diagnostics());
        c
    }

    /// The frame of the instance named `name`, with its slots as (words, what, name).
    fn frame_of(c: &Compilation, name: &str) -> (Option<CallHeader>, Vec<(u8, &'static str, String)>) {
        let lir = c.lir.as_ref().expect("it lowers");
        let body = lir
            .instances
            .iter()
            .find(|b| c.interner.get(b.name) == name)
            .expect("the body is there");
        let slots = body
            .frame
            .slots
            .iter()
            .map(|slot| match slot.what {
                SlotUse::Param(n) => (slot.words, "param", c.interner.get(n).to_string()),
                SlotUse::Local(n) => (slot.words, "local", c.interner.get(n).to_string()),
                SlotUse::Temp => (slot.words, "temp", String::new()),
            })
            .collect();
        (body.frame.header, slots)
    }

    #[test]
    fn a_state_has_no_call_header() {
        let c = compiled("state main () [] { let a: int = 1; done; }\n");
        let (header, slots) = frame_of(&c, "main");
        assert_eq!(header, None);
        assert_eq!(slots, [(1, "local", "a".to_string())]);
    }

    #[test]
    fn a_sub_returns_as_many_words_as_its_type() {
        let c = compiled(
            "state main () [] { nothing(); let b: int = one(); done; }\n\
             sub nothing() {}\n\
             sub one() -> int { return 1; }\n",
        );
        assert_eq!(frame_of(&c, "nothing").0, Some(CallHeader { ret_words: 0 }));
        assert_eq!(frame_of(&c, "one").0, Some(CallHeader { ret_words: 1 }));
    }

    #[test]
    fn parameters_come_first_in_order() {
        let c = compiled(
            "state main () [] { f(x: 1, y: 2); done; }\n\
             sub f(x: int, y: int) { let z: int = x + y; }\n",
        );
        let (_, slots) = frame_of(&c, "f");
        let kinds: Vec<(&str, &str)> = slots.iter().map(|(_, what, name)| (*what, name.as_str())).collect();
        assert_eq!(kinds[..2], [("param", "x"), ("param", "y")]);
        assert!(kinds[2..].contains(&("local", "z")), "{kinds:?}");
        assert!(kinds[2..].iter().all(|(what, _)| *what != "param"), "{kinds:?}");
        assert!(
            slots.iter().all(|(words, ..)| *words == 1),
            "every int is one word: {slots:?}"
        );
    }
}
