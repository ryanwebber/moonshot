//! MIR → LIR: picks the instructions for each statement.
//!
//! The calling convention, for now: each body has a static frame (its workspace). The caller
//! writes the arguments into the callee's parameter slots and does `TC`, which leaves the return
//! address in Q. The callee saves Q in its frame, and to return, puts the result in its return
//! value slot, restores Q and does `RETURN`. The caller copies the result out before anything
//! else can call the callee again.

use agc::Op;
use syntax::{
    Span,
    index::{Idx, IndexVec},
};

use crate::{
    hir::BinOp,
    lir::{
        CallHeader, ConstId, Frame, FrameSlot, FrameSlotInfo, InstanceId, Item, Label, Lir, LirBody, Operand, SlotRef, SlotUse,
        StartLabel,
    },
    mir::{self, AsmOperand, Body, BodyId, BodyKind, Mir, Rvalue, SlotId, SlotKind, Stmt, Terminator},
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
        insn(Op::Tc, Operand::Extern(agc::runtime::EXIT.to_string()), None),
    ];
    Lir {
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
                l.emit(Op::Tc, Operand::Label(Label::Start(StartLabel::Exit)), *span);
            }
            // Nothing reaches it, so there's nothing to emit.
            Terminator::Unreachable => {}
        }
    }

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
                    AsmOperand::Label(label) => Operand::Extern(label.clone()),
                    AsmOperand::Slot(s) => self.slot(*s),
                };
                self.emit(*op, operand, *span);
            }
        }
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
        let c = compiled("state main () [] { let a: WORD = 1; }\n");
        let (header, slots) = frame_of(&c, "main");
        assert_eq!(header, None);
        assert_eq!(slots, [(1, "local", "a".to_string())]);
    }

    #[test]
    fn a_sub_returns_as_many_words_as_its_type() {
        let c = compiled(
            "state main () [] { nothing(); let b: WORD = one(); }\n\
             sub nothing() {}\n\
             sub one() -> WORD { return 1; }\n",
        );
        assert_eq!(frame_of(&c, "nothing").0, Some(CallHeader { ret_words: 0 }));
        assert_eq!(frame_of(&c, "one").0, Some(CallHeader { ret_words: 1 }));
    }

    #[test]
    fn parameters_come_first_in_order() {
        let c = compiled(
            "state main () [] { f(x: 1, y: 2); }\n\
             sub f(x: WORD, y: WORD) { let z: WORD = x + y; }\n",
        );
        let (_, slots) = frame_of(&c, "f");
        let kinds: Vec<(&str, &str)> = slots.iter().map(|(_, what, name)| (*what, name.as_str())).collect();
        assert_eq!(kinds[..2], [("param", "x"), ("param", "y")]);
        assert!(kinds[2..].contains(&("local", "z")), "{kinds:?}");
        assert!(kinds[2..].iter().all(|(what, _)| *what != "param"), "{kinds:?}");
        assert!(
            slots.iter().all(|(words, ..)| *words == 1),
            "every WORD is one word: {slots:?}"
        );
    }
}
