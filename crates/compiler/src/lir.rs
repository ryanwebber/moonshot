//! LIR: AGC instructions, per body. Still symbolic: operands name frame slots, labels and
//! constants, not addresses. Layout makes them concrete, and emit prints them. `lower` builds it
//! from MIR.

use std::fmt::{self, Write};

use agc::{Op, OperandKind};
use syntax::{
    Span, define_id,
    index::{Idx, IndexVec},
};

use crate::{
    hir::{FnId, FnKind},
    mir::SlotId,
};

define_id!(pub struct ConstId, "k");

pub struct Lir {
    pub bodies: IndexVec<FnId, LirBody>,
    /// The code the runtime starts: `SYSMAIN` calls `main`, then `SYSEXIT` goes to `EXIT`.
    pub start: Vec<Item>,
    /// Constants, in fixed memory: each distinct value once.
    pub consts: IndexVec<ConstId, i16>,
}

pub struct LirBody {
    pub kind: FnKind,
    pub name: String,
    /// How many MIR slots the body's frame holds, after the return address and value.
    pub slots: usize,
    pub items: Vec<Item>,
    pub span: Span,
}

#[derive(Debug, Clone, PartialEq, Eq)]
pub enum Item {
    Label(Label),
    /// `span` is the source the instruction comes from; the start code has none.
    Insn {
        op: Op,
        operand: Operand,
        span: Option<Span>,
    },
}

#[derive(Debug, Clone, Copy, PartialEq, Eq)]
pub enum Label {
    /// A body's first instruction.
    Entry(FnId),
    /// A label of the start code: `SYSMAIN` or `SYSEXIT`.
    Start(&'static str),
}

#[derive(Debug, Clone, PartialEq, Eq)]
pub enum Operand {
    None,
    Slot(SlotRef),
    Label(Label),
    Const(ConstId),
    /// A name the runtime defines, written in `@asm`: `EXIT`, `ASSRTVAL`.
    Extern(String),
}

/// A word in a body's frame, its static workspace in erasable memory.
#[derive(Debug, Clone, Copy, PartialEq, Eq)]
pub struct SlotRef {
    pub body: FnId,
    pub slot: FrameSlot,
}

#[derive(Debug, Clone, Copy, PartialEq, Eq)]
pub enum FrameSlot {
    /// Where the body keeps Q, its caller's return address.
    ReturnAddress,
    /// Where the body leaves its result for the caller to copy.
    ReturnValue,
    Mir(SlotId),
}

impl fmt::Display for Label {
    fn fmt(&self, f: &mut fmt::Formatter<'_>) -> fmt::Result {
        match self {
            Label::Entry(body) => write!(f, "{body}"),
            Label::Start(name) => f.write_str(name),
        }
    }
}

impl fmt::Display for Operand {
    fn fmt(&self, f: &mut fmt::Formatter<'_>) -> fmt::Result {
        match self {
            Operand::None => Ok(()),
            Operand::Slot(SlotRef { body, slot }) => match slot {
                FrameSlot::ReturnAddress => write!(f, "{body}.ra"),
                FrameSlot::ReturnValue => write!(f, "{body}.rv"),
                FrameSlot::Mir(s) => write!(f, "{body}.{s}"),
            },
            Operand::Label(label) => write!(f, "{label}"),
            Operand::Const(k) => write!(f, "{k}"),
            Operand::Extern(name) => write!(f, "{name}"),
        }
    }
}

impl Lir {
    /// The stable text form behind `--dump=lir`, with each body's cost in MCT.
    pub fn dump(&self) -> String {
        let mut out = String::new();
        let items = |out: &mut String, items: &[Item]| {
            for item in items {
                match item {
                    Item::Label(label) => {
                        let _ = writeln!(out, "  {label}:");
                    }
                    Item::Insn { op, operand, .. } => {
                        let extend = if op.is_extended() { "EXTEND " } else { "" };
                        match operand {
                            Operand::None => writeln!(out, "    {extend}{op}"),
                            _ => writeln!(out, "    {extend}{op} {operand}"),
                        }
                        .ok();
                    }
                }
            }
        };
        for (id, body) in self.bodies.iter_enumerated() {
            let _ = writeln!(
                out,
                "{id}: {} {}  // slots: {}, straight through: {} MCT",
                body.kind.keyword(),
                body.name,
                body.slots,
                cost(&body.items)
            );
            items(&mut out, &body.items);
        }
        out.push_str("start:\n");
        items(&mut out, &self.start);
        out.push_str("consts:\n");
        for (k, value) in self.consts.iter_enumerated() {
            let _ = writeln!(out, "  {k} = {value}");
        }
        out
    }

    /// Checks that every operand fits its instruction and names something that exists. A
    /// failure is a compiler bug.
    pub fn verify(&self) -> Result<(), String> {
        let defined = |label: &Label| match label {
            Label::Entry(f) => self.bodies.contains(*f),
            Label::Start(_) => self.start.contains(&Item::Label(*label)),
        };
        let check = |items: &[Item], whose: &str| -> Result<(), String> {
            for item in items {
                let Item::Insn { op, operand, .. } = item else {
                    continue;
                };
                let fits = match (op.operand(), operand) {
                    (OperandKind::None, Operand::None) => true,
                    (_, Operand::Extern(_)) => op.operand() != OperandKind::None,
                    (OperandKind::Erasable, Operand::Slot(SlotRef { body, slot })) => match self.bodies.get(*body) {
                        Some(b) => match slot {
                            FrameSlot::Mir(s) => s.index() < b.slots,
                            // Only a sub has a return address and value: a state is never called.
                            FrameSlot::ReturnAddress | FrameSlot::ReturnValue => b.kind == FnKind::Sub,
                        },
                        None => false,
                    },
                    (OperandKind::Fixed, Operand::Const(k)) => self.consts.contains(*k),
                    (OperandKind::Code, Operand::Label(label)) => defined(label),
                    _ => false,
                };
                if !fits {
                    return Err(format!("LIR {whose}: `{op} {operand}` is malformed"));
                }
            }
            Ok(())
        };
        for (id, body) in self.bodies.iter_enumerated() {
            if body.items.first() != Some(&Item::Label(Label::Entry(id))) {
                return Err(format!("LIR {id}: doesn't start with its entry label"));
            }
            check(&body.items, &format!("{id} {}", body.name))?;
        }
        check(&self.start, "start")
    }
}

/// The cycles to run `items` straight through, in MCT.
pub fn cost(items: &[Item]) -> u32 {
    items
        .iter()
        .map(|item| match item {
            Item::Insn { op, .. } => op.cost(),
            Item::Label(_) => 0,
        })
        .sum()
}
