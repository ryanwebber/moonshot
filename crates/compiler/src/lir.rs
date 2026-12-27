//! LIR: AGC instructions, per body. Still symbolic: operands name frame slots, labels and
//! constants, not addresses. Layout makes them concrete, and emit prints them. `lower` builds it
//! from MIR.

use std::fmt::{self, Write};

use agc::{Op, OperandKind, runtime::SymbolKind};
use syntax::{Span, define_id, index::IndexVec};

use crate::{
    mir::BodyKind,
    mir::{BodyId, SlotId},
    symbol::{Interner, Symbol},
    verify::{VerifyError, Where},
};

define_id!(pub struct ConstId, "k");
// An instance is a body's code for one context. A sub called from a job and from an interrupt
// will have two, each with its own workspace. Today every body has exactly one.
define_id!(pub struct InstanceId, "i");

pub struct Lir {
    pub instances: IndexVec<InstanceId, LirBody>,
    /// The code the runtime starts: `SYSMAIN` calls `main`, then `SYSEXIT` goes to `EXIT`.
    pub start: Vec<Item>,
    /// Constants, in fixed memory: each distinct value once.
    pub consts: IndexVec<ConstId, i16>,
}

pub struct LirBody {
    /// The MIR body this is an instance of.
    pub body: BodyId,
    pub kind: BodyKind,
    pub name: Symbol,
    pub frame: Frame,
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
    Entry(InstanceId),
    /// A label of the start code.
    Start(StartLabel),
}

/// The labels of the start code, which calls `main` and then goes to the runtime's `EXIT`.
#[derive(Debug, Clone, Copy, PartialEq, Eq)]
pub enum StartLabel {
    /// The program's entry point.
    Main,
    /// Where the program goes when it is done.
    Exit,
}

impl StartLabel {
    #[must_use]
    pub fn name(self) -> &'static str {
        match self {
            StartLabel::Main => agc::runtime::SYSMAIN,
            StartLabel::Exit => agc::runtime::SYSEXIT,
        }
    }
}

#[derive(Debug, Clone, PartialEq, Eq)]
pub enum Operand {
    None,
    Slot(SlotRef),
    Label(Label),
    Const(ConstId),
    /// A name the runtime defines, written in `@asm`: `EXIT`, `ASSRTVAL`.
    Runtime(agc::runtime::Symbol),
}

/// What a body's static workspace holds, and how big each part is. Layout turns it into offsets.
#[derive(Debug, Clone, PartialEq, Eq)]
pub struct Frame {
    /// A sub's return address and value. A state is never called, so has neither.
    pub header: Option<CallHeader>,
    /// The MIR slots, parameters first.
    pub slots: IndexVec<SlotId, FrameSlotInfo>,
}

#[derive(Debug, Clone, Copy, PartialEq, Eq)]
pub struct CallHeader {
    /// The return value's size: 0 for a sub that returns nothing. The return address is a word.
    pub ret_words: u8,
}

#[derive(Debug, Clone, PartialEq, Eq)]
pub struct FrameSlotInfo {
    pub words: u8,
    pub what: SlotUse,
}

/// What a slot is for, as the listing's comments say it.
#[derive(Debug, Clone, Copy, PartialEq, Eq)]
pub enum SlotUse {
    Param(Symbol),
    Local(Symbol),
    Temp,
}

impl Frame {
    /// Whether `slot` is in this frame.
    #[must_use]
    pub fn has(&self, slot: FrameSlot) -> bool {
        match slot {
            FrameSlot::Mir(s) => self.slots.contains(s),
            FrameSlot::ReturnAddress => self.header.is_some(),
            FrameSlot::ReturnValue => self.header.is_some_and(|h| h.ret_words > 0),
        }
    }

    /// Its size in words.
    #[must_use]
    pub fn words(&self) -> u32 {
        let header = self.header.map_or(0, |h| 1 + u32::from(h.ret_words));
        header + self.slots.iter().map(|s| u32::from(s.words)).sum::<u32>()
    }
}

/// A place in a body's frame, its static workspace in erasable memory.
#[derive(Debug, Clone, Copy, PartialEq, Eq)]
pub struct SlotRef {
    pub instance: InstanceId,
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
            Label::Start(start) => f.write_str(start.name()),
        }
    }
}

impl fmt::Display for Operand {
    fn fmt(&self, f: &mut fmt::Formatter<'_>) -> fmt::Result {
        match self {
            Operand::None => Ok(()),
            Operand::Slot(SlotRef { instance, slot }) => match slot {
                FrameSlot::ReturnAddress => write!(f, "{instance}.ra"),
                FrameSlot::ReturnValue => write!(f, "{instance}.rv"),
                FrameSlot::Mir(s) => write!(f, "{instance}.{s}"),
            },
            Operand::Label(label) => write!(f, "{label}"),
            Operand::Const(k) => write!(f, "{k}"),
            Operand::Runtime(symbol) => write!(f, "{symbol}"),
        }
    }
}

impl Lir {
    /// The stable text form behind `--dump=lir`, with each body's cost in MCT.
    #[must_use]
    pub fn dump(&self, interner: &Interner) -> String {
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
        for (id, body) in self.instances.iter_enumerated() {
            let _ = writeln!(
                out,
                "{id}: {} {}  // {}, frame: {} words, straight through: {} MCT",
                body.kind.keyword(),
                interner.get(body.name),
                body.body,
                body.frame.words(),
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

    /// Checks the invariants layout and emit rely on, and returns every one that's broken. A
    /// failure is a compiler bug.
    #[must_use]
    pub fn verify(&self) -> Vec<VerifyError> {
        let mut errors = Vec::new();
        let defined = |label: &Label| match label {
            Label::Entry(f) => self.instances.contains(*f),
            Label::Start(_) => self.start.contains(&Item::Label(*label)),
        };
        let mut check = |items: &[Item], whose: Option<InstanceId>| {
            for item in items {
                let Item::Insn { op, operand, .. } = item else {
                    continue;
                };
                let fits = match (op.operand(), operand) {
                    (OperandKind::None, Operand::None) => true,
                    (OperandKind::Code, Operand::Runtime(s)) => s.kind() == SymbolKind::Code,
                    (OperandKind::Erasable | OperandKind::Memory, Operand::Runtime(s)) => s.kind() == SymbolKind::Erasable,
                    (OperandKind::Erasable | OperandKind::Memory, Operand::Slot(SlotRef { instance, slot })) => {
                        self.instances.get(*instance).is_some_and(|b| b.frame.has(*slot))
                    }
                    (OperandKind::Fixed | OperandKind::Memory, Operand::Const(k)) => self.consts.contains(*k),
                    (OperandKind::Code, Operand::Label(label)) => defined(label),
                    _ => false,
                };
                if !fits {
                    errors.push(VerifyError::new(Where::Lir(whose), format!("`{op} {operand}` is malformed")));
                }
            }
        };
        let mut shape = Vec::new();
        for (id, body) in self.instances.iter_enumerated() {
            // Only a sub has a return address and value: a state is never called.
            if body.frame.header.is_some() != (body.kind == BodyKind::Sub) {
                shape.push(VerifyError::new(Where::Lir(Some(id)), "only a sub's frame has a call header"));
            }
            if body.items.first() != Some(&Item::Label(Label::Entry(id))) {
                shape.push(VerifyError::new(Where::Lir(Some(id)), "doesn't start with its entry label"));
            }
            check(&body.items, Some(id));
        }
        check(&self.start, None);
        errors.extend(shape);
        errors
    }
}

/// The cycles to run `items` straight through, in MCT.
#[must_use]
pub fn cost(items: &[Item]) -> u32 {
    items
        .iter()
        .map(|item| match item {
            Item::Insn { op, .. } => op.cost(),
            Item::Label(_) => 0,
        })
        .sum()
}
