//! LIR: AGC instructions, per body. Still symbolic: operands name frame slots, labels and
//! constants, not addresses. Layout makes them concrete, and emit prints them. `lower` builds it
//! from MIR.

use std::{
    collections::HashSet,
    fmt::{self, Write},
};

use agc::{Op, OperandKind, Word, arith::Words, runtime::SymbolKind};
use syntax::{Span, define_id, index::IndexVec};

use crate::{
    TEST_WORDS,
    mir::BodyKind,
    mir::{BlockId, BodyId, SlotId},
    symbol::{Interner, Symbol},
    verify::{VerifyError, Where},
};

define_id!(pub struct ConstId, "k");
// An instance is a body's code for one context. A sub called from a job and from an interrupt
// will have two, each with its own workspace. Today every body has exactly one.
define_id!(pub struct InstanceId, "i");

pub struct Lir {
    pub instances: IndexVec<InstanceId, LirBody>,
    /// The instance the start code enters.
    pub main: InstanceId,
    /// The code the runtime starts: `SYSMAIN` enters `main`, `SYSDONE` is where a state's
    /// `done` goes, and `SYSEXIT` goes to `EXIT`.
    pub start: Vec<Item>,
    /// Group 1's restart table.
    pub restarts: RestartTable,
    /// Constants, in fixed memory: each distinct word or pair of words once. A `dp`'s pair is
    /// one constant, for the double-word instructions; a single word of it is another.
    pub consts: IndexVec<ConstId, Words>,
}

impl Lir {
    /// The words of fixed memory the compiled code and its constants take, which for now must
    /// fit in one bank beside the template's (docs/runtime.md).
    #[must_use]
    pub fn fixed_words(&self) -> u32 {
        let items = self.instances.iter().flat_map(|body| &body.items).chain(&self.start);
        let code: u32 = items
            .map(|item| match item {
                Item::Insn { op, .. } => 1 + u32::from(op.is_extended()),
                Item::Data(_) => 1,
                Item::Label(_) => 0,
            })
            .sum();
        // A CADR word for each save routine.
        let cadrs = u32::try_from(self.cadrs().len()).expect("a few save routines");
        let consts: u32 = self
            .consts
            .iter()
            .map(|k| if matches!(k, Words::Double(_)) { 2 } else { 1 })
            .sum();
        code + consts + cadrs
    }

    /// The save routines `CAF` loads the CADR of, each once, in the order first named.
    #[must_use]
    pub fn cadrs(&self) -> Vec<Label> {
        let mut seen = Vec::new();
        let items = self.instances.iter().flat_map(|body| &body.items).chain(&self.start);
        for item in items {
            if let Item::Insn {
                operand: Operand::Cadr(label),
                ..
            } = item
                && !seen.contains(label)
            {
                seen.push(*label);
            }
        }
        seen
    }
}

/// A phase of the job's restart group that starts the job again at a restart point: phase
/// 3, 5, 7, … 127, the odd ones of `PHSCHNGX`'s 7-bit phase past phase 1. Only
/// [`RestartTable`] makes one, so its word never spills into `PHSCHNGX`'s option bits.
#[derive(Debug, Clone, Copy, PartialEq, Eq, Hash)]
pub struct Phase(u8);

impl Phase {
    /// The phase of restart point `i`, if the group has one for it.
    fn of_point(i: usize) -> Option<Phase> {
        let i = u8::try_from(i).ok().filter(|&i| usize::from(i) < RestartTable::MAX_POINTS)?;
        Some(Phase(3 + 2 * i))
    }

    /// The phase's number, `3 + 2i` for restart point `i`.
    #[must_use]
    pub fn number(self) -> u8 {
        self.0
    }

    /// The phase word, as `PHSCHNGX`'s `OCT`: the phase above the group.
    #[must_use]
    pub fn word(self) -> Word {
        Word::from_bits(u16::from(self.0) << 3 | GROUP)
    }
}

/// The job's restart group.
pub const GROUP: u16 = 1;

/// Group 1's restart table: where a restart in each phase starts the job again (as a `NOVAC`
/// job), the `i`th point in phase `3 + 2i`. Point 0 is `SYSMAIN`, before `main` is entered;
/// each state's entry has a phase of its own, which each save routine of a `goto` to it changes
/// to; the last is `SYSEXIT`, where a restart after `done` goes.
#[derive(Debug, Clone)]
pub struct RestartTable(Vec<Label>);

/// More restart points than group 1 has phases for.
#[derive(Debug, Clone, Copy, PartialEq, Eq)]
pub struct TooManyRestarts {
    pub points: usize,
}

impl RestartTable {
    /// The most restart points the group's phases can hold: the odd phases 3 to 127.
    pub const MAX_POINTS: usize = 63;

    /// The table of `points`, in phase order, if the group has a phase for each.
    pub fn new(points: Vec<Label>) -> Result<RestartTable, TooManyRestarts> {
        if points.len() > Self::MAX_POINTS {
            return Err(TooManyRestarts { points: points.len() });
        }
        Ok(RestartTable(points))
    }

    /// Each point with its phase, in phase order.
    pub fn iter(&self) -> impl Iterator<Item = (Phase, Label)> + '_ {
        self.0
            .iter()
            .enumerate()
            .map(|(i, &label)| (Phase::of_point(i).expect("checked when made"), label))
    }

    /// The points, to break one in a verifier test. The table can't grow through it.
    #[cfg(test)]
    pub(crate) fn labels_mut(&mut self) -> &mut [Label] {
        &mut self.0
    }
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
    /// A word of data in the code: the alarm code after `TC CHKFAIL` or `TC ALARM`, the group
    /// after `TC SAVE`, the phase after `TC PHSCHNGX`.
    Data(agc::Word),
}

#[derive(Debug, Clone, Copy, PartialEq, Eq, Hash)]
pub enum Label {
    /// A body's first instruction.
    Entry(InstanceId),
    /// The start of a MIR block, in a body.
    Block(InstanceId, BlockId),
    /// A place inside one statement's code, such as the end of `abs`: lowering numbers them
    /// through the body.
    Local(InstanceId, u32),
    /// The save routine of the `goto` that ends a block of a state (semantics 6.1): copies the
    /// arguments into the new state's parameters, and changes to the phase whose restart enters it.
    Save(InstanceId, BlockId),
    /// The start of the checkpoint (a `goto` or `done`) that ends a block of a state, before its
    /// save: what the body did since its entry is all done, and none of it saved. Nothing jumps
    /// here; restart tests stop here (the `body` point of semantics 16.6).
    Checkpoint(InstanceId, BlockId),
    /// A label of the start code.
    Start(StartLabel),
}

/// The labels of the start code, which calls `main` and then goes to the runtime's `EXIT`.
#[derive(Debug, Clone, Copy, PartialEq, Eq, Hash)]
pub enum StartLabel {
    /// The program's entry point.
    Main,
    /// Where a state's `done` goes: a save of the phase whose restart goes to `Exit`.
    Done,
    /// The save routine of `done`.
    DoneSave,
    /// The abort state, which a `goto abort` enters: the program's safe state, then `Exit`.
    Abort,
    /// Where the program goes when it is done.
    Exit,
}

impl StartLabel {
    #[must_use]
    pub fn name(self) -> &'static str {
        match self {
            StartLabel::Main => agc::runtime::SYSMAIN,
            StartLabel::Done => agc::runtime::SYSDONE,
            StartLabel::DoneSave => "SYSSAVE0",
            StartLabel::Abort => "SYSABORT",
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
    /// A name the runtime or the program template defines: `EXIT`, `ASSRTVAL`, `AGREE`.
    Runtime(agc::runtime::Symbol),
    /// The L register, which the double-word instructions and `MP` use with A.
    L,
    /// A test word, `TESTW0` to `TESTW15`, which `$tests::set_raw` writes.
    TestWord(u8),
    /// A word in fixed memory holding the CADR of a save routine, for `CAF` before `TC SAVE`.
    Cadr(Label),
}

/// What a body's static workspace holds, and how big each part is. Layout turns it into offsets.
#[derive(Debug, Clone, PartialEq, Eq)]
pub struct Frame {
    /// A sub's return address and value. A state is never called, so has neither.
    pub header: Option<CallHeader>,
    /// The MIR slots, parameters first.
    pub slots: IndexVec<SlotId, FrameSlotInfo>,
    /// Words lowering uses within a statement, after the slots: a divisor or the difference of
    /// a comparison.
    pub scratch: u8,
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
    /// The words of `slot`, if it is in this frame.
    #[must_use]
    pub fn words_of(&self, slot: FrameSlot) -> Option<u8> {
        match slot {
            FrameSlot::Mir(s) => self.slots.get(s).map(|s| s.words),
            FrameSlot::ReturnAddress => self.header.map(|_| 1),
            FrameSlot::ReturnValue => self.header.map(|h| h.ret_words).filter(|&w| w > 0),
            FrameSlot::Scratch => Some(self.scratch).filter(|&w| w > 0),
        }
    }

    /// Its size in words.
    #[must_use]
    pub fn words(&self) -> u32 {
        let header = self.header.map_or(0, |h| 1 + u32::from(h.ret_words));
        header + self.slots.iter().map(|s| u32::from(s.words)).sum::<u32>() + u32::from(self.scratch)
    }
}

/// A word of a body's frame, its static workspace in erasable memory: `word` words into `slot`.
/// An instruction on two words names the first.
#[derive(Debug, Clone, Copy, PartialEq, Eq)]
pub struct SlotRef {
    pub instance: InstanceId,
    pub slot: FrameSlot,
    pub word: u8,
}

#[derive(Debug, Clone, Copy, PartialEq, Eq)]
pub enum FrameSlot {
    /// Where the body keeps Q, its caller's return address.
    ReturnAddress,
    /// Where the body leaves its result for the caller to copy.
    ReturnValue,
    Mir(SlotId),
    /// The frame's scratch words.
    Scratch,
}

impl fmt::Display for Label {
    fn fmt(&self, f: &mut fmt::Formatter<'_>) -> fmt::Result {
        match self {
            Label::Entry(body) => write!(f, "{body}"),
            Label::Block(instance, block) => write!(f, "{instance}.{block}"),
            Label::Local(instance, n) => write!(f, "{instance}.l{n}"),
            Label::Save(instance, block) => write!(f, "{instance}.{block}.save"),
            Label::Checkpoint(instance, block) => write!(f, "{instance}.{block}.checkpoint"),
            Label::Start(start) => f.write_str(start.name()),
        }
    }
}

impl fmt::Display for Operand {
    fn fmt(&self, f: &mut fmt::Formatter<'_>) -> fmt::Result {
        match self {
            Operand::None => Ok(()),
            Operand::Slot(SlotRef { instance, slot, word }) => {
                match slot {
                    FrameSlot::ReturnAddress => write!(f, "{instance}.ra"),
                    FrameSlot::ReturnValue => write!(f, "{instance}.rv"),
                    FrameSlot::Mir(s) => write!(f, "{instance}.{s}"),
                    FrameSlot::Scratch => write!(f, "{instance}.t"),
                }?;
                if *word > 0 {
                    write!(f, "+{word}")?;
                }
                Ok(())
            }
            Operand::Label(label) => write!(f, "{label}"),
            Operand::Const(k) => write!(f, "{k}"),
            Operand::Runtime(symbol) => write!(f, "{symbol}"),
            Operand::L => f.write_str("L"),
            Operand::TestWord(n) => write!(f, "TESTW{n}"),
            Operand::Cadr(label) => write!(f, "CADR({label})"),
        }
    }
}

/// A constant's words as the dump shows them: a word as a signed number, a pair as two.
pub(crate) fn words_text(words: Words) -> String {
    let word = |w: Word| {
        if w.is_negative_zero() {
            "-0".to_string()
        } else {
            w.as_i16().to_string()
        }
    };
    match words {
        Words::Single(w) => word(w),
        Words::Double(d) => format!("{}, {}", word(d.hi), word(d.lo)),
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
                    Item::Data(word) => {
                        let _ = writeln!(out, "    OCT {:05o}", word.bits());
                    }
                }
            }
        };
        for (id, body) in self.instances.iter_enumerated() {
            let _ = writeln!(
                out,
                "{id}: {} {}  // {}, frame: {} words, every instruction once: {} MCT",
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
        out.push_str("restarts:\n");
        for (phase, label) in self.restarts.iter() {
            let _ = writeln!(out, "  OCT {:05o} -> {label}", phase.word().bits());
        }
        out.push_str("consts:\n");
        for (k, value) in self.consts.iter_enumerated() {
            let _ = writeln!(out, "  {k} = {}", words_text(*value));
        }
        out
    }

    /// Checks the invariants layout and emit rely on, and returns every one that's broken. A
    /// failure is a compiler bug.
    #[must_use]
    pub fn verify(&self) -> Vec<VerifyError> {
        let mut errors = Vec::new();
        if self.instances.get(self.main).is_none_or(|main| main.kind != BodyKind::State) {
            errors.push(VerifyError::new(
                Where::Lir(None),
                format!("main {} isn't a state", self.main),
            ));
        }
        // Each label is defined once, in the start code or the body it belongs to.
        let mut defined = HashSet::new();
        let all: Vec<(Option<InstanceId>, &[Item])> = self
            .instances
            .iter_enumerated()
            .map(|(id, b)| (Some(id), &b.items[..]))
            .chain([(None, &self.start[..])])
            .collect();
        for &(whose, items) in &all {
            for item in items {
                let &Item::Label(label) = item else { continue };
                let owner = match label {
                    Label::Entry(i) | Label::Block(i, _) | Label::Local(i, _) | Label::Save(i, _) | Label::Checkpoint(i, _) => {
                        Some(i)
                    }
                    Label::Start(_) => None,
                };
                if owner != whose {
                    errors.push(VerifyError::new(
                        Where::Lir(whose),
                        format!("defines {label}, which isn't its own"),
                    ));
                }
                if !defined.insert(label) {
                    errors.push(VerifyError::new(Where::Lir(whose), format!("{label} is defined twice")));
                }
                if let Label::Checkpoint(i, _) | Label::Save(i, _) = label
                    && self.instances.get(i).is_some_and(|b| b.kind != BodyKind::State)
                {
                    errors.push(VerifyError::new(
                        Where::Lir(whose),
                        format!("defines {label}, but only a state has checkpoints and save routines"),
                    ));
                }
            }
        }
        for &(whose, items) in &all {
            for (i, item) in items.iter().enumerate() {
                let fail = |what: String| VerifyError::new(Where::Lir(whose), what);
                match item {
                    Item::Label(_) => {}
                    Item::Data(_) => {
                        // Data is only the word after a call that reads it and returns past it.
                        let after_call = i.checked_sub(1).and_then(|p| items.get(p)).is_some_and(|prev| {
                            use agc::runtime::Symbol;
                            matches!(
                                prev,
                                Item::Insn {
                                    op: Op::Tc,
                                    operand: Operand::Runtime(
                                        Symbol::Chkfail
                                            | Symbol::Alarm
                                            | Symbol::Save
                                            | Symbol::Phschngx
                                            | Symbol::Abtstage
                                            | Symbol::Bailout,
                                    ),
                                    ..
                                }
                            )
                        });
                        if !after_call {
                            errors.push(fail(
                                "data that doesn't follow `TC CHKFAIL`, `TC ALARM`, `TC SAVE` or `TC PHSCHNGX`".to_string(),
                            ));
                        }
                    }
                    Item::Insn { op, operand, span } => {
                        if !self.fits(*op, operand, &defined) {
                            errors.push(fail(format!("`{op} {operand}` is malformed")));
                        }
                        if whose.is_some() && span.is_none() {
                            errors.push(fail(format!("`{op} {operand}` has no source span")));
                        }
                        if let Operand::Cadr(label) = operand
                            && !is_save(*label)
                        {
                            errors.push(fail(format!("the CADR of {label}, which isn't a save routine")));
                        }
                        // Luminary writes a phase in two words, and a restart between them is a
                        // fresh start: so a phase changes only in a save (docs/runtime.md
                        // section 3), which the restart path finishes.
                        if *op == Op::Tc && *operand == Operand::Runtime(agc::runtime::Symbol::Phschngx) && !in_save(&items[..i])
                        {
                            errors.push(fail("a phase change outside a save routine".to_string()));
                        }
                    }
                }
            }
        }
        for (_, label) in self.restarts.iter() {
            let enters = match label {
                Label::Entry(i) => self.instances.get(i).is_some_and(|b| b.kind == BodyKind::State),
                Label::Start(StartLabel::Main | StartLabel::Abort | StartLabel::Exit) => true,
                _ => false,
            };
            if !enters || !defined.contains(&label) {
                errors.push(VerifyError::new(
                    Where::Lir(None),
                    format!("a restart goes to {label}, which isn't a state, the start, the abort state or the end"),
                ));
            }
        }
        for (id, body) in self.instances.iter_enumerated() {
            let fail = |what: &str| VerifyError::new(Where::Lir(Some(id)), what);
            // Only a sub has a return address and value: a state is never called.
            if body.frame.header.is_some() != (body.kind == BodyKind::Sub) {
                errors.push(fail("only a sub's frame has a call header"));
            }
            if body.items.first() != Some(&Item::Label(Label::Entry(id))) {
                errors.push(fail("doesn't start with its entry label"));
            }
            // The next body follows in memory, so running off the end would run into it. `BAILOUT`
            // doesn't return past its code.
            let mut code = body.items.iter().rev().filter(|item| !matches!(item, Item::Label(_)));
            let ends = match (code.next(), code.next()) {
                (Some(Item::Insn { op, .. }), _) => matches!(op, Op::Tcf | Op::Return),
                (Some(Item::Data(_)), Some(Item::Insn { op, operand, .. })) => {
                    *op == Op::Tc && *operand == Operand::Runtime(agc::runtime::Symbol::Bailout)
                }
                _ => false,
            };
            if !ends {
                errors.push(fail("can run off its end"));
            }
        }
        errors
    }

    /// Whether `operand` is the kind `op` takes, names something that exists, and has as many
    /// words there as `op` reads or writes.
    fn fits(&self, op: Op, operand: &Operand, defined: &HashSet<Label>) -> bool {
        let words: u8 = if op.is_double() { 2 } else { 1 };
        match (op.operand(), operand) {
            (OperandKind::None, Operand::None) => true,
            (OperandKind::Code, Operand::Runtime(s)) => s.kind() == SymbolKind::Code,
            (OperandKind::Erasable | OperandKind::Memory, Operand::Runtime(s)) => s.kind() == SymbolKind::Erasable,
            (OperandKind::Erasable | OperandKind::Memory, Operand::L) => words == 1,
            (OperandKind::Erasable | OperandKind::Memory, Operand::TestWord(n)) => n + words <= TEST_WORDS,
            (OperandKind::Erasable | OperandKind::Memory, Operand::Slot(SlotRef { instance, slot, word })) => self
                .instances
                .get(*instance)
                .and_then(|b| b.frame.words_of(*slot))
                .is_some_and(|has| word + words <= has),
            (OperandKind::Fixed | OperandKind::Memory, Operand::Const(k)) => self.consts.get(*k).is_some_and(|w| match w {
                Words::Single(_) => words == 1,
                Words::Double(_) => words == 2,
            }),
            (OperandKind::Code, Operand::Label(label)) => defined.contains(label),
            (OperandKind::Fixed, Operand::Cadr(label)) => defined.contains(label),
            _ => false,
        }
    }
}

/// Whether `label` starts a save routine.
fn is_save(label: Label) -> bool {
    matches!(label, Label::Save(..) | Label::Start(StartLabel::DoneSave))
}

/// Whether the code before `items`'s end is a save routine: its last label is one, and nothing
/// has left it since.
fn in_save(items: &[Item]) -> bool {
    for item in items.iter().rev() {
        match item {
            Item::Label(label) => return is_save(*label),
            Item::Insn {
                op: Op::Tcf | Op::Return,
                ..
            } => return false,
            Item::Insn { .. } | Item::Data(_) => {}
        }
    }
    false
}

/// The cycles to run each instruction of `items` once, in MCT. For straight-line code that's
/// what running it costs.
#[must_use]
pub fn cost(items: &[Item]) -> u32 {
    items
        .iter()
        .map(|item| match item {
            Item::Insn { op, .. } => op.cost(),
            Item::Label(_) | Item::Data(_) => 0,
        })
        .sum()
}

#[cfg(test)]
mod tests {
    use super::*;

    fn points(n: usize) -> Vec<Label> {
        vec![Label::Start(StartLabel::Exit); n]
    }

    #[test]
    fn the_last_point_takes_phase_127() {
        let table = RestartTable::new(points(RestartTable::MAX_POINTS)).unwrap();
        let phases: Vec<u8> = table.iter().map(|(phase, _)| phase.number()).collect();
        assert_eq!(phases.first(), Some(&3));
        assert_eq!(phases.last(), Some(&127));
        assert!(phases.windows(2).all(|w| w[1] == w[0] + 2));
        let (last, _) = table.iter().last().unwrap();
        assert_eq!(last.word().bits(), 0o1771);
    }

    #[test]
    fn a_point_past_phase_127_is_refused() {
        let err = RestartTable::new(points(RestartTable::MAX_POINTS + 1)).unwrap_err();
        assert_eq!(err, TooManyRestarts { points: 64 });
    }
}
