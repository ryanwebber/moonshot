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
//!
//! Numbers: an `int`, `bool` or `sp` is a word, a `dp` two, upper first. A `dp` in memory always
//! has words that agree in sign (or an upper word of ±0): a `DAS` can leave them disagreeing, so
//! its result goes through the template's `AGREE`. Dividing, comparing and narrowing a `dp` rely
//! on it. Changing a number's scale is a shift, done with `MP` by a power of two: a shift right
//! drops bits towards zero, as semantics 3.1 says, and one left drops the bits that don't fit.

use std::collections::{HashMap, HashSet};

use agc::{
    Op, Word,
    arith::{self, Precision, Scale, Words, machine::negate},
    runtime::Symbol,
};
use syntax::{
    Span,
    index::{Idx, IndexVec},
};

use crate::{
    alarm::{ANALYSIS_WRONG, Check},
    analysis::ranges::{Facts, Point},
    hir::{ArithOp, CmpOp, Guard},
    lir::{
        CallHeader, ConstId, Frame, FrameSlot, FrameSlotInfo, InstanceId, Item, Label, Lir, LirBody, Operand, SlotRef, SlotUse,
        StartLabel,
    },
    mir::{
        self, AsmOperand, BlockId, Body, BodyId, BodyKind, Cond, Const, Mir, Place, Rvalue, SlotId, SlotKind, Stmt, Terminator,
    },
    types::{OptionLayout, Ty, TyId, Types},
};

/// With `verify`, what range analysis removed is compiled anyway, raising
/// [`alarm::ANALYSIS_WRONG`](crate::alarm::ANALYSIS_WRONG) where the analysis was wrong (see
/// `Lowerer::verify`).
#[must_use]
pub fn lower(mir: &Mir, types: &Types, facts: &Facts, verify: bool) -> Lir {
    let mut pool = Pool::default();
    // One instance per body, until phase 4 gives subs one per context.
    let instance_of: IndexVec<BodyId, InstanceId> = mir.bodies.ids().map(|b| InstanceId::new(b.index())).collect();
    // The restart points, each with its phase, the next after the one before: `SYSMAIN`, then
    // each state's entry and the points after its yields, in body and block order, and last
    // `SYSEXIT`, where a restart after `done` goes.
    let states: Vec<BodyId> = mir.bodies.ids().filter(|&b| mir.bodies[b].kind == BodyKind::State).collect();
    let restarts: Vec<Label> = std::iter::once(Label::Start(StartLabel::Main))
        .chain(states.iter().flat_map(|&b| {
            let instance = instance_of[b];
            let resumes = mir.bodies[b].yields().filter(move |&block| facts.live(b, block));
            std::iter::once(Label::Entry(instance)).chain(resumes.map(move |block| Label::Resume(instance, block)))
        }))
        .chain(std::iter::once(Label::Start(StartLabel::Exit)))
        .collect();
    let ended = Lir::phase_word(restarts.len() - 1);
    let committed: IndexVec<BodyId, Vec<SlotId>> = mir.bodies.iter().map(committed_values).collect();
    // The states something commits into: a `goto`'s target, and main when the start commits it.
    let mut entered: HashSet<BodyId> = mir.bodies[mir.main].init.map(|_| mir.main).into_iter().collect();
    for body in mir.bodies.iter() {
        for block in body.blocks.iter() {
            if let Terminator::GotoState { state, .. } = block.term {
                entered.insert(state);
            }
        }
    }
    let program = Program {
        instance_of: &instance_of,
        committed: &committed,
        entered,
        phases: restarts
            .iter()
            .enumerate()
            .map(|(i, &label)| (label, Lir::phase_word(i)))
            .collect(),
    };
    let instances = mir
        .bodies
        .iter_enumerated()
        .map(|(id, body)| {
            let (items, scratch) = lower_body(mir, types, facts, verify, &program, id, &mut pool);
            LirBody {
                body: id,
                kind: body.kind,
                name: body.name,
                frame: frame(body, types, scratch, committed[id].clone()),
                items,
                span: body.span,
            }
        })
        .collect();

    // The job starts by entering main, as a `goto` would, but without a commit when there's
    // nothing to commit: until a commit changes the phase, a restart starts the job again at
    // `SYSMAIN`, which enters main afresh just the same.
    let main = mir.main;
    let mut start = vec![Item::Label(Label::Start(StartLabel::Main))];
    if let Some(init) = mir.bodies[main].init {
        start.push(insn(Op::Tc, Operand::Label(Label::Entry(instance_of[init])), None));
        start.extend(commit(Label::Commit(instance_of[main]), None));
    }
    start.push(insn(Op::Tcf, Operand::Label(Label::Entry(instance_of[main])), None));
    // `done` commits the phase whose restart point is `SYSEXIT`: the job is gone, and a restart
    // ends the program again rather than running the job. (With more than one job, phase 4 will
    // make it phase 0, which ends the group, and `ENDOFJOB`.)
    start.push(Item::Label(Label::Start(StartLabel::Done)));
    start.extend(commit(Label::Start(StartLabel::DoneCommit), None));
    start.extend([
        Item::Label(Label::Start(StartLabel::Exit)),
        insn(Op::Tc, Operand::Runtime(Symbol::Exit), None),
        Item::Label(Label::Start(StartLabel::DoneCommit)),
        insn(Op::Tc, Operand::Runtime(Symbol::Phschngx), None),
        Item::Data(ended),
        insn(Op::Tcf, Operand::Runtime(Symbol::Swreturn), None),
    ]);
    Lir {
        main: instance_of[main],
        instances,
        start,
        restarts,
        consts: pool.consts,
    }
}

/// The job's restart group.
const GROUP: u16 = 1;

/// A journaled commit through `COMMIT` (docs/runtime.md section 4), once staging is done: the
/// runtime marks the commit pending, runs `routine`, and clears it, and a restart in the
/// middle runs the routine again.
fn commit(routine: Label, span: Option<Span>) -> [Item; 5] {
    [
        insn(Op::Inhint, Operand::None, span),
        insn(Op::Caf, Operand::Cadr(routine), span),
        insn(Op::Tc, Operand::Runtime(Symbol::Commit), span),
        Item::Data(Word::from_bits(GROUP)),
        insn(Op::Relint, Operand::None, span),
    ]
}

/// Copies `words` words from `from` to `to`, a word at a time.
fn copy_words(from: SlotRef, to: SlotRef, words: u8, span: Option<Span>) -> Vec<Item> {
    (0..words)
        .flat_map(|word| {
            [
                insn(Op::Ca, Operand::Slot(SlotRef { word, ..from }), span),
                insn(Op::Ts, Operand::Slot(SlotRef { word, ..to }), span),
            ]
        })
        .collect()
}

fn insn(op: Op, operand: Operand, span: Option<Span>) -> Item {
    Item::Insn { op, operand, span }
}

/// What lowering a body needs to know of the others.
struct Program<'a> {
    instance_of: &'a IndexVec<BodyId, InstanceId>,
    /// Each state's values that have a committed copy.
    committed: &'a IndexVec<BodyId, Vec<SlotId>>,
    /// Each restart point's phase word, which the commit routine before it changes to.
    phases: HashMap<Label, Word>,
    /// The states with a commit routine: those something commits into.
    entered: HashSet<BodyId>,
}

/// The values a state's body assigns, which need a committed copy beside the working one
/// (semantics 6.1): a restart goes back to the values the last commit made. Those `promote`
/// made, and deadlines, are always assigned.
fn committed_values(body: &Body) -> Vec<SlotId> {
    if body.kind != BodyKind::State {
        return Vec::new();
    }
    let written = body.written();
    body.all_values().filter(|v| written.contains(v)).collect()
}

/// The frame's parts, each as big as its type, and the scratch words its code uses.
fn frame(body: &Body, types: &Types, scratch: u8, committed: Vec<SlotId>) -> Frame {
    let words = |ty: TyId| u8::try_from(types.words(ty)).expect("a type is a few words");
    let header = matches!(body.kind, BodyKind::Sub | BodyKind::Init).then(|| CallHeader {
        ret_words: words(body.ret),
    });
    let slots = body
        .slots
        .iter()
        .map(|decl| FrameSlotInfo {
            words: words(decl.ty),
            what: match decl.kind {
                SlotKind::Param(name) => SlotUse::Param(name),
                SlotKind::Local(name) | SlotKind::Var(name) => SlotUse::Local(name),
                SlotKind::Temp => SlotUse::Temp,
                SlotKind::Value(origin) => SlotUse::Value(origin),
            },
        })
        .collect();
    Frame {
        header,
        slots,
        scratch,
        committed,
    }
}

/// The constant pool: each distinct word or pair of words once.
#[derive(Default)]
struct Pool {
    consts: IndexVec<ConstId, Words>,
    index: HashMap<Words, ConstId>,
}

impl Pool {
    fn get(&mut self, words: Words) -> Operand {
        let k = *self.index.entry(words).or_insert_with(|| self.consts.push(words));
        Operand::Const(k)
    }
}

struct Lowerer<'a> {
    mir: &'a Mir,
    types: &'a Types,
    facts: &'a Facts,
    /// Verification mode: a check range analysis removed is kept, and fails with
    /// `ANALYSIS_WRONG` instead of its own code (`claimed`); a branch it decided is kept, and
    /// its other edge goes through a trap that raises `ANALYSIS_WRONG` (`decided`, `traps`).
    verify: bool,
    /// The checks of the statement being lowered that range analysis removed, in verification
    /// mode.
    claimed: Vec<Check>,
    /// Where the branch being lowered always goes, by range analysis, in verification mode.
    decided: Option<BlockId>,
    /// The traps on the edges `decided` says aren't taken: each one's label, and where the edge
    /// goes.
    traps: Vec<(Label, BlockId, Span)>,
    id: BodyId,
    body: &'a Body,
    program: &'a Program<'a>,
    instance_of: &'a IndexVec<BodyId, InstanceId>,
    instance: InstanceId,
    items: Vec<Item>,
    pool: &'a mut Pool,
    /// The next local label's number.
    locals: u32,
    /// The most scratch words a statement uses.
    scratch: u8,
    /// The block being lowered.
    block: BlockId,
    /// The blocks lowered so far that end in a `yield`, whose commit routines go after the code.
    yields: Vec<BlockId>,
}

/// The scratch words a division uses: the dividend's two, then the divisor's, then
/// the divisor's magnitude less one, for the guard.
const DIVIDEND: u8 = 0;
const DIVISOR: u8 = 2;
const BOUND: u8 = 3;

/// The tests before a `DV` that range analysis proved can't fail.
#[derive(Clone, Copy)]
struct Tests {
    /// The divisor is never ±0.
    nonzero: bool,
    /// The quotient always fits.
    fits: bool,
}

/// Whether converting a `from` to an `into` can lose bits off the top: only a shift left can.
fn narrows(from: arith::Ty, into: arith::Ty) -> bool {
    into.scale.exponent() < from.scale.exponent()
}

fn lower_body(
    mir: &Mir,
    types: &Types,
    facts: &Facts,
    verify: bool,
    program: &Program<'_>,
    id: BodyId,
    pool: &mut Pool,
) -> (Vec<Item>, u8) {
    let instance_of = program.instance_of;
    let body = &mir.bodies[id];
    let instance = instance_of[id];
    let mut l = Lowerer {
        mir,
        types,
        facts,
        verify,
        claimed: Vec::new(),
        decided: None,
        traps: Vec::new(),
        id,
        body,
        program,
        instance_of,
        instance,
        items: vec![Item::Label(Label::Entry(instance))],
        pool,
        locals: 0,
        scratch: 0,
        block: BlockId::new(0),
        yields: Vec::new(),
    };
    // A sub's or initialiser's prologue keeps its return address. A state is never called, so has
    // none.
    if matches!(body.kind, BodyKind::Sub | BodyKind::Init) {
        l.emit(Op::Qxch, l.frame(FrameSlot::ReturnAddress), body.span);
    }
    // A state's entry, from a `goto` or a restart, starts its working copies at the committed
    // values. What a yield keeps is set before the yield, so isn't needed yet.
    let declared: Vec<SlotId> = body.values().collect();
    let entering: Vec<SlotId> = program.committed[id]
        .iter()
        .copied()
        .filter(|v| declared.contains(v))
        .collect();
    l.copy_values(&entering, FrameSlot::Committed, FrameSlot::Mir, body.span);

    let order: Vec<BlockId> = body.blocks.ids().filter(|&b| facts.live(id, b)).collect();
    for (i, &block) in order.iter().enumerate() {
        let next = order.get(i + 1).copied();
        l.block = block;
        l.items.push(Item::Label(l.block_label(block)));
        let b = &body.blocks[block];
        for (s, stmt) in b.stmts.iter().enumerate() {
            l.stmt(stmt, Point { block, stmt: s });
        }
        match facts.decided(id, block) {
            Some(target) if !verify => l.jump(target, next, b.term.span()),
            decided => {
                l.decided = decided;
                l.term(&b.term, next);
                l.decided = None;
            }
        }
    }
    // A trap records the analysis's mistake, then goes where the edge went: under `continue` the
    // program goes on as it would without the analysis. A block the analysis found no path to
    // isn't compiled, so an edge to one ends the program instead.
    for (label, target, span) in std::mem::take(&mut l.traps) {
        l.place(label);
        l.emit(Op::Tc, Operand::Runtime(Symbol::Chkfail), span);
        l.items.push(Item::Data(Word::from_bits(ANALYSIS_WRONG)));
        let to = if facts.live(id, target) {
            l.block_label(target)
        } else {
            Label::Start(StartLabel::Exit)
        };
        l.emit(Op::Tcf, Operand::Label(to), span);
    }

    if program.entered.contains(&id) {
        l.commit_routine();
    }
    for block in std::mem::take(&mut l.yields) {
        l.yield_commit_routine(block);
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
    (l.items, l.scratch)
}

/// `operand`, `word` words further on: the other word of a `dp`.
fn at(operand: &Operand, word: u8) -> Operand {
    match *operand {
        Operand::Slot(slot) => Operand::Slot(SlotRef {
            word: slot.word + word,
            ..slot
        }),
        Operand::TestWord(n) => Operand::TestWord(n + word),
        _ => unreachable!("only memory has a next word"),
    }
}

/// A constant's words: `false` is +0 and `true` is +1, and `None` the word its payload doesn't
/// use.
fn const_words(c: Const, types: &Types) -> Words {
    match c {
        Const::Bool(b) => Words::Single(Word::from_bits(u16::from(b))),
        Const::Num(n) => n.words(),
        Const::Enum(_, v) => Words::Single(Word::from_bits(
            u16::try_from(v.index()).expect("an enum has fewer than 2^15 variants"),
        )),
        Const::None(payload) => match types.option_layout(payload) {
            OptionLayout::Niche { none } => Words::Single(Word::from_bits(none)),
            OptionLayout::Tagged { .. } => unreachable!("compiler bug: a tagged `None` constant"),
        },
    }
}

impl Lowerer<'_> {
    fn emit(&mut self, op: Op, operand: Operand, span: Span) {
        self.items.push(insn(op, operand, Some(span)));
    }

    fn frame(&self, slot: FrameSlot) -> Operand {
        Operand::Slot(SlotRef {
            instance: self.instance,
            slot,
            word: 0,
        })
    }

    fn slot(&self, slot: SlotId) -> Operand {
        self.frame(FrameSlot::Mir(slot))
    }

    /// Scratch word `word` of this body's frame, which then has at least `words` of them.
    fn scratch(&mut self, word: u8, words: u8) -> Operand {
        self.scratch = self.scratch.max(words);
        Operand::Slot(SlotRef {
            instance: self.instance,
            slot: FrameSlot::Scratch,
            word,
        })
    }

    fn block_label(&self, block: BlockId) -> Label {
        Label::Block(self.instance, block)
    }

    /// A new label inside a statement's code.
    fn local(&mut self) -> Label {
        self.locals += 1;
        Label::Local(self.instance, self.locals - 1)
    }

    fn place(&mut self, label: Label) {
        self.items.push(Item::Label(label));
    }

    fn ty(&self, op: &mir::Operand) -> Ty {
        match op {
            mir::Operand::Slot(s) => self.types.get(self.body.slots[*s].ty),
            mir::Operand::Part(p) => self.types.get(p.ty),
            mir::Operand::Const(c) => c.ty(),
        }
    }

    /// The number type of `op`. The MIR verifier has checked it is a number.
    fn num(&self, op: &mir::Operand) -> arith::Ty {
        self.ty(op).num().expect("compiler bug: not a number")
    }

    /// How many words `op` has.
    fn words(&self, op: &mir::Operand) -> u32 {
        match op {
            mir::Operand::Slot(s) => self.types.words(self.body.slots[*s].ty),
            mir::Operand::Part(p) => self.types.words(p.ty),
            mir::Operand::Const(c) => match c.ty() {
                Ty::Num(n) => n.words(),
                _ => 1,
            },
        }
    }

    fn is_double(&self, op: &mir::Operand) -> bool {
        self.words(op) == 2
    }

    /// The first word of `op`, which is in memory: a slot or a part of one.
    fn memory(&self, op: &mir::Operand) -> Operand {
        match op {
            mir::Operand::Slot(s) => self.slot(*s),
            mir::Operand::Part(p) => at(&self.slot(p.slot), p.word),
            mir::Operand::Const(c) => unreachable!("compiler bug: {c:?} isn't in memory"),
        }
    }

    fn word_const(&mut self, word: Word) -> Operand {
        self.pool.get(Words::Single(word))
    }

    /// The constant 2^n, for a shift of n bits by `MP`.
    fn power_of_two(&mut self, n: i32) -> Operand {
        assert!((0..14).contains(&n), "compiler bug: 2^{n} isn't a positive word");
        self.word_const(Word::from_bits(1 << n))
    }

    fn zero(&mut self) -> Operand {
        self.word_const(Word::PLUS_ZERO)
    }

    /// Word `word` of `op`, for a single-word instruction: a word of its slot, or a constant.
    fn word(&mut self, op: &mir::Operand, word: u8) -> Operand {
        match op {
            mir::Operand::Slot(_) | mir::Operand::Part(_) => at(&self.memory(op), word),
            mir::Operand::Const(c) => match (const_words(*c, self.types), word) {
                (Words::Single(w), 0) => self.word_const(w),
                (Words::Double(d), 0) => self.word_const(d.hi),
                (Words::Double(d), 1) => self.word_const(d.lo),
                _ => unreachable!("compiler bug: {c:?} has no word {word}"),
            },
        }
    }

    /// The two words of a `dp`, for a double-word instruction.
    fn pair(&mut self, op: &mir::Operand) -> Operand {
        match op {
            mir::Operand::Slot(_) | mir::Operand::Part(_) => self.memory(op),
            mir::Operand::Const(c) => self.pool.get(const_words(*c, self.types)),
        }
    }

    /// Loads a word into A: `CAF` from the constant pool, or `CAE` from erasable.
    fn load_word(&mut self, word: Operand, span: Span) {
        let op = if matches!(word, Operand::Const(_)) { Op::Caf } else { Op::Cae };
        self.emit(op, word, span);
    }

    /// Loads a one-word operand into A.
    fn load(&mut self, op: &mir::Operand, span: Span) {
        let word = self.word(op, 0);
        self.load_word(word, span);
    }

    /// Loads minus a one-word operand into A: the negated constant, or `CS`.
    fn load_negated(&mut self, op: &mir::Operand, span: Span) {
        match op {
            mir::Operand::Const(c) => {
                let Words::Single(w) = const_words(*c, self.types) else {
                    unreachable!("compiler bug: {c:?} isn't one word")
                };
                let k = self.word_const(negate(w));
                self.emit(Op::Caf, k, span);
            }
            mir::Operand::Slot(_) | mir::Operand::Part(_) => self.emit(Op::Cs, self.memory(op), span),
        }
    }

    /// Subtracts a word from A: `AD` of the negated constant, or `SU`. Subtracting zero leaves A
    /// as it is.
    fn subtract_word(&mut self, word: Operand, span: Span) {
        match word {
            Operand::Const(k) => {
                let Words::Single(w) = self.pool.consts[k] else {
                    unreachable!("compiler bug: a pair isn't a word")
                };
                if w.as_i16() != 0 {
                    let negated = self.word_const(negate(w));
                    self.emit(Op::Ad, negated, span);
                }
            }
            word => self.emit(Op::Su, word, span),
        }
    }

    /// Copies `src` to `dst`: a constant of one word or two, or any number of words in memory.
    fn copy(&mut self, src: &mir::Operand, dst: Operand, span: Span) {
        match src {
            mir::Operand::Const(_) if self.is_double(src) => {
                let pair = self.pair(src);
                self.emit(Op::Dca, pair, span);
                self.emit(Op::Dxch, dst, span);
            }
            mir::Operand::Const(_) => {
                self.load(src, span);
                self.emit(Op::Xch, dst, span);
            }
            mir::Operand::Slot(_) | mir::Operand::Part(_) => {
                let from = self.memory(src);
                self.move_words(&from, &dst, self.words(src), span);
            }
        }
    }

    /// Copies `words` words from `src` to `dst`, both in memory: two at a time with `DCA` and
    /// `DXCH`, and an odd last one with `CAE` and `XCH`.
    fn move_words(&mut self, src: &Operand, dst: &Operand, words: u32, span: Span) {
        let words = u8::try_from(words).expect("a value is a few words");
        for word in (0..words).step_by(2) {
            if word + 1 < words {
                self.emit(Op::Dca, at(src, word), span);
                self.emit(Op::Dxch, at(dst, word), span);
            } else {
                self.emit(Op::Cae, at(src, word), span);
                self.emit(Op::Xch, at(dst, word), span);
            }
        }
    }

    /// Makes the `dp` at `dst` agree in sign, after a `DAS`.
    fn agree(&mut self, dst: &Operand, span: Span) {
        self.emit(Op::Dca, dst.clone(), span);
        self.emit(Op::Tc, Operand::Runtime(Symbol::Agree), span);
        self.emit(Op::Dxch, dst.clone(), span);
    }

    fn stmt(&mut self, stmt: &Stmt, point: Point) {
        match stmt {
            Stmt::Assign { dst, rv, span } => self.assign(*dst, rv, point, *span),
            Stmt::Call { dst, callee, args, span } => {
                let target = self.instance_of[*callee];
                let place = |slot| {
                    Operand::Slot(SlotRef {
                        instance: target,
                        slot,
                        word: 0,
                    })
                };
                for (arg, param) in args.iter().zip(self.mir.bodies[*callee].params()) {
                    self.copy(arg, place(FrameSlot::Mir(param)), *span);
                }
                self.emit(Op::Tc, Operand::Label(Label::Entry(target)), *span);
                if let Some(dst) = dst {
                    // The callee's return value slot is overwritten by its next call.
                    let rv = place(FrameSlot::ReturnValue);
                    let words = self.words(&mir::Operand::Slot(*dst));
                    self.move_words(&rv, &self.slot(*dst), words, *span);
                }
            }
            Stmt::Asm { op, operand, span, .. } => {
                let operand = match operand {
                    AsmOperand::None => Operand::None,
                    AsmOperand::Runtime(symbol) => Operand::Runtime(*symbol),
                    AsmOperand::Slot(s) => self.slot(*s),
                };
                self.emit(*op, operand, *span);
            }
            Stmt::SetRaw { slot, value, span } => self.copy(value, Operand::TestWord(*slot), *span),
            Stmt::Fail { check, span } => self.fail(*check, *span),
            Stmt::Alarm { code, span } => {
                // `ALARM` records the code after the call and returns past it.
                self.emit(Op::Tc, Operand::Runtime(Symbol::Alarm), *span);
                self.items.push(Item::Data(Word::from_bits(code.get())));
            }
        }
    }

    /// `dst = rv`. A check the range analysis proved can't fail at `point` lowers as the code
    /// without it: the `Wrap` add, no guard on a conversion, no test before `DV`. In
    /// verification mode it's kept, and claimed: its failure raises `ANALYSIS_WRONG`.
    fn assign(&mut self, dst: Place, rv: &Rvalue, point: Point, span: Span) {
        let to = self.memory(&dst.operand());
        let (facts, id, verify) = (self.facts, self.id, self.verify);
        let removed = |check| facts.removed(id, point, check);
        if verify {
            self.claimed = Check::BUILTIN.into_iter().filter(|&c| removed(c)).collect();
        }
        let proven = |check| !verify && removed(check);
        match rv {
            Rvalue::Use(value) => self.copy(value, to, span),
            Rvalue::Now => {
                self.emit(Op::Tc, Operand::Runtime(Symbol::Clocknow), span);
                self.emit(Op::Dxch, to, span);
            }
            Rvalue::Neg(value) if self.is_double(value) => {
                let pair = self.pair(value);
                self.emit(Op::Dcs, pair, span);
                self.emit(Op::Dxch, to, span);
            }
            Rvalue::Neg(value) => {
                self.load_negated(value, span);
                self.emit(Op::Xch, to, span);
            }
            Rvalue::Abs(mir::Operand::Const(Const::Num(n))) => {
                self.copy(&mir::Operand::Const(Const::Num(n.abs())), to, span);
            }
            Rvalue::Abs(value) => self.abs(value, &to, span),
            Rvalue::Binary { op, mode, l, r } => {
                let guard = mode.guard().filter(|_| !proven(Check::Overflow));
                match (self.is_double(l), guard) {
                    (false, None) if mode.guard().is_some() => self.add_fitting(*op, l, r, &to, span),
                    (false, None) => self.add(dst, *op, l, r, span),
                    (false, Some(guard)) => self.add_guarded(*op, l, r, guard, &to, span),
                    (true, guard) => self.add_double(dst, *op, l, r, guard, span),
                }
            }
            Rvalue::Mul { l, r } => self.mul(l, r, &to, span),
            Rvalue::Div { l, r, guard } => {
                let quotient = self.ty(&dst.operand()).num().expect("a quotient is a number");
                let proven = Tests {
                    nonzero: proven(Check::DivideByZero),
                    fits: proven(Check::Quotient),
                };
                self.div(l, r, quotient, *guard, proven, &to, span);
            }
            Rvalue::Convert { value, guard } => {
                let into = self.ty(&dst.operand()).num().expect("a conversion makes a number");
                let guard = guard.filter(|_| !proven(Check::Narrowing));
                self.convert_guarded(value, into, guard, &to, span);
            }
        }
        self.claimed.clear();
    }

    /// Records a failed check: `TC CHKFAIL` and its alarm code, or `ANALYSIS_WRONG` for a check
    /// range analysis removed (`claimed`). Under the continue policy `CHKFAIL` returns past the
    /// code, so what follows runs.
    fn fail(&mut self, check: Check, span: Span) {
        let code = if self.claimed.contains(&check) {
            ANALYSIS_WRONG
        } else {
            check.code()
        };
        self.emit(Op::Tc, Operand::Runtime(Symbol::Chkfail), span);
        self.items.push(Item::Data(Word::from_bits(code)));
    }

    /// For a result that doesn't fit, with its sign in A (or in L when A is ±0): puts the largest
    /// value of that sign in `dst`, one word or two, and records `check`'s failure if it's
    /// checked, or claimed by range analysis in verification mode. The saturated value goes in
    /// first, so under continue it's the result.
    fn limit(&mut self, guard: Guard, check: Check, dst: &Operand, double: bool, span: Span) {
        self.emit(Op::Tc, Operand::Runtime(Symbol::Limit), span);
        self.emit(if double { Op::Dxch } else { Op::Xch }, dst.clone(), span);
        if guard == Guard::Checked || self.claimed.contains(&check) {
            self.fail(check, span);
        }
    }

    /// `dst = l + r` or `dst = l - r`, one word each, guarded. `TS` skips on overflow, and leaves
    /// ±1 in A with the sum's sign.
    fn add_guarded(&mut self, op: ArithOp, l: &mir::Operand, r: &mir::Operand, guard: Guard, dst: &Operand, span: Span) {
        let fits = self.local();
        self.load(l, span);
        let r = self.word(r, 0);
        match op {
            ArithOp::Add => self.emit(Op::Ad, r, span),
            ArithOp::Sub => self.subtract_word(r, span),
        }
        self.emit(Op::Ts, dst.clone(), span);
        self.emit(Op::Tcf, Operand::Label(fits), span);
        self.limit(guard, Check::Overflow, dst, false, span);
        self.place(fits);
    }

    /// `dst = l + r` or `dst = l - r`, one word each, proved to fit: `add_guarded` without the
    /// skip `TS` takes on overflow.
    fn add_fitting(&mut self, op: ArithOp, l: &mir::Operand, r: &mir::Operand, dst: &Operand, span: Span) {
        self.load(l, span);
        let r = self.word(r, 0);
        match op {
            ArithOp::Add => self.emit(Op::Ad, r, span),
            ArithOp::Sub => self.subtract_word(r, span),
        }
        self.emit(Op::Ts, dst.clone(), span);
    }

    /// `dst = l + r` or `dst = l - r`, one word each, wrapping. `ADS` adds A into memory, so one
    /// operand goes into `dst` and the other, negated for `-`, is added to it.
    fn add(&mut self, dst: Place, op: ArithOp, l: &mir::Operand, r: &mir::Operand, span: Span) {
        let dst_op = dst.operand();
        match op {
            ArithOp::Add if *l == dst_op => self.load(r, span),
            ArithOp::Add if *r == dst_op => self.load(l, span),
            ArithOp::Sub if *l == dst_op => self.load_negated(r, span),
            ArithOp::Add => {
                self.load(r, span);
                self.emit(Op::Xch, self.memory(&dst_op), span);
                self.load(l, span);
            }
            ArithOp::Sub => {
                // `dst` may be `r`: put minus `r` in it first, then add `l`.
                self.load_negated(r, span);
                self.emit(Op::Xch, self.memory(&dst_op), span);
                self.load(l, span);
            }
        }
        self.emit(Op::Ads, self.memory(&dst_op), span);
    }

    /// `dst = l + r` or `dst = l - r` on `dp`s: the same as `add`, with `DAS`. It leaves ±1 in A
    /// on overflow, with the sum's sign, and +0 otherwise; with a guard, an overflow saturates.
    fn add_double(&mut self, dst: Place, op: ArithOp, l: &mir::Operand, r: &mir::Operand, guard: Option<Guard>, span: Span) {
        let dst_op = dst.operand();
        let to = self.memory(&dst_op);
        let load = match op {
            ArithOp::Add => Op::Dca,
            ArithOp::Sub => Op::Dcs,
        };
        if *l == dst_op {
            let pair = self.pair(r);
            self.emit(load, pair, span);
        } else if *r == dst_op && op == ArithOp::Add {
            let pair = self.pair(l);
            self.emit(Op::Dca, pair, span);
        } else {
            // `dst` may be `r`: put `r` or minus `r` in it first, then add `l`.
            let pair = self.pair(r);
            self.emit(load, pair, span);
            self.emit(Op::Dxch, to.clone(), span);
            let pair = self.pair(l);
            self.emit(Op::Dca, pair, span);
        }
        self.emit(Op::Das, to.clone(), span);
        if let Some(guard) = guard {
            // The largest value's words agree, so it can go through `AGREE` too.
            let fits = self.local();
            self.emit(Op::Bzf, Operand::Label(fits), span);
            self.limit(guard, Check::Overflow, &to, true, span);
            self.place(fits);
        }
        self.agree(&to, span);
    }

    /// `abs(value)`. `CCS` takes |value| − 1 (or +0) into A and skips by its sign; a `dp` with an
    /// upper word of ±0 has the lower word's sign. A word `CCS` skips to can't be `EXTEND`ed.
    fn abs(&mut self, value: &mir::Operand, dst: &Operand, span: Span) {
        let positive = self.local();
        let done = self.local();
        if !self.is_double(value) {
            // > 0 and < 0 add the one back; ±0 is +0.
            let word = self.word(value, 0);
            self.emit(Op::Ccs, word, span);
            self.emit(Op::Tcf, Operand::Label(positive), span);
            self.emit(Op::Tcf, Operand::Label(done), span);
            self.place(positive);
            let one = self.word_const(Word::from_bits(1));
            self.emit(Op::Ad, one, span);
            self.place(done);
            self.emit(Op::Xch, dst.clone(), span);
            return;
        }
        let lower = self.local();
        let negative = self.local();
        let (hi, lo, pair) = (self.word(value, 0), self.word(value, 1), self.pair(value));
        self.emit(Op::Ccs, hi, span);
        self.emit(Op::Tcf, Operand::Label(positive), span);
        self.emit(Op::Tcf, Operand::Label(lower), span);
        self.emit(Op::Tcf, Operand::Label(negative), span);
        self.place(lower);
        self.emit(Op::Ccs, lo, span);
        self.emit(Op::Tcf, Operand::Label(positive), span);
        self.emit(Op::Tcf, Operand::Label(positive), span);
        self.emit(Op::Tcf, Operand::Label(negative), span);
        self.place(positive);
        self.emit(Op::Dca, pair.clone(), span);
        self.emit(Op::Tcf, Operand::Label(done), span);
        self.place(negative);
        self.emit(Op::Dcs, pair, span);
        self.place(done);
        self.emit(Op::Dxch, dst.clone(), span);
    }

    /// The exact product of two `sp`s, or a `dp` times an `sp` to a `dp`'s resolution. `MP`
    /// gives an `sp` × `sp` product as two words. For a `dp`, the upper word of the lower word's
    /// product is added to the upper word's product with `DAS`: its words agree with it, so the
    /// sum does too. The lower word goes first, so `dst` may be the `dp`.
    fn mul(&mut self, l: &mir::Operand, r: &mir::Operand, dst: &Operand, span: Span) {
        let (wide, sp) = if self.is_double(r) { (r, l) } else { (l, r) };
        let factor = self.word(sp, 0);
        if !self.is_double(wide) {
            self.load(wide, span);
            self.emit(Op::Mp, factor, span);
            self.emit(Op::Dxch, dst.clone(), span);
            return;
        }
        let (hi, lo) = (self.word(wide, 0), self.word(wide, 1));
        self.load_word(lo, span);
        self.emit(Op::Mp, factor.clone(), span);
        self.emit(Op::Xch, at(dst, 1), span);
        let zero = self.zero();
        self.emit(Op::Caf, zero, span);
        if hi == *dst {
            self.emit(Op::Xch, dst.clone(), span);
        } else {
            self.emit(Op::Ts, dst.clone(), span);
            self.load_word(hi, span);
        }
        self.emit(Op::Mp, factor, span);
        self.emit(Op::Das, dst.clone(), span);
    }

    /// `l / r` to an `sp` at `quotient`'s scale. `DV` divides two words by one, so the dividend
    /// goes to the `dp` scale that makes the quotient's: `B(q + b)` over a divisor at `Bb`.
    ///
    /// `DV` gives nonsense for a divisor of ±0 or a quotient that doesn't fit, so both are tested
    /// first, and a quotient that wouldn't fit saturates with `guard`. With agreeing words, the
    /// quotient fits when the dividend's upper word is smaller than the divisor in magnitude:
    /// `CCS` gives both magnitudes less one. A dividend that doesn't fit its `dp` is too large
    /// too, and the conversion jumps out with the bits it shifted out in A.
    ///
    /// A test `proven` unnecessary is left out: with both, it's the conversion and `DV`.
    #[expect(clippy::too_many_arguments, reason = "the parts of one division")]
    fn div(
        &mut self,
        l: &mir::Operand,
        r: &mir::Operand,
        quotient: arith::Ty,
        guard: Guard,
        proven: Tests,
        dst: &Operand,
        span: Span,
    ) {
        let done = self.local();
        // `DV` takes its divisor from erasable. `bound` is |divisor| − 1, when it's tested.
        let (divisor, bound) = match r {
            mir::Operand::Const(Const::Num(d)) if d.is_zero() => return self.by_zero(l, guard, dst, span),
            mir::Operand::Const(Const::Num(d)) => {
                let scratch = self.scratch(DIVISOR, DIVISOR + 1);
                self.load(r, span);
                self.emit(Op::Ts, scratch.clone(), span);
                let magnitude = u16::try_from(d.units().unsigned_abs()).expect("an sp is a word");
                let bound = (!proven.fits).then(|| self.word_const(Word::from_bits(magnitude - 1)));
                (scratch, bound)
            }
            mir::Operand::Const(Const::Bool(_) | Const::Enum(..) | Const::None(_)) => {
                unreachable!("compiler bug: a divisor that isn't a number")
            }
            mir::Operand::Slot(_) | mir::Operand::Part(_) => {
                // `CCS` gives |divisor| − 1 and skips by its sign: ±0 skips once or three times.
                let divisor = self.memory(r);
                let nonzero = self.local();
                if !(proven.nonzero && proven.fits) {
                    self.emit(Op::Ccs, divisor.clone(), span);
                    self.emit(Op::Tcf, Operand::Label(nonzero), span);
                    if proven.nonzero {
                        // ±0 can't happen.
                        self.emit(Op::Tcf, Operand::Label(nonzero), span);
                        self.emit(Op::Tcf, Operand::Label(nonzero), span);
                    } else {
                        let zero = self.local();
                        self.emit(Op::Tcf, Operand::Label(zero), span);
                        self.emit(Op::Tcf, Operand::Label(nonzero), span);
                        self.place(zero);
                        self.by_zero(l, guard, dst, span);
                        self.emit(Op::Tcf, Operand::Label(done), span);
                    }
                    self.place(nonzero);
                }
                let bound = (!proven.fits).then(|| self.scratch(BOUND, BOUND + 1));
                if let Some(bound) = &bound {
                    self.emit(Op::Ts, bound.clone(), span);
                }
                (divisor, bound)
            }
        };

        let scale = quotient.scale.exponent() + self.num(r).scale.exponent();
        let dividend_ty = arith::Ty::dp(Scale::new(scale));
        let dividend = self.scratch(DIVIDEND, DIVISOR);
        // A quotient proved to fit shifts no bits out of the dividend.
        let shifted_out = (bound.is_some() && narrows(self.num(l), dividend_ty)).then(|| self.local());
        self.convert(l, dividend_ty, &dividend, shifted_out, span);
        // `DV` needs words that agree, and so does the guard. An upper word of +0 under a
        // negative lower one counts: see yaAGC's quirk in the channel notes.
        self.emit(Op::Dca, dividend.clone(), span);
        self.emit(Op::Tc, Operand::Runtime(Symbol::Agree), span);
        let Some(bound) = bound else {
            self.emit(Op::Dv, divisor, span);
            self.emit(Op::Xch, dst.clone(), span);
            return self.place(done);
        };
        self.emit(Op::Dxch, dividend.clone(), span);

        let (upper, fits, large) = (self.local(), self.local(), self.local());
        self.emit(Op::Ccs, dividend.clone(), span);
        self.emit(Op::Tcf, Operand::Label(upper), span);
        self.emit(Op::Tcf, Operand::Label(fits), span);
        self.emit(Op::Tcf, Operand::Label(upper), span);
        self.emit(Op::Tcf, Operand::Label(fits), span);
        // It fits if (|divisor| − 1) − (|upper| − 1) > 0.
        self.place(upper);
        self.emit(Op::Ts, Operand::L, span);
        self.load_word(bound, span);
        self.emit(Op::Su, Operand::L, span);
        self.emit(Op::Bzmf, Operand::Label(large), span);
        self.place(fits);
        self.emit(Op::Dca, dividend.clone(), span);
        self.emit(Op::Dv, divisor.clone(), span);
        self.emit(Op::Xch, dst.clone(), span);
        self.emit(Op::Tcf, Operand::Label(done), span);

        // Too large: the quotient's sign is the product's of the upper word (or the bits shifted
        // out of the dividend) and the divisor.
        self.place(large);
        self.emit(Op::Cae, dividend, span);
        if let Some(shifted_out) = shifted_out {
            self.place(shifted_out);
        }
        self.emit(Op::Mp, divisor, span);
        self.limit(guard, Check::Quotient, dst, false, span);
        self.place(done);
    }

    /// The quotient of a division by ±0: the largest with the dividend's sign, + for zero.
    fn by_zero(&mut self, l: &mir::Operand, guard: Guard, dst: &Operand, span: Span) {
        if self.is_double(l) {
            let pair = self.pair(l);
            self.emit(Op::Dca, pair, span);
        } else {
            self.load(l, span);
            self.emit(Op::Ts, Operand::L, span);
        }
        self.limit(guard, Check::DivideByZero, dst, false, span);
    }

    /// `value` converted to `into` in `dst`: with `guard`, a value `into` doesn't hold saturates.
    fn convert_guarded(&mut self, value: &mir::Operand, into: arith::Ty, guard: Option<Guard>, dst: &Operand, span: Span) {
        if let (mir::Operand::Const(Const::Num(n)), Some(Guard::Saturate)) = (value, guard) {
            return self.copy(
                &mir::Operand::Const(Const::Num(n.saturating_convert(into))),
                dst.clone(),
                span,
            );
        }
        let Some(guard) = guard.filter(|_| narrows(self.num(value), into)) else {
            return self.convert(value, into, dst, None, span);
        };
        let (lost, done) = (self.local(), self.local());
        self.convert(value, into, dst, Some(lost), span);
        self.emit(Op::Tcf, Operand::Label(done), span);
        self.place(lost);
        self.limit(guard, Check::Narrowing, dst, into.precision == Precision::Double, span);
        self.place(done);
    }

    /// `value` at `into`'s type and scale in `dst`. The value is the pair (upper, lower) at its
    /// own scale (an `sp`'s lower word is zero), shifted right or left by the difference of
    /// the scales. An `sp` result is the upper word of the shifted pair: with agreeing words,
    /// the lower word only adds bits below it.
    ///
    /// A shift left loses the bits it shifts out of the top. With `lost`, each time A holds some
    /// of them, a nonzero A goes there: it has the value's sign. Without, they're dropped.
    fn convert(&mut self, value: &mir::Operand, into: arith::Ty, dst: &Operand, lost: Option<Label>, span: Span) {
        if let mir::Operand::Const(Const::Num(n)) = value
            && let Ok(n) = n.convert(into)
        {
            // The same truncation the code does.
            return self.copy(&mir::Operand::Const(Const::Num(n)), dst.clone(), span);
        }
        let from = self.num(value);
        let hi = self.word(value, 0);
        let lo = (from.precision == Precision::Double).then(|| self.word(value, 1));
        let shift = i32::from(into.scale.exponent()) - i32::from(from.scale.exponent());
        let to_dp = into.precision == Precision::Double;
        let dst1 = || at(dst, 1);
        match (to_dp, shift) {
            (true, 0) => match lo {
                Some(_) => self.copy(value, dst.clone(), span),
                None => {
                    let zero = self.zero();
                    self.emit(Op::Caf, zero, span);
                    self.emit(Op::Ts, Operand::L, span);
                    self.load_word(hi, span);
                    self.emit(Op::Dxch, dst.clone(), span);
                }
            },
            // Right by 1 to 13: each word's product's upper word is it shifted, and the upper
            // word's lower word is the bits it drops into the lower word.
            (true, m @ 1..=13) => {
                let k = self.power_of_two(14 - m);
                self.load_word(hi, span);
                self.emit(Op::Mp, k.clone(), span);
                self.emit(Op::Dxch, dst.clone(), span);
                if let Some(lo) = lo {
                    self.load_word(lo, span);
                    self.emit(Op::Mp, k, span);
                    self.emit(Op::Ad, dst1(), span);
                    self.emit(Op::Ts, dst1(), span);
                }
            }
            // Right by 14 to 27: the upper word, shifted, is the lower word.
            (true, m @ 14..=27) => {
                self.load_word(hi, span);
                if m > 14 {
                    let k = self.power_of_two(28 - m);
                    self.emit(Op::Mp, k, span);
                }
                self.emit(Op::Xch, Operand::L, span);
                let zero = self.zero();
                self.emit(Op::Caf, zero, span);
                self.emit(Op::Dxch, dst.clone(), span);
            }
            // Left by 1 to 13: the upper word's product's lower word, and the lower word's
            // product's upper word, make the upper word. The upper word's product's upper word
            // is what's shifted out.
            (true, n @ -13..=-1) => {
                let k = self.power_of_two(-n);
                match lo {
                    Some(lo) => {
                        self.load_word(lo, span);
                        self.emit(Op::Mp, k.clone(), span);
                        self.emit(Op::Dxch, dst.clone(), span);
                        self.load_word(hi, span);
                        self.emit(Op::Mp, k, span);
                        self.lost_if_nonzero(lost, span);
                        self.emit(Op::Xch, Operand::L, span);
                        self.emit(Op::Ad, dst.clone(), span);
                        self.emit(Op::Ts, dst.clone(), span);
                    }
                    None => {
                        self.load_word(hi, span);
                        self.emit(Op::Mp, k, span);
                        self.lost_if_nonzero(lost, span);
                        self.emit(Op::Lxch, dst.clone(), span);
                        let zero = self.zero();
                        self.emit(Op::Caf, zero, span);
                        self.emit(Op::Ts, dst1(), span);
                    }
                }
            }
            // Left by 14 to 27: the lower word, shifted, is the upper word.
            (true, n @ -27..=-14) if lo.is_some() => {
                self.load_word(hi, span);
                self.lost_if_nonzero(lost, span);
                self.shifted_lower(lo.expect("a dp has a lower word"), -n - 14, dst, lost, span);
                let zero = self.zero();
                self.emit(Op::Caf, zero, span);
                self.emit(Op::Ts, dst1(), span);
            }
            (false, 0) => {
                self.load_word(hi, span);
                self.emit(Op::Xch, dst.clone(), span);
            }
            (false, m @ 1..=13) => {
                let k = self.power_of_two(14 - m);
                self.load_word(hi, span);
                self.emit(Op::Mp, k, span);
                self.emit(Op::Xch, dst.clone(), span);
            }
            (false, n @ -13..=-1) => {
                let k = self.power_of_two(-n);
                self.load_word(hi, span);
                self.emit(Op::Mp, k.clone(), span);
                self.lost_if_nonzero(lost, span);
                self.emit(Op::Lxch, dst.clone(), span);
                if let Some(lo) = lo {
                    self.load_word(lo, span);
                    self.emit(Op::Mp, k, span);
                    self.emit(Op::Ads, dst.clone(), span);
                }
            }
            (false, n @ -27..=-14) if lo.is_some() => {
                self.load_word(hi, span);
                self.lost_if_nonzero(lost, span);
                self.shifted_lower(lo.expect("a dp has a lower word"), -n - 14, dst, lost, span);
            }
            // Every bit is shifted out, either way: the result is zero, and one shifted left was
            // lost unless it was zero.
            _ => {
                if shift < 0 {
                    self.load_word(hi, span);
                    self.lost_if_nonzero(lost, span);
                    if let Some(lo) = lo {
                        self.load_word(lo, span);
                        self.lost_if_nonzero(lost, span);
                    }
                }
                let zero = self.zero();
                self.emit(Op::Caf, zero, span);
                if to_dp {
                    self.emit(Op::Ts, dst.clone(), span);
                    self.emit(Op::Ts, dst1(), span);
                } else {
                    self.emit(Op::Xch, dst.clone(), span);
                }
            }
        }
    }

    /// With A holding bits a conversion shifts out, goes to `lost` unless they're ±0.
    fn lost_if_nonzero(&mut self, lost: Option<Label>, span: Span) {
        if let Some(lost) = lost {
            let kept = self.local();
            self.emit(Op::Bzf, Operand::Label(kept), span);
            self.emit(Op::Tcf, Operand::Label(lost), span);
            self.place(kept);
        }
    }

    /// Stores `lo` shifted left by `n` (0 to 13) in `dst`, going to `lost` with what's shifted
    /// out, if that's given and nonzero.
    fn shifted_lower(&mut self, lo: Operand, n: i32, dst: &Operand, lost: Option<Label>, span: Span) {
        self.load_word(lo, span);
        if n > 0 {
            let k = self.power_of_two(n);
            self.emit(Op::Mp, k, span);
            self.lost_if_nonzero(lost, span);
            self.emit(Op::Lxch, dst.clone(), span);
        } else {
            self.emit(Op::Xch, dst.clone(), span);
        }
    }

    fn jump(&mut self, target: BlockId, next: Option<BlockId>, span: Span) {
        self.goto(self.block_label(target), next, span);
    }

    /// `TCF label`, unless it's the block that comes next.
    fn goto(&mut self, label: Label, next: Option<BlockId>, span: Span) {
        if next.map(|b| self.block_label(b)) != Some(label) {
            self.emit(Op::Tcf, Operand::Label(label), span);
        }
    }

    /// Where a branch's edge to `to` jumps: the block, or in verification mode, a trap when range
    /// analysis decided the branch goes the other way.
    fn edge(&mut self, to: BlockId, span: Span) -> Label {
        match self.decided {
            Some(decided) if decided != to => {
                let trap = self.local();
                self.traps.push((trap, to, span));
                trap
            }
            _ => self.block_label(to),
        }
    }

    fn term(&mut self, term: &Terminator, next: Option<BlockId>) {
        match term {
            Terminator::Goto { target, span } => self.jump(*target, next, *span),
            Terminator::Branch { cond, then, else_, span } => match cond {
                Cond::Test(op) => {
                    // false is +0: BZF goes to `else_` on it.
                    self.load(op, *span);
                    let (else_, then) = (self.edge(*else_, *span), self.edge(*then, *span));
                    self.emit(Op::Bzf, Operand::Label(else_), *span);
                    self.goto(then, next, *span);
                }
                Cond::Compare { op, l, r } => self.compare(*op, (l, r), *then, *else_, next, *span),
            },
            Terminator::Return { value, span } => {
                if let Some(value) = value {
                    self.copy(value, self.frame(FrameSlot::ReturnValue), *span);
                }
                self.emit(Op::Qxch, self.frame(FrameSlot::ReturnAddress), *span);
                self.emit(Op::Return, Operand::None, *span);
            }
            Terminator::Done { span } => {
                self.place(Label::Checkpoint(self.instance, self.block));
                self.emit(Op::Tcf, Operand::Label(Label::Start(StartLabel::Done)), *span);
            }
            Terminator::GotoState { state, args, span } => {
                // The arguments, evaluated in this state, go to the initialisers' parameters;
                // the initialisers stage the new values; the commit makes them the state's.
                self.place(Label::Checkpoint(self.instance, self.block));
                let target = &self.mir.bodies[*state];
                if let Some(init) = target.init {
                    let instance = self.instance_of[init];
                    for (arg, param) in args.iter().zip(self.mir.bodies[init].params()) {
                        let to = Operand::Slot(SlotRef {
                            instance,
                            slot: FrameSlot::Mir(param),
                            word: 0,
                        });
                        self.copy(arg, to, *span);
                    }
                    self.emit(Op::Tc, Operand::Label(Label::Entry(instance)), *span);
                }
                let entry = self.instance_of[*state];
                self.items.extend(commit(Label::Commit(entry), Some(*span)));
                self.emit(Op::Tcf, Operand::Label(Label::Entry(entry)), *span);
            }
            Terminator::Yield { wait, next: to, span } => {
                // A checkpoint: a commit of everything the state keeps, then the point a
                // restart resumes at, which the normal path runs through too. Each goes on with
                // the committed values (the same as the working ones, normally), then waits:
                // gives way to a job of higher priority, if one is waiting, or sleeps until the
                // deadline. After a restart, the deadline is the committed one: the wait is
                // armed again against it, not from the restart.
                let block = self.block;
                self.place(Label::Checkpoint(self.instance, block));
                self.yields.push(block);
                self.items
                    .extend(commit(Label::YieldCommit(self.instance, block), Some(*span)));
                self.place(Label::Resume(self.instance, block));
                let committed = self.program.committed[self.id].clone();
                self.copy_values(&committed, FrameSlot::Committed, FrameSlot::Mir, *span);
                match wait {
                    // `CCS` of +0 (no job waiting) skips the `TC`; `NEWJOB` is never negative.
                    None => {
                        self.emit(Op::Ccs, Operand::Runtime(Symbol::Newjob), *span);
                        self.emit(Op::Tc, Operand::Runtime(Symbol::Chang1), *span);
                    }
                    Some(deadline) => {
                        self.emit(Op::Dca, self.slot(*deadline), *span);
                        self.emit(Op::Tc, Operand::Runtime(Symbol::Sleepunt), *span);
                    }
                }
                self.jump(*to, next, *span);
            }
            Terminator::Unreachable { .. } => unreachable!("only reachable blocks are lowered"),
        }
    }

    /// Copies each of `values`, from its `from` part of the frame to its `to` part.
    fn copy_values(&mut self, values: &[SlotId], from: fn(SlotId) -> FrameSlot, to: fn(SlotId) -> FrameSlot, span: Span) {
        for &value in values {
            let words = u8::try_from(self.types.words(self.body.slots[value].ty)).expect("a value is a few words");
            let at = |slot| SlotRef {
                instance: self.instance,
                slot,
                word: 0,
            };
            let copy = copy_words(at(from(value)), at(to(value)), words, Some(span));
            self.items.extend(copy);
        }
    }

    /// The commit routine of the `yield` ending `block`: the working values become the
    /// committed ones, and the phase becomes the one whose restart resumes after the yield. Like
    /// a state's, it only copies, so a restart can run it again.
    fn yield_commit_routine(&mut self, block: BlockId) {
        let span = self.body.blocks[block].term.span();
        self.place(Label::YieldCommit(self.instance, block));
        let committed = self.program.committed[self.id].clone();
        self.copy_values(&committed, FrameSlot::Mir, FrameSlot::Committed, span);
        let phase = self.program.phases[&Label::Resume(self.instance, block)];
        self.items.extend([
            insn(Op::Tc, Operand::Runtime(Symbol::Phschngx), Some(span)),
            Item::Data(phase),
            insn(Op::Tcf, Operand::Runtime(Symbol::Swreturn), Some(span)),
        ]);
    }

    /// The state's commit routine, after its code: what its initialisers staged becomes its
    /// values (the committed copy of one the body assigns), and the phase becomes the one whose
    /// restart enters the state. It runs under `INHINT`, and again if a restart interrupts it,
    /// so it only copies.
    fn commit_routine(&mut self) {
        let span = Some(self.body.span);
        self.place(Label::Commit(self.instance));
        if let Some(init) = self.body.init {
            let staged = self.mir.bodies[init].values();
            for (from, to) in staged.zip(self.body.values()) {
                let words = u8::try_from(self.types.words(self.body.slots[to].ty)).expect("a value is a few words");
                let dst = if self.program.committed[self.id].contains(&to) {
                    FrameSlot::Committed(to)
                } else {
                    FrameSlot::Mir(to)
                };
                let from = SlotRef {
                    instance: self.instance_of[init],
                    slot: FrameSlot::Mir(from),
                    word: 0,
                };
                let to = SlotRef {
                    instance: self.instance,
                    slot: dst,
                    word: 0,
                };
                self.items.extend(copy_words(from, to, words, span));
            }
        }
        let phase = self.program.phases[&Label::Entry(self.instance)];
        self.items.extend([
            insn(Op::Tc, Operand::Runtime(Symbol::Phschngx), span),
            Item::Data(phase),
            insn(Op::Tcf, Operand::Runtime(Symbol::Swreturn), span),
        ]);
    }

    /// Branches on `l op r`, two numbers of one type or two `bool`s, going to `then` by the jump
    /// and to `else_` by falling through (or a `TCF`). The difference goes in A, and `BZF` (taken
    /// on ±0) or `BZMF` (taken on ±0 or negative) decides. A keeps the overflow bit, so the
    /// sign is right even when the difference doesn't fit in a word, and `x - x` is −0, which
    /// both take as zero.
    ///
    /// Two `dp`s compare by their upper words, and by their lower words when those are equal:
    /// with agreeing words, a lower word is smaller than one unit of the upper.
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
        let (taken, fall) = if to_then { (then, else_) } else { (else_, then) };
        let (taken, fall) = (self.edge(taken, span), self.edge(fall, span));
        if self.is_double(a) {
            let lower = self.local();
            let (ah, bh) = (self.word(a, 0), self.word(b, 0));
            self.load_word(ah, span);
            self.subtract_word(bh, span);
            self.emit(Op::Bzf, Operand::Label(lower), span);
            // The upper words differ, so the difference isn't zero.
            if branch == Op::Bzmf {
                self.emit(Op::Bzmf, Operand::Label(taken), span);
            }
            self.emit(Op::Tcf, Operand::Label(fall), span);
            self.place(lower);
        }
        let word = u8::from(self.is_double(a));
        let (aw, bw) = (self.word(a, word), self.word(b, word));
        self.load_word(aw, span);
        self.subtract_word(bw, span);
        self.emit(branch, Operand::Label(taken), span);
        self.goto(fall, next, span);
    }
}

#[cfg(test)]
mod tests {
    use syntax::SourceMap;

    use super::*;
    use crate::{Compilation, Options, compile};

    fn compiled(text: &str) -> Compilation {
        let mut sources = SourceMap::new();
        let entry = sources.add("main.moon", text);
        let c = compile(sources, entry, Options::default());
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
                SlotUse::Value(crate::mir::ValueOrigin::Declared(n)) => (slot.words, "value", c.interner.get(n).to_string()),
                SlotUse::Value(_) => (slot.words, "value", String::new()),
            })
            .collect();
        (body.frame.header, slots)
    }

    /// The alarm codes `main`'s code raises, in order, compiled with `verify_analyses` or not.
    fn codes_raised(text: &str, verify_analyses: bool) -> Vec<u16> {
        let mut sources = SourceMap::new();
        let entry = sources.add("main.moon", text);
        let options = Options {
            verify_analyses,
            ..Options::default()
        };
        let c = compile(sources, entry, options);
        assert!(!c.has_errors(), "{}", c.render_diagnostics());
        let lir = c.lir.as_ref().expect("it lowers");
        let items = &lir.instances[lir.main].items;
        items
            .windows(2)
            .filter_map(|pair| match pair {
                [
                    Item::Insn {
                        operand: Operand::Runtime(Symbol::Chkfail | Symbol::Alarm),
                        ..
                    },
                    Item::Data(code),
                ] => Some(code.bits()),
                _ => None,
            })
            .collect()
    }

    #[test]
    fn verification_mode_keeps_what_range_analysis_removed_as_traps() {
        // The add can't overflow, and the `if` never goes into its block.
        let program = "type Tiny = int in 0..7;\n\
                       state main () [] {\n\
                       \x20   var s: Tiny = 5;\n\
                       \x20   let r: int = s + s;\n\
                       \x20   if s > 7 { alarm(0o4001); }\n\
                       \x20   done;\n\
                       }\n";
        assert_eq!(codes_raised(program, false), []);
        // The add's guard, and the trap on the edge into the `if`'s block. That block is still left
        // out: the trap ends the program instead of going there.
        assert_eq!(codes_raised(program, true), [ANALYSIS_WRONG, ANALYSIS_WRONG]);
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
