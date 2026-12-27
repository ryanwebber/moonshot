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
    hir::{ArithOp, CmpOp},
    lir::{
        CallHeader, ConstId, Frame, FrameSlot, FrameSlotInfo, InstanceId, Item, Label, Lir, LirBody, Operand, SlotRef, SlotUse,
        StartLabel,
    },
    mir::{self, AsmOperand, BlockId, Body, BodyId, BodyKind, Cond, Const, Mir, Rvalue, SlotId, SlotKind, Stmt, Terminator},
    types::{Ty, TyId, Types},
};

#[must_use]
pub fn lower(mir: &Mir, types: &Types) -> Lir {
    let mut pool = Pool::default();
    // One instance per body, until phase 4 gives subs one per context.
    let instance_of: IndexVec<BodyId, InstanceId> = mir.bodies.ids().map(|b| InstanceId::new(b.index())).collect();
    let instances = mir
        .bodies
        .iter_enumerated()
        .map(|(id, body)| {
            let (items, scratch) = lower_body(mir, types, &instance_of, id, body, &mut pool);
            LirBody {
                body: id,
                kind: body.kind,
                name: body.name,
                frame: frame(body, types, scratch),
                items,
                span: body.span,
            }
        })
        .collect();

    let start = vec![
        Item::Label(Label::Start(StartLabel::Main)),
        insn(Op::Tc, Operand::Label(Label::Entry(instance_of[mir.main])), None),
        Item::Label(Label::Start(StartLabel::Exit)),
        insn(Op::Tc, Operand::Runtime(Symbol::Exit), None),
    ];
    Lir {
        main: instance_of[mir.main],
        instances,
        start,
        consts: pool.consts,
    }
}

fn insn(op: Op, operand: Operand, span: Option<Span>) -> Item {
    Item::Insn { op, operand, span }
}

/// The frame's parts, each as big as its type, and the scratch words its code uses.
fn frame(body: &Body, types: &Types, scratch: u8) -> Frame {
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
    Frame { header, slots, scratch }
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
    body: &'a Body,
    instance_of: &'a IndexVec<BodyId, InstanceId>,
    instance: InstanceId,
    items: Vec<Item>,
    pool: &'a mut Pool,
    /// The next local label's number.
    locals: u32,
    /// The most scratch words a statement uses.
    scratch: u8,
}

/// The scratch words a division uses: the dividend's two, then the divisor's.
const DIVIDEND: u8 = 0;
const DIVISOR: u8 = 2;

fn lower_body(
    mir: &Mir,
    types: &Types,
    instance_of: &IndexVec<BodyId, InstanceId>,
    id: BodyId,
    body: &Body,
    pool: &mut Pool,
) -> (Vec<Item>, u8) {
    let instance = instance_of[id];
    let mut l = Lowerer {
        mir,
        types,
        body,
        instance_of,
        instance,
        items: vec![Item::Label(Label::Entry(instance))],
        pool,
        locals: 0,
        scratch: 0,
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

/// A constant's words: `false` is +0 and `true` is +1.
fn const_words(c: Const) -> Words {
    match c {
        Const::Bool(b) => Words::Single(Word::from_bits(u16::from(b))),
        Const::Num(n) => n.words(),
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
            mir::Operand::Const(c) => c.ty(),
        }
    }

    /// The number type of `op`. The MIR verifier has checked it is a number.
    fn num(&self, op: &mir::Operand) -> arith::Ty {
        self.ty(op).num().expect("compiler bug: not a number")
    }

    fn is_double(&self, op: &mir::Operand) -> bool {
        self.ty(op).words() == 2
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
            mir::Operand::Slot(s) => at(&self.slot(*s), word),
            mir::Operand::Const(c) => match (const_words(*c), word) {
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
            mir::Operand::Slot(s) => self.slot(*s),
            mir::Operand::Const(c) => self.pool.get(const_words(*c)),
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
                let Words::Single(w) = const_words(*c) else {
                    unreachable!("compiler bug: {c:?} isn't one word")
                };
                let k = self.word_const(negate(w));
                self.emit(Op::Caf, k, span);
            }
            mir::Operand::Slot(s) => self.emit(Op::Cs, self.slot(*s), span),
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

    /// Copies `src`, of one word or two, to `dst`.
    fn copy(&mut self, src: &mir::Operand, dst: Operand, span: Span) {
        if self.is_double(src) {
            let pair = self.pair(src);
            self.emit(Op::Dca, pair, span);
            self.emit(Op::Dxch, dst, span);
        } else {
            self.load(src, span);
            self.emit(Op::Xch, dst, span);
        }
    }

    /// Makes the `dp` at `dst` agree in sign, after a `DAS`.
    fn agree(&mut self, dst: &Operand, span: Span) {
        self.emit(Op::Dca, dst.clone(), span);
        self.emit(Op::Tc, Operand::Runtime(Symbol::Agree), span);
        self.emit(Op::Dxch, dst.clone(), span);
    }

    fn stmt(&mut self, stmt: &Stmt) {
        match stmt {
            Stmt::Assign { dst, rv, span } => self.assign(*dst, rv, *span),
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
                    if self.is_double(&mir::Operand::Slot(*dst)) {
                        self.emit(Op::Dca, rv, *span);
                        self.emit(Op::Dxch, self.slot(*dst), *span);
                    } else {
                        self.emit(Op::Cae, rv, *span);
                        self.emit(Op::Xch, self.slot(*dst), *span);
                    }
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
            Stmt::SetRaw { slot, value, span } => self.copy(value, Operand::TestWord(*slot), *span),
            Stmt::Fail { check, span } => {
                self.emit(Op::Tc, Operand::Runtime(Symbol::Chkfail), *span);
                self.items.push(Item::Data(Word::from_bits(check.code())));
            }
        }
    }

    fn assign(&mut self, dst: SlotId, rv: &Rvalue, span: Span) {
        let to = self.slot(dst);
        match rv {
            Rvalue::Use(value) => self.copy(value, to, span),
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
            Rvalue::Binary {
                op,
                mode: mir::ArithMode::Wrap,
                l,
                r,
            } => {
                if self.is_double(l) {
                    self.add_double(dst, *op, l, r, span);
                } else {
                    self.add(dst, *op, l, r, span);
                }
            }
            Rvalue::Mul { l, r } => self.mul(l, r, &to, span),
            Rvalue::Div { l, r } => {
                let quotient = self.ty(&mir::Operand::Slot(dst)).num().expect("a quotient is a number");
                self.div(l, r, quotient, &to, span);
            }
            Rvalue::Convert(value) => {
                let into = self.ty(&mir::Operand::Slot(dst)).num().expect("a conversion makes a number");
                self.convert(value, into, &to, span);
            }
        }
    }

    /// `dst = l + r` or `dst = l - r`, one word each, wrapping. `ADS` adds A into memory, so one
    /// operand goes into `dst` and the other, negated for `-`, is added to it.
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

    /// `dst = l + r` or `dst = l - r` on `dp`s, wrapping: the same as `add`, with `DAS`.
    fn add_double(&mut self, dst: SlotId, op: ArithOp, l: &mir::Operand, r: &mir::Operand, span: Span) {
        let dst_op = mir::Operand::Slot(dst);
        let to = self.slot(dst);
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
    fn div(&mut self, l: &mir::Operand, r: &mir::Operand, quotient: arith::Ty, dst: &Operand, span: Span) {
        // `DV` takes its divisor from erasable.
        let divisor = match r {
            mir::Operand::Slot(s) => self.slot(*s),
            mir::Operand::Const(_) => {
                let scratch = self.scratch(DIVISOR, DIVISOR + 1);
                self.load(r, span);
                self.emit(Op::Ts, scratch.clone(), span);
                scratch
            }
        };
        let scale = quotient.scale.exponent() + self.num(r).scale.exponent();
        let dividend_ty = arith::Ty::dp(Scale::new(scale));
        let dividend = self.scratch(DIVIDEND, DIVISOR);
        self.convert(l, dividend_ty, &dividend, span);
        // `DV` needs words that agree, and an upper word of +0 under a negative lower one counts:
        // see yaAGC's quirk in the channel notes.
        self.emit(Op::Dca, dividend, span);
        self.emit(Op::Tc, Operand::Runtime(Symbol::Agree), span);
        self.emit(Op::Dv, divisor, span);
        self.emit(Op::Xch, dst.clone(), span);
    }

    /// `value` at `into`'s type and scale in `dst`. The value is the pair (upper, lower) at its
    /// own scale (an `sp`'s lower word is zero), shifted right or left by the difference of
    /// the scales. An `sp` result is the upper word of the shifted pair: with agreeing words,
    /// the lower word only adds bits below it.
    fn convert(&mut self, value: &mir::Operand, into: arith::Ty, dst: &Operand, span: Span) {
        if let mir::Operand::Const(Const::Num(n)) = value {
            // The same truncation the code would do, but wrapping is still undefined for constants
            // until the checks come: `as` of a constant that doesn't fit is a type error.
            if let Ok(n) = n.convert(into) {
                return self.copy(&mir::Operand::Const(Const::Num(n)), dst.clone(), span);
            }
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
            // product's upper word, make the upper word.
            (true, n @ -13..=-1) => {
                let k = self.power_of_two(-n);
                match lo {
                    Some(lo) => {
                        self.load_word(lo, span);
                        self.emit(Op::Mp, k.clone(), span);
                        self.emit(Op::Dxch, dst.clone(), span);
                        self.load_word(hi, span);
                        self.emit(Op::Mp, k, span);
                        self.emit(Op::Xch, Operand::L, span);
                        self.emit(Op::Ad, dst.clone(), span);
                        self.emit(Op::Ts, dst.clone(), span);
                    }
                    None => {
                        self.load_word(hi, span);
                        self.emit(Op::Mp, k, span);
                        self.emit(Op::Lxch, dst.clone(), span);
                        let zero = self.zero();
                        self.emit(Op::Caf, zero, span);
                        self.emit(Op::Ts, dst1(), span);
                    }
                }
            }
            // Left by 14 to 27: the lower word, shifted, is the upper word.
            (true, n @ -27..=-14) if lo.is_some() => {
                self.shifted_lower(lo.expect("a dp has a lower word"), -n - 14, dst, span);
                let zero = self.zero();
                self.emit(Op::Caf, zero, span);
                self.emit(Op::Ts, dst1(), span);
            }
            (true, _) => {
                let zero = self.zero();
                self.emit(Op::Caf, zero, span);
                self.emit(Op::Ts, dst.clone(), span);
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
                self.emit(Op::Lxch, dst.clone(), span);
                if let Some(lo) = lo {
                    self.load_word(lo, span);
                    self.emit(Op::Mp, k, span);
                    self.emit(Op::Ads, dst.clone(), span);
                }
            }
            (false, n @ -27..=-14) if lo.is_some() => {
                self.shifted_lower(lo.expect("a dp has a lower word"), -n - 14, dst, span);
            }
            (false, _) => {
                let zero = self.zero();
                self.emit(Op::Caf, zero, span);
                self.emit(Op::Xch, dst.clone(), span);
            }
        }
    }

    /// Stores `lo` shifted left by `n` (0 to 13), wrapping, in `dst`.
    fn shifted_lower(&mut self, lo: Operand, n: i32, dst: &Operand, span: Span) {
        self.load_word(lo, span);
        if n > 0 {
            let k = self.power_of_two(n);
            self.emit(Op::Mp, k, span);
            self.emit(Op::Lxch, dst.clone(), span);
        } else {
            self.emit(Op::Xch, dst.clone(), span);
        }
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
                    self.copy(value, self.frame(FrameSlot::ReturnValue), *span);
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
        let (taken, fall) = (self.block_label(taken), self.block_label(fall));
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
        let Label::Block(_, fall) = fall else { unreachable!() };
        self.jump(fall, next, span);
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
