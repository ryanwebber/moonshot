//! Range analysis (architecture 6, analysis 5): the interval each slot's value is in at each
//! point of a body, from the types' ranges, the operations, and the conditions of the branches
//! taken. Nothing relational: a slot's interval doesn't depend on another's. With it, each check
//! is proved unnecessary, kept, or found to fail every time it runs (semantics 3.2).
//!
//! What it assumes, so that what it proves holds whatever the error policy:
//! - a failed check goes on with the saturated value (as under `OnError::Continue`), so a result is always
//!   in its type's representation;
//! - a parameter, a call's result and a `var` are known only by their types' ranges (semantics
//!   3.2), and a slot an `@asm` names by its representation's; but an arm's parameter read in
//!   place holds what its caller's slot held at one of the caller's `goto`s, since nothing
//!   writes it between that `goto`'s save and the arm (`exits`), and is known by that;
//! - every other slot holds exactly the value last written to it.
//!
//! The intervals are in units of each slot's representation, and the ideal results of operations
//! (before any check) are worked out with the arithmetic model, `agc::arith::fixed`, at the
//! corners of their operands' intervals: each operation moves one way as each operand grows.

use std::collections::{BTreeSet, HashMap, HashSet};

use agc::arith::{
    self, Fixed, Precision,
    fixed::{decimal, exact_quotient},
};
use syntax::{
    Code, Diagnostic, Diagnostics, Span,
    index::{Idx, IndexVec},
};

use crate::{
    alarm::Check,
    hir::{ArithOp, CmpOp, Guard, VecProduct},
    mir::{
        AsmOperand, BlockId, Body, BodyId, Cond, Const, InPlace, Mir, Operand, Place, Rvalue, SlotId, SlotKind, Stmt, Terminator,
        VecArith,
    },
    types::{Num, Ty, TyId, Types},
};

/// The values from `lo` to `hi`, both included, in units of a representation. Never empty.
#[derive(Debug, Clone, Copy, PartialEq, Eq)]
pub struct Interval {
    lo: i64,
    hi: i64,
}

impl Interval {
    fn new(lo: i64, hi: i64) -> Option<Interval> {
        (lo <= hi).then_some(Interval { lo, hi })
    }

    fn point(value: i64) -> Interval {
        Interval { lo: value, hi: value }
    }

    #[must_use]
    pub fn lo(self) -> i64 {
        self.lo
    }

    #[must_use]
    pub fn hi(self) -> i64 {
        self.hi
    }

    fn hull(self, other: Interval) -> Interval {
        Interval {
            lo: self.lo.min(other.lo),
            hi: self.hi.max(other.hi),
        }
    }

    fn meet(self, other: Interval) -> Option<Interval> {
        Interval::new(self.lo.max(other.lo), self.hi.min(other.hi))
    }

    fn within(self, other: Interval) -> bool {
        other.lo <= self.lo && self.hi <= other.hi
    }

    fn contains(self, value: i64) -> bool {
        self.lo <= value && value <= self.hi
    }

    /// Each end moved into `other`: what saturating at `other`'s ends gives.
    fn clamped(self, other: Interval) -> Interval {
        Interval {
            lo: self.lo.clamp(other.lo, other.hi),
            hi: self.hi.clamp(other.lo, other.hi),
        }
    }

    /// The smallest interval holding every value of `values`.
    fn of(values: impl IntoIterator<Item = i64>) -> Option<Interval> {
        values.into_iter().map(Interval::point).reduce(Interval::hull)
    }
}

/// Values of a number type, in units of it: an operation's ideal results, which may be past what
/// the type holds.
#[derive(Debug, Clone, Copy, PartialEq, Eq)]
pub struct Values {
    pub ty: arith::Ty,
    pub interval: Interval,
}

impl Values {
    /// The least and greatest as exact decimals, as the programmer writes them: `3`, `-0.25`.
    #[must_use]
    pub fn ends(self) -> (String, String) {
        let exponent = self.ty.unit_exponent();
        let end = |units: i64| {
            let digits = decimal(units, exponent);
            digits.strip_suffix(".0").map(str::to_string).unwrap_or(digits)
        };
        (end(self.interval.lo), end(self.interval.hi))
    }

    /// `lo..hi`, or the one value.
    #[must_use]
    pub fn text(self) -> String {
        let (lo, hi) = self.ends();
        if lo == hi { lo } else { format!("{lo}..{hi}") }
    }
}

/// A place in a body: the statement `stmt` of `block`.
#[derive(Debug, Clone, Copy, PartialEq, Eq, Hash, PartialOrd, Ord)]
pub struct Point {
    pub block: BlockId,
    pub stmt: usize,
}

/// What the analysis found for one check.
#[derive(Debug, Clone, Copy, PartialEq, Eq)]
pub enum Outcome {
    /// It can't fail, so it's compiled as the unchecked operation.
    Removed(Proof),
    /// It may fail.
    Kept(Doubt),
    /// It fails every time it runs: a warning (semantics 3.2). It stays in.
    AlwaysFails(Doubt),
}

/// Why a check can't fail.
#[derive(Debug, Clone, Copy, PartialEq, Eq)]
pub enum Proof {
    /// No path reaches it.
    NotReached,
    /// The result is always in range: these are all the values it can have.
    InRange(Values),
    /// The divisor is never zero: these are all the values it can have.
    NonZero(Values),
}

/// Why a check may fail.
#[derive(Debug, Clone, Copy, PartialEq, Eq)]
pub enum Doubt {
    /// The result can be any of these, and some are past what its type holds.
    OutOfRange { values: Values, holds: Values },
    /// The divisor can be any of these, zero among them.
    ZeroDivisor(Values),
    /// A path the analysis can't rule out reaches the failure.
    Reached,
}

/// One check, whatever became of it: the build report lists these.
#[derive(Debug, Clone, Copy, PartialEq, Eq)]
pub struct CheckRecord {
    pub body: BodyId,
    pub point: Point,
    pub check: Check,
    /// What a failure does: `Saturate` raises no alarm.
    pub guard: Guard,
    pub span: Span,
    pub outcome: Outcome,
}

/// What range analysis tells the passes after it: which checks can't fail, which branches always
/// go one way, and which blocks no path reaches. Architecture 5.6's `Facts`, as far as ranges go.
pub struct Facts {
    bodies: IndexVec<BodyId, BodyFacts>,
    checks: Vec<CheckRecord>,
}

struct BodyFacts {
    live: IndexVec<BlockId, bool>,
    /// The one successor a branch can take.
    decided: IndexVec<BlockId, Option<BlockId>>,
    removed: HashSet<(Point, Check)>,
    /// Each `goto wait(for: d)` some path reaches, by its block: what `d` can be there.
    waits: Vec<(BlockId, Values)>,
}

impl Facts {
    /// Whether some path reaches `block`.
    #[must_use]
    pub fn live(&self, body: BodyId, block: BlockId) -> bool {
        self.bodies[body].live[block]
    }

    /// The block `block`'s branch always goes to, if it always goes to one.
    #[must_use]
    pub fn decided(&self, body: BodyId, block: BlockId) -> Option<BlockId> {
        self.bodies[body].decided[block]
    }

    /// Whether the check `check` of the operation at `point` can't fail.
    #[must_use]
    pub fn removed(&self, body: BodyId, point: Point, check: Check) -> bool {
        self.bodies[body].removed.contains(&(point, check))
    }

    /// What each `goto wait(for: d)` in `body` that some path reaches gives as `d`, by the block
    /// that ends in it: the least is the sleep's gap (load.md 6.3).
    #[must_use]
    pub fn waits(&self, body: BodyId) -> &[(BlockId, Values)] {
        &self.bodies[body].waits
    }

    /// Every check in the program, by body and point.
    #[must_use]
    pub fn checks(&self) -> &[CheckRecord] {
        &self.checks
    }
}

/// Analyses every body, each after the bodies whose slots its parameters are read in place
/// from (MIR builds an arm after its caller).
#[must_use]
pub fn analyse(mir: &Mir, types: &Types) -> Facts {
    let mut checks = Vec::new();
    // What each slot read in place can hold when its arm starts, once its body is analysed.
    let mut kept: HashMap<InPlace, Option<Interval>> = mir
        .bodies
        .iter()
        .flat_map(|b| b.in_place.iter().map(|&at| (at, None)))
        .collect();
    let bodies = mir
        .bodies
        .iter_enumerated()
        .map(|(id, body)| {
            let mut a = Analysis::new(types, body);
            a.solve(|s| body.in_place(s).and_then(|at| kept[&at]));
            for (at, value) in &mut kept {
                if at.body == id {
                    *value = a.at_gotos(at.slot);
                }
            }
            a.facts(id, &mut checks)
        })
        .collect();
    Facts { bodies, checks }
}

/// What a value that isn't a number or a `bool` may be: the analysis doesn't follow them, and a
/// comparison with one proves nothing. Wider than any representation, and never added to.
const ANY: Interval = Interval {
    lo: -(1 << 40),
    hi: 1 << 40,
};

/// A slot's interval, for each slot.
type Env = IndexVec<SlotId, Interval>;

/// A block is widened once its entry has grown this many times.
const WIDEN_AFTER: u32 = 2;

struct Analysis<'a> {
    types: &'a Types,
    body: &'a Body,
    /// Each block's slots on entry, or `None` if nothing reaches it yet.
    entry: IndexVec<BlockId, Option<Env>>,
    grown: IndexVec<BlockId, u32>,
    /// The ends a widened interval jumps to, in order: each slot's representation's and its
    /// type's range's, and zero.
    steps: IndexVec<SlotId, Vec<i64>>,
}

impl<'a> Analysis<'a> {
    fn new(types: &'a Types, body: &'a Body) -> Self {
        let a = Analysis {
            types,
            body,
            entry: body.blocks.iter().map(|_| None).collect(),
            grown: body.blocks.iter().map(|_| 0).collect(),
            steps: IndexVec::new(),
        };
        let steps = body
            .slots
            .ids()
            .map(|s| {
                let (full, declared) = (a.full(s), a.declared(s));
                let mut steps = vec![full.lo, declared.lo, 0, declared.hi, full.hi];
                steps.sort_unstable();
                steps.dedup();
                steps
            })
            .collect();
        Analysis { steps, ..a }
    }

    fn ty(&self, slot: SlotId) -> TyId {
        self.body.slots[slot].ty
    }

    /// The type of what `place` holds.
    fn place_ty(&self, place: Place) -> TyId {
        match place {
            Place::Slot(s) => self.ty(s),
            Place::Part(p) => p.ty,
        }
    }

    /// Every value of the slot's representation.
    fn full(&self, slot: SlotId) -> Interval {
        full(self.types.get(self.ty(slot)))
    }

    /// The values of the slot's type: its range, if it has one.
    fn declared(&self, slot: SlotId) -> Interval {
        declared(self.types.get(self.ty(slot)))
    }

    fn repr(&self, op: Operand) -> arith::Ty {
        let ty = match op {
            Operand::Slot(s) => self.ty(s),
            Operand::Part(p) => p.ty,
            Operand::Const(Const::Num(n)) => return n.ty(),
            Operand::Const(Const::Site(..)) => return arith::Ty::INT,
            Operand::Const(
                Const::Bool(_) | Const::Enum(..) | Const::None(_) | Const::Job(_) | Const::Task(_) | Const::Program(_),
            ) => {
                unreachable!("the MIR verifier checked this is a number")
            }
        };
        self.types.get(ty).num().expect("the MIR verifier checked this is a number")
    }

    /// The fixpoint: every block's entry, from the body's. `given` knows what a parameter read
    /// in place can hold.
    fn solve(&mut self, given: impl Fn(SlotId) -> Option<Interval>) {
        let start: Env = self
            .body
            .slots
            .iter_enumerated()
            .map(|(s, decl)| match decl.kind {
                // A parameter holds what a call or a saved `goto` gave it, in its range, or what
                // the slot it's read in place from held.
                SlotKind::Param(_) => given(s).unwrap_or_else(|| self.declared(s)),
                _ => self.full(s),
            })
            .collect();
        let entry = BlockId::new(0);
        self.entry[entry] = Some(start);
        let mut work = BTreeSet::from([entry]);
        while let Some(b) = work.pop_first() {
            let mut env = self.entry[b].clone().expect("only reached blocks are queued");
            let block = &self.body.blocks[b];
            for stmt in &block.stmts {
                self.stmt(&mut env, stmt, &mut |_, _, _| {});
            }
            for (target, env) in self.edges(&block.term, &env) {
                if let Some(env) = env
                    && self.join(target, env)
                {
                    work.insert(target);
                }
            }
        }
    }

    /// What `slot` can hold where the body ends in a `goto` to a state, or `None` if it reaches
    /// none: what an arm that reads it in place starts with.
    fn at_gotos(&self, slot: SlotId) -> Option<Interval> {
        let mut values = self.body.blocks.iter_enumerated().filter_map(|(b, block)| {
            let Terminator::GotoState { .. } = block.term else {
                return None;
            };
            let mut env = self.entry[b].clone()?;
            for stmt in &block.stmts {
                self.stmt(&mut env, stmt, &mut |_, _, _| {});
            }
            Some(env[slot])
        });
        let first = values.next()?;
        Some(values.fold(first, Interval::hull))
    }

    /// Merges `env` into `target`'s entry, widening it once it has grown often enough. Whether
    /// the entry changed.
    fn join(&mut self, target: BlockId, env: Env) -> bool {
        let Some(old) = &self.entry[target] else {
            self.entry[target] = Some(env);
            return true;
        };
        let widen = self.grown[target] >= WIDEN_AFTER;
        let mut new = old.clone();
        let mut changed = false;
        for (s, value) in env.iter_enumerated() {
            let was = old[s];
            let mut joined = was.hull(*value);
            if widen {
                let steps = &self.steps[s];
                if joined.lo < was.lo {
                    joined.lo = steps.iter().rev().copied().find(|&t| t <= joined.lo).unwrap_or(joined.lo);
                }
                if joined.hi > was.hi {
                    joined.hi = steps.iter().copied().find(|&t| t >= joined.hi).unwrap_or(joined.hi);
                }
            }
            changed |= joined != was;
            new[s] = joined;
        }
        if changed {
            self.grown[target] += 1;
            self.entry[target] = Some(new);
        }
        changed
    }

    fn operand(&self, env: &Env, op: Operand) -> Interval {
        match op {
            Operand::Slot(s) => env[s],
            // A part of a record or an `Option` is known by its type: nothing follows parts.
            Operand::Part(p) => declared(self.types.get(p.ty)),
            Operand::Const(Const::Num(n)) => Interval::point(n.units().into()),
            Operand::Const(Const::Bool(b)) => Interval::point(i64::from(b)),
            Operand::Const(
                Const::Enum(..) | Const::None(_) | Const::Job(_) | Const::Task(_) | Const::Program(_) | Const::Site(..),
            ) => ANY,
        }
    }

    /// Runs `stmt` on `env`, telling `found` what each check in it may do.
    fn stmt(&self, env: &mut Env, stmt: &Stmt, found: &mut impl FnMut(Check, Guard, Outcome)) {
        match stmt {
            Stmt::Assign { dst, rv, .. } => {
                let value = self.rvalue(env, self.place_ty(*dst), rv, found);
                self.write(env, *dst, value);
            }
            Stmt::Call { dst: Some(dst), .. } => {
                let value = self.declared(*dst);
                self.write(env, Place::Slot(*dst), value);
            }
            Stmt::Asm {
                operand: AsmOperand::Slot(s),
                ..
            } => env[*s] = self.full(*s),
            Stmt::Call { dst: None, .. }
            | Stmt::Asm { .. }
            | Stmt::SetRaw { .. }
            | Stmt::TestEnd { .. }
            | Stmt::Fail { .. }
            | Stmt::Alarm { .. }
            | Stmt::StoreGlobal { .. }
            | Stmt::Request { .. }
            | Stmt::Arm { .. } => {}
        }
    }

    /// A `var` is known by its type's range once it's written. Nothing follows a part.
    fn write(&self, env: &mut Env, dst: Place, value: Interval) {
        let Place::Slot(dst) = dst else { return };
        env[dst] = match self.body.slots[dst].kind {
            SlotKind::Var(_) => self.declared(dst),
            _ => value.clamped(self.full(dst)),
        };
    }

    /// The values of `rv`, written to a place of type `dst`.
    fn rvalue(&self, env: &Env, dst: TyId, rv: &Rvalue, found: &mut impl FnMut(Check, Guard, Outcome)) -> Interval {
        let full = full(self.types.get(dst));
        let repr = || self.types.get(dst).num().expect("the MIR verifier checked this is a number");
        match *rv {
            Rvalue::Use(op) => self.operand(env, op),
            // Another job may have stored any value of its type.
            Rvalue::Global(_) => full,
            // `SPSIN` gives any value of `sp<B0>`: ±1 at ±¼ rev is POSMAX.
            Rvalue::Trig(..) => full,
            // TIME2 and TIME1 count up from zero, 28 bits of centiseconds.
            Rvalue::Now => Interval {
                lo: 0,
                hi: i64::from(Precision::Double.max_units()),
            },
            Rvalue::Neg(op) => {
                let v = self.operand(env, op);
                Interval { lo: -v.hi, hi: -v.lo }
            }
            Rvalue::Abs(op) => {
                let v = self.operand(env, op);
                match (v.lo >= 0, v.hi <= 0) {
                    (true, _) => v,
                    (_, true) => Interval { lo: -v.hi, hi: -v.lo },
                    _ => Interval {
                        lo: 0,
                        hi: v.hi.max(-v.lo),
                    },
                }
            }
            Rvalue::Binary { op, mode, l, r } => {
                let (l, r) = (self.operand(env, l), self.operand(env, r));
                let ideal = match op {
                    ArithOp::Add => Interval {
                        lo: l.lo + r.lo,
                        hi: l.hi + r.hi,
                    },
                    ArithOp::Sub => Interval {
                        lo: l.lo - r.hi,
                        hi: l.hi - r.lo,
                    },
                };
                match mode.guard() {
                    Some(guard) => {
                        found(Check::Overflow, guard, fits(ideal, repr()));
                        ideal.clamped(full)
                    }
                    // Wrapping past an end can give anything.
                    None if ideal.within(full) => ideal,
                    None => full,
                }
            }
            // Truncating the exact product never decreases as it grows, so the corners bound it.
            Rvalue::Mul { l, r } => {
                let (l_ty, r_ty) = (self.repr(l), self.repr(r));
                let (a, b) = (self.operand(env, l), self.operand(env, r));
                let products = corners(a, b).map(|(a, b)| i64::from(fixed(l_ty, a).product(fixed(r_ty, b)).units()));
                Interval::of(products).expect("there are corners")
            }
            // Each component is known by its type. DOT overflows if the first two products' sum
            // does, or the whole sum: the check is proven only when neither can. VXV overflows if
            // a component's difference of two products does. MXV and VXM are a DOT for each
            // component, of a `mat`'s rows or columns, whose elements are known by its type.
            Rvalue::VecProduct { op, l, r } => {
                let lane = |op: Operand| {
                    let ty = match op {
                        Operand::Slot(s) => self.ty(s),
                        Operand::Part(p) => p.ty,
                        Operand::Const(_) => unreachable!("the MIR verifier checked this is a vec"),
                    };
                    let lane = match self.types.get(ty) {
                        Ty::Vec(lane) => lane,
                        Ty::Mat(row) => self.types.components(row).expect("a mat's rows are vecs"),
                        _ => unreachable!("the MIR verifier checked this is a vec or a mat"),
                    };
                    (
                        self.types.get(lane).num().expect("a vec's lanes are numbers"),
                        declared(self.types.get(lane)),
                    )
                };
                let ((l_ty, a), (r_ty, b)) = (lane(l), lane(r));
                let products = corners(a, b).map(|(a, b)| i64::from(fixed(l_ty, a).product(fixed(r_ty, b)).units()));
                // A truncated product is within a unit of the exact one.
                let product = Interval::of(products).expect("there are corners");
                let product = Interval {
                    lo: product.lo - 1,
                    hi: product.hi + 1,
                };
                if op == VecProduct::Cross {
                    let difference = Interval {
                        lo: product.lo - product.hi,
                        hi: product.hi - product.lo,
                    };
                    let Ty::Vec(lane) = self.types.get(dst) else {
                        unreachable!("the MIR verifier checked this is a vec")
                    };
                    let lane = self.types.get(lane).num().expect("a vec's lanes are numbers");
                    found(Check::Overflow, Guard::Checked, fits(difference, lane));
                    // Nothing follows a vec.
                    return full;
                }
                let times = |n: i64| Interval {
                    lo: n * product.lo,
                    hi: n * product.hi,
                };
                if op.matrix() {
                    let Ty::Vec(lane) = self.types.get(dst) else {
                        unreachable!("the MIR verifier checked this is a vec")
                    };
                    let lane = self.types.get(lane).num().expect("a vec's lanes are numbers");
                    found(Check::Overflow, Guard::Checked, fits(times(2).hull(times(3)), lane));
                    // Nothing follows a vec.
                    return full;
                }
                found(Check::Overflow, Guard::Checked, fits(times(2).hull(times(3)), repr()));
                let sum = times(3);
                Interval {
                    lo: sum.lo - agc::interp::DOT_ERROR,
                    hi: sum.hi + agc::interp::DOT_ERROR,
                }
                .clamped(full)
            }
            // ABVAL overflows if the sum of the squares does, so if the length does: three
            // components each as far from zero as the lane's range allows bound it.
            Rvalue::Length(v) => {
                let ty = match v {
                    Operand::Slot(s) => self.ty(s),
                    Operand::Part(p) => p.ty,
                    Operand::Const(_) => unreachable!("the MIR verifier checked this is a vec"),
                };
                let Ty::Vec(lane) = self.types.get(ty) else {
                    unreachable!("the MIR verifier checked this is a vec")
                };
                let bounds = declared(self.types.get(lane));
                let far = u128::from(bounds.lo.unsigned_abs().max(bounds.hi.unsigned_abs()));
                let length = i64::try_from((3 * far * far).isqrt() + 1).expect("a dp's length fits");
                found(Check::Overflow, Guard::Checked, fits(Interval { lo: 0, hi: length }, repr()));
                Interval {
                    lo: 0,
                    hi: length + agc::interp::ABS_ERROR,
                }
                .clamped(full)
            }
            // UNIT fails on a zero vector, so on any vec whose lanes' ranges hold 0: it's always
            // kept. Each component is within [-1, 1] at B1.
            Rvalue::Direction(_) => {
                found(Check::Overflow, Guard::Checked, Outcome::Kept(Doubt::Reached));
                full
            }
            // VAD and VSU overflow if a component does, which each lane's declared range bounds.
            // VXSC's products at the sum of the scales never do.
            Rvalue::VecArith { op, l, r } => {
                if op != VecArith::Scale {
                    let lane = |op: Operand| {
                        let ty = match op {
                            Operand::Slot(s) => self.ty(s),
                            Operand::Part(p) => p.ty,
                            Operand::Const(_) => unreachable!("the MIR verifier checked this is a vec"),
                        };
                        let Ty::Vec(lane) = self.types.get(ty) else {
                            unreachable!("the MIR verifier checked this is a vec")
                        };
                        (
                            self.types.get(lane).num().expect("a vec's lanes are numbers"),
                            declared(self.types.get(lane)),
                        )
                    };
                    let ((repr, a), (_, b)) = (lane(l), lane(r));
                    let ideal = match op {
                        VecArith::Sub => Interval {
                            lo: a.lo - b.hi,
                            hi: a.hi - b.lo,
                        },
                        _ => Interval {
                            lo: a.lo + b.lo,
                            hi: a.hi + b.hi,
                        },
                    };
                    found(Check::Overflow, Guard::Checked, fits(ideal, repr));
                }
                full
            }
            Rvalue::Div { l, r, guard } => {
                let (l_ty, r_ty) = (self.repr(l), self.repr(r));
                let quotient = repr();
                let (dividend, divisor) = (self.operand(env, l), self.operand(env, r));
                let divisors = Values {
                    ty: r_ty,
                    interval: divisor,
                };
                found(
                    Check::DivideByZero,
                    guard,
                    if !divisor.contains(0) {
                        Outcome::Removed(Proof::NonZero(divisors))
                    } else if divisor == Interval::point(0) {
                        Outcome::AlwaysFails(Doubt::ZeroDivisor(divisors))
                    } else {
                        Outcome::Kept(Doubt::ZeroDivisor(divisors))
                    },
                );
                // Each sign of divisor on its own: the quotient moves one way over each.
                let negative = Interval::new(divisor.lo, divisor.hi.min(-1));
                let positive = Interval::new(divisor.lo.max(1), divisor.hi);
                let ideal = Interval::of([negative, positive].into_iter().flatten().flat_map(|part| {
                    corners(dividend, part)
                        .map(|(a, b)| exact_quotient(fixed(l_ty, a), fixed(r_ty, b), quotient).expect("the divisor isn't zero"))
                }));
                let mut result = match ideal {
                    Some(ideal) => {
                        // DDV's fits exactly when the exact quotient does, but its low bits may be off.
                        found(Check::Quotient, guard, fits(ideal, quotient));
                        let ideal = if r_ty.precision == Precision::Double {
                            Interval {
                                lo: ideal.lo - agc::interp::DDV_ERROR,
                                hi: ideal.hi + agc::interp::DDV_ERROR,
                            }
                        } else {
                            ideal
                        };
                        Some(ideal.clamped(full))
                    }
                    None => {
                        found(Check::Quotient, guard, Outcome::Removed(Proof::NotReached));
                        None
                    }
                };
                // By zero, the largest value with the dividend's sign, + for zero.
                if divisor.contains(0) {
                    for (possible, end) in [(dividend.hi >= 0, full.hi), (dividend.lo < 0, full.lo)] {
                        if possible {
                            let end = Interval::point(end);
                            result = Some(result.map_or(end, |r| r.hull(end)));
                        }
                    }
                }
                result.expect("a division has a result")
            }
            Rvalue::Convert { value, guard } => {
                let (from, into) = (self.repr(value), repr());
                let v = self.operand(env, value);
                let ideal = Interval {
                    lo: fixed(from, v.lo).rescaled(into),
                    hi: fixed(from, v.hi).rescaled(into),
                };
                if let Some(guard) = guard {
                    found(Check::Narrowing, guard, fits(ideal, into));
                }
                ideal.clamped(full)
            }
        }
    }

    /// Each successor of `term`, with the slots on the way there, or `None` if the branch never
    /// goes there.
    fn edges(&self, term: &Terminator, env: &Env) -> Vec<(BlockId, Option<Env>)> {
        match term {
            Terminator::Goto { target, .. } => {
                vec![(*target, Some(env.clone()))]
            }
            Terminator::Branch { cond, then, else_, .. } => {
                vec![
                    (*then, self.refine(env, *cond, true)),
                    (*else_, self.refine(env, *cond, false)),
                ]
            }
            Terminator::Exit { blocks, .. } => blocks.iter().map(|&b| (b, Some(env.clone()))).collect(),
            Terminator::Return { .. }
            | Terminator::Done { .. }
            | Terminator::GotoState { .. }
            | Terminator::GotoRuntime { .. }
            | Terminator::Unreachable { .. } => Vec::new(),
        }
    }

    /// `env` where `cond` is `holds`, or `None` if it never is.
    fn refine(&self, env: &Env, cond: Cond, holds: bool) -> Option<Env> {
        let mut env = env.clone();
        match cond {
            Cond::Test(op) => {
                let want = Interval::point(i64::from(holds));
                let value = self.operand(&env, op).meet(want)?;
                if let Operand::Slot(s) = op {
                    env[s] = value;
                }
            }
            Cond::Compare { op, l, r } => {
                let op = if holds { op } else { op.negated() };
                let (lv, rv) = compared(op, self.operand(&env, l), self.operand(&env, r))?;
                // Both sides may be one slot: then it's in both.
                for (side, value) in [(l, lv), (r, rv)] {
                    if let Operand::Slot(s) = side {
                        env[s] = env[s].meet(value)?;
                    }
                }
            }
        }
        Some(env)
    }

    /// Records every check of the body, and what lowering needs.
    fn facts(&self, id: BodyId, checks: &mut Vec<CheckRecord>) -> BodyFacts {
        let blocks = &self.body.blocks;
        let live: IndexVec<BlockId, bool> = self.entry.iter().map(Option::is_some).collect();
        let mut decided: IndexVec<BlockId, Option<BlockId>> = blocks.iter().map(|_| None).collect();
        // Whether a branch that could go either way goes to the block.
        let mut maybe: IndexVec<BlockId, bool> = blocks.iter().map(|_| false).collect();
        let mut removed = HashSet::new();
        let mut waits = Vec::new();
        for (b, block) in blocks.iter_enumerated() {
            let Some(entry) = &self.entry[b] else { continue };
            let mut env = entry.clone();
            for (i, stmt) in block.stmts.iter().enumerate() {
                let point = Point { block: b, stmt: i };
                let span = stmt.span();
                self.stmt(&mut env, stmt, &mut |check, guard, outcome| {
                    if matches!(outcome, Outcome::Removed(_)) {
                        removed.insert((point, check));
                    }
                    checks.push(CheckRecord {
                        body: id,
                        point,
                        check,
                        guard,
                        span,
                        outcome,
                    });
                });
            }
            if let Some(w) = self.body.waits.iter().find(|w| w.block == b) {
                let interval = self.operand(&env, w.gap);
                waits.push((
                    b,
                    Values {
                        ty: self.repr(w.gap),
                        interval,
                    },
                ));
            }
            let edges = self.edges(&block.term, &env);
            let taken: Vec<BlockId> = edges.iter().filter(|(_, e)| e.is_some()).map(|(t, _)| *t).collect();
            match (&block.term, taken.as_slice()) {
                (Terminator::Branch { .. }, [only]) => decided[b] = Some(*only),
                (Terminator::Branch { .. }, more) => more.iter().for_each(|t| maybe[*t] = true),
                // A jump goes on whichever way the code before it went.
                (_, targets) => targets.iter().for_each(|t| maybe[*t] = true),
            }
        }
        for (b, block) in blocks.iter_enumerated() {
            for (i, stmt) in block.stmts.iter().enumerate() {
                let point = Point { block: b, stmt: i };
                match stmt {
                    Stmt::Fail { check, span } => {
                        let outcome = if !live[b] {
                            Outcome::Removed(Proof::NotReached)
                        } else if maybe[b] || b == BlockId::new(0) {
                            Outcome::Kept(Doubt::Reached)
                        } else {
                            Outcome::AlwaysFails(Doubt::Reached)
                        };
                        if !live[b] {
                            removed.insert((point, *check));
                        }
                        checks.push(CheckRecord {
                            body: id,
                            point,
                            check: *check,
                            guard: Guard::Checked,
                            span: *span,
                            outcome,
                        });
                    }
                    Stmt::Assign { rv, span, .. } if !live[b] => {
                        for (check, guard) in checks_of(rv) {
                            removed.insert((point, check));
                            checks.push(CheckRecord {
                                body: id,
                                point,
                                check,
                                guard,
                                span: *span,
                                outcome: Outcome::Removed(Proof::NotReached),
                            });
                        }
                    }
                    _ => {}
                }
            }
        }
        checks.sort_by_key(|c| (c.body, c.point));
        BodyFacts {
            live,
            decided,
            removed,
            waits,
        }
    }
}

/// Every value of a type's representation: a `bool` is +0 or +1, and anything else that isn't a
/// number (an `enum`, a record, an `Option`) is `ANY`.
fn full(ty: Ty) -> Interval {
    match ty.num() {
        Some(repr) => {
            let max = i64::from(repr.precision.max_units());
            Interval { lo: -max, hi: max }
        }
        None if ty == Ty::Bool => Interval { lo: 0, hi: 1 },
        None => ANY,
    }
}

/// The values of a type: its range, if it has one.
fn declared(ty: Ty) -> Interval {
    match ty.number() {
        Some(num) => {
            let (lo, hi) = num.bounds();
            Interval {
                lo: lo.units().into(),
                hi: hi.units().into(),
            }
        }
        None => full(ty),
    }
}

/// The value `units` of `ty`, which holds it: every interval is within its representation.
fn fixed(ty: arith::Ty, units: i64) -> Fixed {
    i32::try_from(units)
        .ok()
        .and_then(|u| Fixed::from_units(ty, u))
        .expect("an interval is within its representation")
}

/// The four pairs of ends.
fn corners(a: Interval, b: Interval) -> impl Iterator<Item = (i64, i64)> {
    [(a.lo, b.lo), (a.lo, b.hi), (a.hi, b.lo), (a.hi, b.hi)].into_iter()
}

/// Whether the ideal results `ideal` all fit `ty`, none do, or some.
fn fits(ideal: Interval, ty: arith::Ty) -> Outcome {
    let max = i64::from(ty.precision.max_units());
    let holds = Interval { lo: -max, hi: max };
    let values = Values { ty, interval: ideal };
    if ideal.within(holds) {
        Outcome::Removed(Proof::InRange(values))
    } else {
        let doubt = Doubt::OutOfRange {
            values,
            holds: Values { ty, interval: holds },
        };
        if ideal.meet(holds).is_none() {
            Outcome::AlwaysFails(doubt)
        } else {
            Outcome::Kept(doubt)
        }
    }
}

/// The values of `l` and of `r` for which `l op r` can hold, or `None` if there are none.
fn compared(op: CmpOp, l: Interval, r: Interval) -> Option<(Interval, Interval)> {
    let below = |v: Interval, hi: i64| Interval::new(v.lo, v.hi.min(hi));
    let above = |v: Interval, lo: i64| Interval::new(v.lo.max(lo), v.hi);
    // `v` without `p`, when `p` is one of its ends.
    let without = |v: Interval, p: Interval| match (p.lo == p.hi, v.lo == p.lo, v.hi == p.lo) {
        (true, true, _) => Interval::new(v.lo + 1, v.hi),
        (true, _, true) => Interval::new(v.lo, v.hi - 1),
        _ => Some(v),
    };
    match op {
        CmpOp::Lt => Some((below(l, r.hi - 1)?, above(r, l.lo + 1)?)),
        CmpOp::Le => Some((below(l, r.hi)?, above(r, l.lo)?)),
        CmpOp::Gt => compared(CmpOp::Lt, r, l).map(|(r, l)| (l, r)),
        CmpOp::Ge => compared(CmpOp::Le, r, l).map(|(r, l)| (l, r)),
        CmpOp::Eq => {
            let both = l.meet(r)?;
            Some((both, both))
        }
        CmpOp::Ne => Some((without(l, r)?, without(r, l)?)),
    }
}

/// The checks an operation makes, without knowing its operands.
fn checks_of(rv: &Rvalue) -> Vec<(Check, Guard)> {
    match *rv {
        Rvalue::Binary { mode, .. } => mode.guard().map(|g| (Check::Overflow, g)).into_iter().collect(),
        Rvalue::Div { guard, .. } => vec![(Check::DivideByZero, guard), (Check::Quotient, guard)],
        Rvalue::VecProduct { .. }
        | Rvalue::Length(_)
        | Rvalue::Direction(_)
        | Rvalue::VecArith {
            op: VecArith::Add | VecArith::Sub,
            ..
        } => vec![(Check::Overflow, Guard::Checked)],
        Rvalue::Convert { guard, .. } => guard.map(|g| (Check::Narrowing, g)).into_iter().collect(),
        Rvalue::Use(_)
        | Rvalue::Neg(_)
        | Rvalue::Abs(_)
        | Rvalue::Trig(..)
        | Rvalue::Mul { .. }
        | Rvalue::VecArith { op: VecArith::Scale, .. }
        | Rvalue::Now
        | Rvalue::Global(_) => Vec::new(),
    }
}

/// Warns of each check that fails every time it runs (semantics 3.2). One that saturates raises
/// no alarm, so it isn't one.
pub fn warn_always_failing(facts: &Facts, diagnostics: &mut Diagnostics) {
    for record in &facts.checks {
        let Outcome::AlwaysFails(doubt) = record.outcome else {
            continue;
        };
        if record.guard != Guard::Checked {
            continue;
        }
        let message = match record.check {
            Check::Overflow => "this always overflows",
            Check::Quotient => "this quotient never fits its type",
            Check::DivideByZero => "this always divides by zero",
            Check::Narrowing => "this value is never in the range it's converted to",
            Check::LoopBound => "this loop always runs past its bound",
            Check::User(_) => "this check always fails",
        };
        let label = match doubt {
            Doubt::OutOfRange { values, holds } => {
                format!(
                    "it's {}, and `{}` holds {}",
                    values.text(),
                    Num::plain(values.ty),
                    holds.text()
                )
            }
            Doubt::ZeroDivisor(_) => "the divisor is always 0".to_string(),
            Doubt::Reached => "every path here fails it".to_string(),
        };
        diagnostics.warn(
            Diagnostic::warning(Code::CheckAlwaysFails, message, record.span, label)
                .with_note("the check stays in, and raises its alarm each time it runs"),
        );
    }
}

#[cfg(test)]
mod tests {
    use syntax::SourceMap;

    use crate::{Compilation, Options, compile};

    fn compiled(text: &str) -> Compilation {
        let mut sources = SourceMap::new();
        let entry = sources.add("main.moon", text);
        compile(sources, entry, Options::default())
    }

    /// What each `goto wait(for: d)` in the body named `name` gives as `d`, as `lo..hi`.
    fn waits(c: &Compilation, name: &str) -> Vec<String> {
        let (mir, facts) = (c.mir.as_ref().expect("built"), c.facts.as_ref().expect("analysed"));
        let (body, _) = mir
            .bodies
            .iter_enumerated()
            .find(|(_, b)| c.interner.get(b.name) == name)
            .unwrap_or_else(|| panic!("`{name}` is built"));
        facts.waits(body).iter().map(|(_, v)| v.text()).collect()
    }

    #[test]
    fn a_wait_records_the_least_its_gap_can_be() {
        let c = compiled(
            "type Gap = time in 2cs .. 7cs;\n\
             state main () { goto pause(d: 2cs); }\n\
             state pause (d: Gap) {\n\
                 if d > 3cs { goto wait(for: 1cs + d) then goto pause(d: 2cs); }\n\
                 goto wait(for: d) then goto pause(d: 7cs);\n\
             }\n\
             state fixed () { goto wait(for: 5cs) then goto fixed(); }\n\
             state never (d: Gap) { if d > 7cs { goto wait(for: d) then goto never(d: 2cs); } done; }\n",
        );
        assert!(!c.has_untimed_errors(), "{:?}", c.diagnostics);
        // A `time` is whole centiseconds, so past `d > 3cs`, `d` is 4cs or more.
        assert_eq!(waits(&c, "pause"), ["5..8", "2..3"]);
        assert_eq!(waits(&c, "fixed"), ["5"]);
        // A `goto` no path reaches records nothing.
        assert!(waits(&c, "never").is_empty());
    }
}
