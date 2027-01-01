//! MIR: one control-flow graph per function, over typed slots. Evaluation order is explicit:
//! every intermediate value has a slot, every call's arguments are operands that were computed
//! before it, and every `if`, loop, `and` and `or` is blocks joined by terminators. `build` makes
//! it from HIR.

use std::{
    collections::HashSet,
    fmt::{self, Write},
};

use agc::{
    Op,
    arith::{Fixed, Precision},
};
use syntax::{
    Span, define_id,
    index::{Idx, IndexVec},
};

use crate::{
    alarm::{AlarmCode, Check},
    effect::Effect,
    hir::{self, ArithMode, ArithOp, CmpOp, FnId, FnKind, Guard, RuntimeState, TestEnd, VecProduct, num_text},
    symbol::{Interner, Symbol},
    types::{EnumId, Num, OptionLayout, Ty, TyId, Types, VariantIdx},
    verify::{VerifyError, Where},
};

define_id!(pub struct SlotId, "s");
define_id!(pub struct BodyId, "body");
define_id!(pub struct BlockId, "bb");

/// The program as bodies of code. Each state, sub and task run is one body; verbs will be bodies
/// too. Bodies the compiler makes have no HIR function.
pub struct Mir {
    pub bodies: IndexVec<BodyId, Body>,
    /// The body of each HIR function.
    pub body_of: IndexVec<FnId, BodyId>,
    /// Every job, as HIR numbers them. Lowering runs those `MAIN` starts, and those they start
    /// (proposal jobs-and-scheduler, 3).
    pub jobs: IndexVec<hir::JobId, Job>,
    /// `MAIN`, the job a fresh start starts.
    pub main: hir::JobId,
    /// `DSKY`, pinball's job, at its fixed row.
    pub dsky: hir::JobId,
    /// Every task, as HIR numbers them. Lowering runs those reachable code arms.
    pub tasks: IndexVec<hir::TaskId, Task>,
    /// Every program, as HIR numbers them. Lowering tables those reachable code names, and
    /// their aborts.
    pub programs: IndexVec<hir::ProgramId, Program>,
    /// `P00`, the program a fresh start selects.
    pub idle: hir::ProgramId,
    /// Each `goto` that checks its state's `requires`, for the check after range analysis that
    /// a plain one can't fail (E0811) and that an `else` can run (W0007).
    pub requires_checks: Vec<RequiresCheck>,
    /// The module-level `var`s, as HIR numbers them.
    pub globals: IndexVec<hir::GlobalId, Global>,
    /// What the program puts on the downlist, as HIR has it.
    pub downlist: Vec<hir::Downlisted>,
}

/// A module-level `var`: words the jobs share, which one root writes (proposal
/// jobs-and-scheduler, 4.1).
pub struct Global {
    pub name: Symbol,
    pub ty: TyId,
    /// Its value when the program starts: each part's word offset and constant, in order. A word
    /// no part covers, a tagged `None`'s payload, is +0.
    pub init: Vec<(u32, Const)>,
    /// A `pad var`: the ground loads it, and the fresh start leaves it alone (`init` is empty).
    pub pad: bool,
    /// A stdlib module's: one no root touches takes no words.
    pub stdlib: bool,
    pub span: Span,
}

/// A job: a singleton whose code starts at its `start` state, with no arguments.
pub struct Job {
    pub name: Symbol,
    /// In `hir::Job::PRIORITIES`, higher first: the verifier checks it.
    pub priority: u16,
    pub on_error: hir::OnError,
    /// A state with no parameters.
    pub start: BodyId,
}

/// A task: code T3RUPT runs, from its `run` to its end, each time its timer entry is due.
pub struct Task {
    pub name: Symbol,
    /// In centiseconds, in `hir::Task::EVERY`: `None` for a one-shot task.
    pub every: Option<u32>,
    /// `Abort` or `Continue`.
    pub on_error: hir::OnError,
    pub timer: hir::Timer,
    /// A `BodyKind::Run`.
    pub run: BodyId,
}

/// A program: the jobs a select starts and the tasks it arms, the number `MODREG` shows, and the
/// program an abort in it selects.
pub struct Program {
    pub name: Symbol,
    /// In `hir::Program::NUMBERS`.
    pub number: u16,
    pub abort: hir::ProgramId,
    pub jobs: Vec<hir::JobId>,
    pub tasks: Vec<hir::TaskId>,
    pub span: Span,
}

/// A `goto wait(for: d)`: the block that ends in its save, and `d`, read where the block ends.
#[derive(Debug, Clone, Copy, PartialEq, Eq)]
pub struct WaitFor {
    pub block: BlockId,
    pub gap: Operand,
}

/// A loop MIR building made, and how often it can go round: the record that yields and WCET read
/// (proposal timing, 2.3). The verifier checks it against the blocks it names.
#[derive(Debug, Clone, Copy, PartialEq, Eq)]
pub struct LoopBound {
    pub kind: LoopKind,
    /// Where each time round starts.
    pub head: BlockId,
    /// The block whose `goto head` is the loop's one back edge.
    pub back: BlockId,
    /// How many times the back edge can be taken each time the loop is entered: the head runs
    /// once more than that.
    pub back_edges: u32,
    /// The loop statement.
    pub span: Span,
}

#[derive(Debug, Clone, Copy, PartialEq, Eq)]
pub enum LoopKind {
    /// `for i in lo..=hi`: the counter starts at `lo`, and after the body the loop is left when
    /// it's `hi`, and otherwise it's stepped on by 1, so there are `hi - lo` back edges.
    For { counter: SlotId, lo: i16, hi: i16 },
    /// `while c bound n`: the counter starts at `n`, and each time round the loop is left when
    /// it's 0, and otherwise it's 1 less, so there are at most `n` back edges.
    While { left: SlotId, bound: i16 },
}

/// Where a `goto` checks its state's `requires`: the clauses it checks branch in turn to the
/// next, or each to a failing block of its own, and the last one to `pass`, which saves. A
/// failing block goes to the `else` block, or for a plain `goto` to the same save, and then
/// must be dead.
pub struct RequiresCheck {
    pub body: BodyId,
    pub pass: BlockId,
    /// Each clause checked, by its index in the state's `requires`, and its failing block.
    pub fails: Vec<(usize, BlockId)>,
    /// The `goto` statement.
    pub span: Span,
    pub state: FnId,
    pub has_else: bool,
}

/// The `goto … then` an arm is an arm of.
#[derive(Debug, Clone, Copy, PartialEq, Eq)]
pub struct ArmOf {
    /// The state or arm the `goto` is in.
    pub caller: FnId,
    /// The state it goes to, whose `exit` enters the arm.
    pub state: BodyId,
    /// Which of `state`'s sites it is: what the `goto` saves, `Const::Site(state, site)`.
    pub site: hir::SiteIdx,
}

pub struct Body {
    pub kind: BodyKind,
    /// The HIR function the body is the code of, if it has one.
    pub origin: Option<FnId>,
    /// `name` or `$module::name`, for dumps and listings.
    pub name: Symbol,
    /// The job or task whose block it's in, if it's in one.
    pub owner: Option<hir::Owner>,
    /// For an arm, the `goto … then` it's an arm of: an `exit` reaches it only in a root whose
    /// live code makes that site.
    pub arm_of: Option<ArmOf>,
    /// What it declares (semantics 6.4): `once` only for a sub written `sub f(…) once`.
    pub effect: Effect,
    /// `Unit` when it returns nothing.
    pub ret: TyId,
    /// The parameters are the first slots, in order. A state's keep their values across a
    /// restart: only a `goto` writes them, saved with it (semantics 6.1).
    pub param_count: u32,
    /// The last parameters of an arm, which no `goto` writes: the caller's values it reads, and
    /// the pending return it hands on, each read in place where the caller keeps it (proposal
    /// state-exits, 6). The rest are the exit's values.
    pub in_place: Vec<InPlace>,
    pub slots: IndexVec<SlotId, SlotDecl>,
    /// `bb0` is the entry.
    pub blocks: IndexVec<BlockId, Block>,
    /// Each `for` and `while` in the body, which are its only loops (proposal timing, 2.3).
    pub loops: Vec<LoopBound>,
    /// Each `goto wait(for: d)` in the body: its sleep's gap is `d`'s least value (load.md 6.3).
    pub waits: Vec<WaitFor>,
    pub span: Span,
}

/// Where a parameter read in place is: a slot of another body, which keeps it until the arm
/// that reads it has gone on. It's never itself in place.
#[derive(Debug, Clone, Copy, PartialEq, Eq, Hash)]
pub struct InPlace {
    pub body: BodyId,
    pub slot: SlotId,
}

impl Body {
    /// What `stmt` does on the interpreter, as messages name it, if it runs there: a product of
    /// two `dp`s, a division by a `dp`, or a dot product.
    #[must_use]
    pub fn interprets(&self, stmt: &Stmt, types: &Types) -> Option<&'static str> {
        let double = |op: &Operand| match op {
            Operand::Slot(s) => types.words(self.slots[*s].ty) == 2,
            Operand::Part(p) => types.words(p.ty) == 2,
            Operand::Const(c) => matches!(c.ty(), Ty::Num(n) if n.words() == 2),
        };
        match stmt {
            Stmt::Assign {
                rv: Rvalue::Mul { l, r },
                ..
            } if double(l) && double(r) => Some("`dp * dp`"),
            Stmt::Assign {
                rv: Rvalue::Div { r, .. },
                ..
            } if double(r) => Some("`/` by a `dp`"),
            Stmt::Assign {
                rv: Rvalue::VecProduct { op, .. },
                ..
            } => Some(match op {
                VecProduct::Dot => "`dot`",
                VecProduct::Cross => "`cross`",
                VecProduct::Mxv => "`m * v`",
                VecProduct::Vxm => "`transpose(m) * v`",
            }),
            Stmt::Assign {
                rv: Rvalue::VecArith { op: VecArith::Scale, .. },
                ..
            } => Some("`dp * dp`"),
            Stmt::Assign {
                rv: Rvalue::Length(_), ..
            } => Some("`abs` of a `vec`"),
            Stmt::Assign {
                rv: Rvalue::Direction(_),
                ..
            } => Some("`unit`"),
            _ => None,
        }
    }

    /// Whether `stmt` is interpretive code with a basic form, which lowering uses where the
    /// interpreter can't run (a task, an abort program's job, after a committed action): a
    /// `vec<dp>` sum or difference, `VAD` or `VSU`, else a `DAS` for each component.
    #[must_use]
    pub fn interprets_where_it_can(stmt: &Stmt) -> bool {
        matches!(
            stmt,
            Stmt::Assign {
                rv: Rvalue::VecArith {
                    op: VecArith::Add | VecArith::Sub,
                    ..
                },
                ..
            }
        )
    }

    /// The parameters' slots, in declaration order.
    pub fn params(&self) -> impl ExactSizeIterator<Item = SlotId> + use<> {
        (0..self.param_count as usize).map(SlotId::new)
    }

    /// The parameters a `goto` into the body writes: those not read in place.
    pub fn saved_params(&self) -> impl ExactSizeIterator<Item = SlotId> + use<> {
        (0..self.param_count as usize - self.in_place.len()).map(SlotId::new)
    }

    /// Where `slot` is kept, if it's a parameter read in place.
    #[must_use]
    pub fn in_place(&self, slot: SlotId) -> Option<InPlace> {
        let first = self.param_count as usize - self.in_place.len();
        slot.index().checked_sub(first).and_then(|i| self.in_place.get(i)).copied()
    }

    /// The slots some statement writes.
    pub fn written(&self) -> HashSet<SlotId> {
        self.blocks
            .iter()
            .flat_map(|block| &block.stmts)
            .filter_map(Stmt::written)
            .collect()
    }

    /// Whether `l` is the shape MIR building gives a loop, the shape its bound rests on (proposal
    /// timing, 2.3), and if not, how it isn't.
    pub fn check_loop(&self, l: &LoopBound) -> Result<(), String> {
        let block = |b: BlockId| self.blocks.get(b).ok_or_else(|| format!("{b} isn't a block"));
        block(l.head)?;
        if !matches!(block(l.back)?.term, Terminator::Goto { target, .. } if target == l.head) {
            return Err(format!("{} doesn't go to the head", l.back));
        }
        // The blocks round the loop: those from which `back` is reached without passing the head.
        let mut preds: IndexVec<BlockId, Vec<BlockId>> = self.blocks.iter().map(|_| Vec::new()).collect();
        for (from, b) in self.blocks.iter_enumerated() {
            for to in b.term.successors() {
                if preds.contains(to) {
                    preds[to].push(from);
                }
            }
        }
        let mut inside: IndexVec<BlockId, bool> = self.blocks.iter().map(|_| false).collect();
        inside[l.head] = true;
        let mut work = vec![l.back];
        while let Some(b) = work.pop() {
            if !inside[b] {
                inside[b] = true;
                work.extend(&preds[b]);
            }
        }
        let (counter, start, step, leave_at, back_edges) = match l.kind {
            LoopKind::For { counter, lo, hi } if lo <= hi => (counter, lo, ArithOp::Add, hi, u32::from(hi.abs_diff(lo))),
            LoopKind::For { lo, hi, .. } => return Err(format!("its range {lo}..{hi} is empty")),
            LoopKind::While { left, bound } if bound >= 1 => (left, bound, ArithOp::Sub, 0, u32::from(bound.unsigned_abs())),
            LoopKind::While { bound, .. } => return Err(format!("its bound {bound} is under 1")),
        };
        if l.back_edges != back_edges {
            return Err(format!("{} back edges, where its shape allows {back_edges}", l.back_edges));
        }
        if self.slots.get(counter).is_none_or(|d| matches!(d.kind, SlotKind::Param(_))) {
            return Err(format!("its counter {counter} isn't a local or a temporary"));
        }
        // The counter has two writes: its start, outside the loop, and its step, inside.
        let writes: Vec<(BlockId, &Stmt)> = self
            .blocks
            .iter_enumerated()
            .flat_map(|(b, block)| block.stmts.iter().map(move |s| (b, s)))
            .filter(|(_, s)| s.written() == Some(counter))
            .collect();
        let is_start =
            |s: &Stmt| matches!(s, Stmt::Assign { dst: Place::Slot(_), rv: Rvalue::Use(k), .. } if *k == Operand::int(start));
        let is_step = |s: &Stmt| {
            matches!(s, Stmt::Assign {
                dst: Place::Slot(_),
                rv: Rvalue::Binary { op, mode: ArithMode::Wrap, l: Operand::Slot(c), r },
                ..
            } if *op == step && *c == counter && *r == Operand::int(1))
        };
        let [(start_at, first), (step_at, second)] = writes[..] else {
            return Err(format!("its counter {counter} has {} writes, not 2", writes.len()));
        };
        let ((start_at, _), (step_at, _)) = match (is_start(first), is_step(second), is_start(second), is_step(first)) {
            (true, true, ..) => ((start_at, first), (step_at, second)),
            (.., true, true) => ((step_at, second), (start_at, first)),
            _ => return Err(format!("its counter {counter} isn't started at {start} and stepped by 1")),
        };
        if inside[start_at] || !inside[step_at] {
            return Err(format!(
                "its counter {counter} is started inside the loop or stepped outside it"
            ));
        }
        // The step's one way in is the test that leaves the loop when the counter is done.
        let [test] = preds[step_at][..] else {
            return Err(format!("{step_at}, the step, has another way in than the test"));
        };
        let leaves = matches!(block(test)?.term, Terminator::Branch {
            cond: Cond::Compare { op: CmpOp::Eq, l: Operand::Slot(c), r },
            then,
            else_,
            ..
        } if c == counter && r == Operand::int(leave_at) && inside.get(then) == Some(&false) && else_ == step_at);
        if !leaves {
            return Err(format!(
                "{test} doesn't leave the loop when {counter} is {leave_at}, and step it otherwise"
            ));
        }
        // And every way round passes the step.
        let mut seen: IndexVec<BlockId, bool> = self.blocks.iter().map(|_| false).collect();
        let mut work = vec![l.head];
        while let Some(b) = work.pop() {
            if b == l.back && b != step_at {
                return Err(format!("{} is reached from the head without passing the step", l.back));
            }
            if b != step_at && seen.get(b) == Some(&false) && inside[b] {
                seen[b] = true;
                work.extend(self.blocks[b].term.successors());
            }
        }
        Ok(())
    }

    /// Which blocks a path from `bb0` reaches.
    #[must_use]
    pub fn reachable(&self) -> IndexVec<BlockId, bool> {
        let mut seen: IndexVec<BlockId, bool> = self.blocks.iter().map(|_| false).collect();
        let mut stack = vec![BlockId::new(0)];
        while let Some(b) = stack.pop() {
            if !self.blocks.contains(b) || seen[b] {
                continue;
            }
            seen[b] = true;
            stack.extend(self.blocks[b].term.successors());
        }
        seen
    }
}

/// What a body is the code of (architecture 5.5). Verbs join with the feature that makes them.
#[derive(Debug, Clone, Copy, PartialEq, Eq)]
pub enum BodyKind {
    State,
    Sub,
    /// A task's `run`: a sub with no parameters and no return that nothing calls. T3RUPT enters
    /// it, and its return is the task's end, a save.
    Run,
}

impl BodyKind {
    /// The keyword in dumps.
    #[must_use]
    pub fn keyword(self) -> &'static str {
        match self {
            BodyKind::State => "state",
            BodyKind::Sub => "sub",
            BodyKind::Run => "run",
        }
    }
}

impl From<FnKind> for BodyKind {
    fn from(kind: FnKind) -> Self {
        match kind {
            FnKind::State => BodyKind::State,
            FnKind::Sub => BodyKind::Sub,
        }
    }
}

pub struct SlotDecl {
    pub ty: TyId,
    pub kind: SlotKind,
    pub span: Span,
}

#[derive(Debug, Clone, Copy, PartialEq, Eq)]
pub enum SlotKind {
    Param(Symbol),
    /// A `let` or a `for` counter.
    Local(Symbol),
    /// A `var`. Range analysis knows it only by its type's range after it's assigned (semantics
    /// 3.2), so every write to one is its final value: never an intermediate one.
    Var(Symbol),
    /// An intermediate value: the result of an operator or a call, or a loop's bound.
    Temp,
}

/// Statements, then the terminator that says where control goes next. A block has no span of
/// its own: its statements and terminator each have one.
pub struct Block {
    pub stmts: Vec<Stmt>,
    pub term: Terminator,
}

pub enum Stmt {
    Assign {
        dst: Place,
        rv: Rvalue,
        span: Span,
    },
    /// `args` are in the callee's parameter order. `dst` is set when the callee returns a value.
    Call {
        dst: Option<SlotId>,
        callee: BodyId,
        args: Vec<Operand>,
        span: Span,
    },
    /// One instruction, with the effect it declares.
    Asm {
        op: Op,
        operand: AsmOperand,
        effect: Effect,
        span: Span,
    },
    /// `$tests::set_raw`: stores the words of `value`, a number, in the test words from `slot` on.
    SetRaw {
        slot: u8,
        value: Operand,
        span: Span,
    },
    /// `goto $tests::pass` or `goto $tests::fail(code: n)`: records how the test ended in
    /// `TESTEND`. A `done` follows it.
    TestEnd {
        end: TestEnd,
        span: Span,
    },
    /// A check failed: records its alarm. Under `OnError::Abort` the program ends here, and under
    /// `Restart` the job runs its state again; under `Continue`, it goes on with the next statement.
    Fail {
        check: Check,
        span: Span,
    },
    /// `alarm(code)`: records the alarm and goes on, whatever the error policy.
    Alarm {
        code: AlarmCode,
        span: Span,
    },
    /// `G = value`, `G` a module-level `var`. Lowering says where it goes: the writer's working
    /// copy, which its next save copies to `G`.
    StoreGlobal {
        global: hir::GlobalId,
        value: Operand,
        span: Span,
    },
    /// `$core::start(job)` or `$core::stop(job)`, `job` a `Job`: recorded in the root's request
    /// words, which its next save applies (proposal jobs-and-scheduler, 3.2). Not an action: a
    /// restart before the save drops it, and the body's next run makes it again.
    Request {
        request: hir::Request,
        target: Operand,
        span: Span,
    },
    /// `$core::arm(task, at: at)`, `task` a `Task` and `at` a `time`: recorded in the root's
    /// arm word, with the time, which its next save applies (proposal jobs-and-scheduler, 3.2).
    /// Not an action, as a request isn't.
    Arm {
        task: Operand,
        at: Operand,
        span: Span,
    },
}

impl Stmt {
    /// Every operand it reads.
    #[must_use]
    pub fn operands(&self) -> Vec<Operand> {
        let mut out = Vec::new();
        match self {
            Stmt::Assign { rv, .. } => {
                let _ = rv.clone().map_operands(|op| {
                    out.push(op);
                    op
                });
            }
            Stmt::Call { args, .. } => out.extend(args.iter().copied()),
            Stmt::SetRaw { value, .. } | Stmt::StoreGlobal { value, .. } => out.push(*value),
            Stmt::Request { target, .. } => out.push(*target),
            Stmt::Arm { task, at, .. } => out.extend([*task, *at]),
            Stmt::Asm { .. } | Stmt::TestEnd { .. } | Stmt::Fail { .. } | Stmt::Alarm { .. } => {}
        }
        out
    }

    /// Whether it reads or writes `slot`, or a part of it.
    #[must_use]
    pub fn touches(&self, slot: SlotId) -> bool {
        self.written() == Some(slot)
            || matches!(self, Stmt::Asm { operand: AsmOperand::Slot(s), .. } if *s == slot)
            || self
                .operands()
                .iter()
                .any(|op| matches!(op, Operand::Slot(s) | Operand::Part(Part { slot: s, .. }) if *s == slot))
    }

    /// The slot it writes, if it writes one.
    #[must_use]
    pub fn written(&self) -> Option<SlotId> {
        match self {
            Stmt::Assign { dst, .. } => Some(dst.slot()),
            Stmt::Call { dst: Some(dst), .. } => Some(*dst),
            Stmt::Asm {
                op,
                operand: AsmOperand::Slot(s),
                ..
            } if op.writes_operand() => Some(*s),
            Stmt::Call { dst: None, .. }
            | Stmt::Asm { .. }
            | Stmt::SetRaw { .. }
            | Stmt::TestEnd { .. }
            | Stmt::Fail { .. }
            | Stmt::Alarm { .. }
            | Stmt::StoreGlobal { .. }
            | Stmt::Request { .. }
            | Stmt::Arm { .. } => None,
        }
    }

    #[must_use]
    pub fn span(&self) -> Span {
        match self {
            Stmt::Assign { span, .. }
            | Stmt::Call { span, .. }
            | Stmt::Asm { span, .. }
            | Stmt::SetRaw { span, .. }
            | Stmt::TestEnd { span, .. }
            | Stmt::Fail { span, .. }
            | Stmt::Alarm { span, .. }
            | Stmt::StoreGlobal { span, .. }
            | Stmt::Request { span, .. }
            | Stmt::Arm { span, .. } => *span,
        }
    }
}

#[derive(Debug, Clone, PartialEq, Eq)]
pub enum AsmOperand {
    None,
    Runtime(agc::runtime::Symbol),
    Slot(SlotId),
}

#[derive(Clone)]
pub enum Rvalue {
    Use(Operand),
    /// `-x`, on a number. It always fits: ones' complement is symmetric.
    Neg(Operand),
    /// `abs(x)`, on a number. It always fits, for the same reason.
    Abs(Operand),
    /// `sin(x)` or `cos(x)` of an `sp<B-1>` angle, an `sp<B0>`: `SPSIN` or `SPCOS`, under `INHINT`.
    Trig(Trig, Operand),
    /// `+` or `-`: both operands and the result have the same number type.
    Binary {
        op: ArithOp,
        mode: ArithMode,
        l: Operand,
        r: Operand,
    },
    /// The product, a `dp` at the sum of the scales (semantics 3.1): exact, or truncated toward
    /// zero when an operand is a `dp`. Two `dp`s multiply on the interpreter.
    Mul {
        l: Operand,
        r: Operand,
    },
    /// `dot(l, r)` or `cross(l, r)` of two `vec<dp>`s, at the sum of the scales, on the
    /// interpreter. `dot` is a `dp`, whose `DOT` truncates each product; it overflows if the sum
    /// of the first two components' products does, or the whole sum: the overflow check is both.
    /// `cross` is a `vec<dp>`, whose `VXV` truncates each component's two products and overflows
    /// if a component's difference of them does.
    VecProduct {
        op: VecProduct,
        l: Operand,
        r: Operand,
    },
    /// `abs(v)`, the length of a `vec<dp>`: a `dp` at its scale, on the interpreter's `ABVAL`
    /// (`agc::interp::abval`), within `agc::interp::ABS_ERROR` of the exact length. It overflows
    /// if the sum of the components' squares does.
    Length(Operand),
    /// `unit(v)`, the direction of a `vec<dp>`: a dimensionless `vec<dp<B1>>`, on the
    /// interpreter's `UNIT` (`agc::interp::unit`). It fails as an overflow if the sum of the
    /// components' squares overflows, or is too small for a root (a zero vector, or one within a
    /// few units of it), and the result is then a zero vector.
    Direction(Operand),
    /// A whole `vec<dp>` on the interpreter. `Add` and `Sub` are a checked sum or difference
    /// of two `vec<dp>`s of the result's type, whose lanes have no declared range: `VAD` or
    /// `VSU`, overflowing if a component does, and leaving that component wrapped (`DAS`'s).
    /// `Scale` is `l`, a `vec<dp>`, times `r`, a `dp`, at the sum of the scales: `VXSC`, each
    /// component rounded (`agc::interp::vxsc`), never overflowing.
    VecArith {
        op: VecArith,
        l: Operand,
        r: Operand,
    },
    /// The quotient, an `sp` at the destination's scale. The divisor is an `sp`. A divisor of
    /// ±0, or a quotient the destination doesn't hold, is handled as `guard` says.
    Div {
        l: Operand,
        r: Operand,
        guard: Guard,
    },
    /// A number converted to the destination's number type: its value, rounded towards zero to
    /// the destination's resolution. `guard` is how a value the destination doesn't hold is
    /// handled, and `None` for a widening, which always fits.
    Convert {
        value: Operand,
        guard: Option<Guard>,
    },
    /// `$clock::now()`: the mission clock, a `time`.
    Now,
    /// A module-level `var`'s value.
    Global(hir::GlobalId),
}

/// A [`Rvalue::Trig`] function.
#[derive(Debug, Clone, Copy, PartialEq, Eq)]
pub enum Trig {
    Sin,
    Cos,
}

impl Trig {
    #[must_use]
    pub fn name(self) -> &'static str {
        match self {
            Trig::Sin => "sin",
            Trig::Cos => "cos",
        }
    }
}

/// A [`Rvalue::VecArith`] operation.
#[derive(Debug, Clone, Copy, PartialEq, Eq)]
pub enum VecArith {
    Add,
    Sub,
    Scale,
}

impl VecArith {
    #[must_use]
    pub fn name(self) -> &'static str {
        match self {
            VecArith::Add => "vad",
            VecArith::Sub => "vsu",
            VecArith::Scale => "vxsc",
        }
    }
}

impl Rvalue {
    /// Whether it reads `slot`, or a part of it.
    #[must_use]
    pub fn reads(&self, slot: SlotId) -> bool {
        let mut reads = false;
        let _ = self.clone().map_operands(|op| {
            reads |= matches!(op, Operand::Slot(s) | Operand::Part(Part { slot: s, .. }) if s == slot);
            op
        });
        reads
    }

    /// The same operation on the operands `f` gives for each of these.
    #[must_use]
    pub fn map_operands(self, mut f: impl FnMut(Operand) -> Operand) -> Rvalue {
        match self {
            Rvalue::Use(x) => Rvalue::Use(f(x)),
            Rvalue::Now => Rvalue::Now,
            Rvalue::Global(g) => Rvalue::Global(g),
            Rvalue::Neg(x) => Rvalue::Neg(f(x)),
            Rvalue::Abs(x) => Rvalue::Abs(f(x)),
            Rvalue::Trig(op, x) => Rvalue::Trig(op, f(x)),
            Rvalue::Binary { op, mode, l, r } => Rvalue::Binary {
                op,
                mode,
                l: f(l),
                r: f(r),
            },
            Rvalue::Mul { l, r } => Rvalue::Mul { l: f(l), r: f(r) },
            Rvalue::VecProduct { op, l, r } => Rvalue::VecProduct { op, l: f(l), r: f(r) },
            Rvalue::VecArith { op, l, r } => Rvalue::VecArith { op, l: f(l), r: f(r) },
            Rvalue::Length(v) => Rvalue::Length(f(v)),
            Rvalue::Direction(v) => Rvalue::Direction(f(v)),
            Rvalue::Div { l, r, guard } => Rvalue::Div { l: f(l), r: f(r), guard },
            Rvalue::Convert { value, guard } => Rvalue::Convert { value: f(value), guard },
        }
    }
}

/// Words of a slot that hold a value of their own: a field of a record, or of a record in one,
/// or an `Option`'s payload or tag.
/// `word` is how far into the slot it starts, and `ty` is its type, which says how many words
/// it has.
#[derive(Debug, Clone, Copy, PartialEq, Eq)]
pub struct Part {
    pub slot: SlotId,
    pub word: u8,
    pub ty: TyId,
}

impl fmt::Display for Part {
    fn fmt(&self, f: &mut fmt::Formatter<'_>) -> fmt::Result {
        write!(f, "{}[{}]", self.slot, self.word)
    }
}

/// Where an assignment writes: a whole slot, or a part of one.
#[derive(Debug, Clone, Copy, PartialEq, Eq)]
pub enum Place {
    Slot(SlotId),
    Part(Part),
}

impl Place {
    /// The slot it's in.
    #[must_use]
    pub fn slot(self) -> SlotId {
        match self {
            Place::Slot(s) | Place::Part(Part { slot: s, .. }) => s,
        }
    }

    /// Reading it.
    #[must_use]
    pub fn operand(self) -> Operand {
        match self {
            Place::Slot(s) => Operand::Slot(s),
            Place::Part(p) => Operand::Part(p),
        }
    }
}

impl fmt::Display for Place {
    fn fmt(&self, f: &mut fmt::Formatter<'_>) -> fmt::Result {
        match self {
            Place::Slot(s) => s.fmt(f),
            Place::Part(p) => p.fmt(f),
        }
    }
}

#[derive(Debug, Clone, Copy, PartialEq, Eq)]
pub enum Operand {
    Slot(SlotId),
    Part(Part),
    Const(Const),
}

/// A value known when the program is compiled.
#[derive(Debug, Clone, Copy, PartialEq, Eq)]
pub enum Const {
    Bool(bool),
    Num(Fixed),
    /// A variant of an enum, whose word is its index.
    Enum(EnumId, VariantIdx),
    /// `None` of an `Option` of this payload type, one that has a word to spare for it
    /// (`OptionLayout::Niche`). An `Option` with a tag has no constant: its `None` is its tag.
    None(TyId),
    /// A job's handle, whose word is its row in the job table: lowering numbers the rows.
    Job(hir::JobId),
    /// A task's handle, whose word is its row in the task table.
    Task(hir::TaskId),
    /// A program's handle, whose word is its row in the program table.
    Program(hir::ProgramId),
    /// The number of a `goto … then` into `state`, which its `exit` dispatches on: lowering
    /// numbers, in each context, only the sites the context's code makes, from 0.
    Site(BodyId, hir::SiteIdx),
}

impl Operand {
    /// The `int` constant `n`.
    #[must_use]
    pub fn int(n: i16) -> Operand {
        let n = Fixed::from_units(agc::arith::Ty::INT, i32::from(n)).expect("an `i16` is a word");
        Operand::Const(Const::Num(n))
    }

    /// The slot it reads, if it reads one.
    #[must_use]
    pub fn slot(self) -> Option<SlotId> {
        match self {
            Operand::Slot(s) | Operand::Part(Part { slot: s, .. }) => Some(s),
            Operand::Const(_) => None,
        }
    }
}

impl Const {
    /// Its type.
    #[must_use]
    pub fn ty(self) -> Ty {
        match self {
            Const::Bool(_) => Ty::Bool,
            Const::Num(n) => Ty::Num(Num::plain(n.ty())),
            Const::Enum(e, _) => Ty::Enum(e),
            Const::None(payload) => Ty::Option(payload),
            Const::Job(_) => Ty::Job,
            Const::Task(_) => Ty::Task,
            Const::Program(_) => Ty::Program,
            Const::Site(..) => Ty::INT,
        }
    }
}

/// The condition of a branch. Architecture 5.6 sketches a branch on an operand; a comparison
/// is its own kind so that lowering can branch on the difference directly, without making a
/// `bool` first.
#[derive(Debug, Clone, Copy, PartialEq, Eq)]
pub enum Cond {
    /// A `bool`: true when it's +1.
    Test(Operand),
    /// Two numbers of one type, or two `bool`s for `==` and `!=`.
    Compare { op: CmpOp, l: Operand, r: Operand },
}

pub enum Terminator {
    Goto {
        target: BlockId,
        span: Span,
    },
    Branch {
        cond: Cond,
        then: BlockId,
        else_: BlockId,
        span: Span,
    },
    /// A sub returns to its caller.
    Return {
        value: Option<Operand>,
        span: Span,
    },
    /// A state is done: its job ends, with a save of the exit phase so a restart doesn't start
    /// it again. With one job, that ends the program.
    Done {
        span: Span,
    },
    /// `goto state(args)`, the only checkpoint in a state: `args` are in the order of `state`'s
    /// saved parameters (those not read in place), evaluated in the old state. A journaled save
    /// writes them to `state`'s parameters and makes its entry the current restart point; then
    /// `state`'s body starts afresh (semantics 6.1). A restart before the save runs the old state
    /// again; one after it enters `state`. An argument that is the parameter it gives, in a `goto`
    /// of a state to itself or one an arm reads in place, isn't copied, and none reads another of
    /// `state`'s parameters: `build` copies that into a temp, so a save run again reads what it
    /// read the first time.
    GotoState {
        state: BodyId,
        args: Vec<Operand>,
        span: Span,
    },
    /// `goto abort(alarm: code)` or `goto restart(alarm: code)`, into a state the runtime
    /// provides. An abort is the runtime's abort path, a save of its own: it records `alarm`,
    /// lights PROG, ends the root and selects the abort program, so a restart after the path
    /// begins only finishes it and records nothing again. A restart is `BAILOUT`: it records `alarm`
    /// and restarts the job in the state it's in, which runs again from its entry.
    GotoRuntime {
        state: RuntimeState,
        alarm: AlarmCode,
        span: Span,
    },
    /// `exit`: goes on to `blocks[i]` for the pending return `site` that names site `i` of
    /// `state`, the state the exit is of (its home, for an exit in an arm). Each of those blocks
    /// has no statements and ends in the `goto` into that site's arm, with the exit's values.
    Exit {
        state: BodyId,
        site: Operand,
        blocks: Vec<BlockId>,
        span: Span,
    },
    /// No path reaches here. `span` is where the code would fall through: the end of the
    /// body, for a block after the last `return`.
    Unreachable {
        span: Span,
    },
}

impl Terminator {
    /// The blocks control can go to next.
    #[must_use]
    pub fn successors(&self) -> Vec<BlockId> {
        match self {
            Terminator::Goto { target, .. } => vec![*target],
            Terminator::Branch { then, else_, .. } => vec![*then, *else_],
            Terminator::Exit { blocks, .. } => blocks.clone(),
            Terminator::Return { .. }
            | Terminator::Done { .. }
            | Terminator::GotoState { .. }
            | Terminator::GotoRuntime { .. }
            | Terminator::Unreachable { .. } => Vec::new(),
        }
    }

    #[must_use]
    pub fn span(&self) -> Span {
        match self {
            Terminator::Goto { span, .. }
            | Terminator::Branch { span, .. }
            | Terminator::Exit { span, .. }
            | Terminator::Return { span, .. }
            | Terminator::Done { span }
            | Terminator::GotoState { span, .. }
            | Terminator::GotoRuntime { span, .. }
            | Terminator::Unreachable { span } => *span,
        }
    }
}

impl Block {
    /// Every operand its statements and terminator read.
    #[must_use]
    pub fn operands(&self) -> Vec<Operand> {
        let mut out: Vec<Operand> = self.stmts.iter().flat_map(Stmt::operands).collect();
        match &self.term {
            Terminator::Branch {
                cond: Cond::Test(op), ..
            } => out.push(*op),
            Terminator::Branch {
                cond: Cond::Compare { l, r, .. },
                ..
            } => out.extend([*l, *r]),
            Terminator::Return { value: Some(op), .. } | Terminator::Exit { site: op, .. } => out.push(*op),
            Terminator::GotoState { args, .. } => out.extend(args.iter().copied()),
            Terminator::Goto { .. }
            | Terminator::Return { value: None, .. }
            | Terminator::Done { .. }
            | Terminator::GotoRuntime { .. }
            | Terminator::Unreachable { .. } => {}
        }
        out
    }

    /// An empty block whose terminator isn't known yet.
    #[must_use]
    pub fn new(span: Span) -> Self {
        Block {
            stmts: Vec::new(),
            term: Terminator::Unreachable { span },
        }
    }
}

impl Mir {
    /// Writes a temporary's value straight into the temporary it is copied to: `t = rv; d = t`,
    /// where nothing else reads or writes `t`, becomes `d = rv`, which saves the store and the
    /// reload. Only into a temporary, so no other context, save or restart sees `d` part-written:
    /// a `var` or a parameter keeps its copy. `rv` mustn't read `d`, which lowering may write
    /// before it has read all of `rv`, and neither may be a slot an arm reads in place.
    pub fn coalesce_copies(&mut self, types: &Types) {
        let in_place: HashSet<(BodyId, SlotId)> = self
            .bodies
            .iter()
            .flat_map(|b| b.in_place.iter().map(|p| (p.body, p.slot)))
            .collect();
        for id in self.bodies.ids() {
            let body = &mut self.bodies[id];
            let mut reads: IndexVec<SlotId, u32> = body.slots.iter().map(|_| 0).collect();
            let mut writes: IndexVec<SlotId, u32> = body.slots.iter().map(|_| 0).collect();
            for block in body.blocks.iter() {
                for op in block.operands() {
                    if let Operand::Slot(s) | Operand::Part(Part { slot: s, .. }) = op {
                        reads[s] += 1;
                    }
                }
                for stmt in &block.stmts {
                    if let Stmt::Asm {
                        operand: AsmOperand::Slot(s),
                        ..
                    } = stmt
                    {
                        reads[*s] += 1;
                    }
                    if let Some(s) = stmt.written() {
                        writes[s] += 1;
                    }
                }
            }
            let counters: HashSet<SlotId> = body
                .loops
                .iter()
                .map(|l| match l.kind {
                    LoopKind::For { counter, .. } => counter,
                    LoopKind::While { left, .. } => left,
                })
                .collect();
            let temps: HashSet<SlotId> = body
                .slots
                .ids()
                .filter(|&s| {
                    matches!(body.slots[s].kind, SlotKind::Temp)
                        && body.in_place(s).is_none()
                        && !in_place.contains(&(id, s))
                        && !counters.contains(&s)
                })
                .collect();
            let slots = &body.slots;
            let ty = |p: Place| match p {
                Place::Slot(s) => types.get(slots[s].ty),
                Place::Part(p) => types.get(p.ty),
            };
            // Whether `stmt` reads or writes a word of `place`: a statement that only reads or
            // writes other parts of its slot goes on as it did.
            let words = |p: Place| match p {
                Place::Slot(s) => (0, types.words(slots[s].ty)),
                Place::Part(p) => (u32::from(p.word), u32::from(p.word) + types.words(p.ty)),
            };
            let overlaps = |stmt: &Stmt, place: Place| {
                let (lo, hi) = words(place);
                let slot = place.slot();
                let meets = |p: Place| {
                    let (l, h) = words(p);
                    p.slot() == slot && l < hi && lo < h
                };
                let written = match stmt {
                    Stmt::Assign { dst, .. } => meets(*dst),
                    _ => stmt.written() == Some(slot),
                };
                written
                    || matches!(stmt, Stmt::Asm { operand: AsmOperand::Slot(s), .. } if *s == slot)
                    || stmt.operands().iter().any(|op| match *op {
                        Operand::Slot(s) => meets(Place::Slot(s)),
                        Operand::Part(p) => meets(Place::Part(p)),
                        Operand::Const(_) => false,
                    })
            };
            for block in body.blocks.iter_mut() {
                let mut i = 0;
                while i < block.stmts.len() {
                    // The temporary the statement writes, the only write and read of it.
                    let t = match &block.stmts[i] {
                        Stmt::Assign { dst: Place::Slot(t), .. } | Stmt::Call { dst: Some(t), .. } => Some(*t),
                        _ => None,
                    }
                    .filter(|&t| reads[t] == 1 && writes[t] == 1 && temps.contains(&t));
                    // The copy of it later in the block into another temporary, which nothing
                    // between reads or writes.
                    let copy = t.and_then(|t| {
                        let j = (i + 1..block.stmts.len()).find(|&j| block.stmts[j].touches(t))?;
                        let Stmt::Assign {
                            dst,
                            rv: Rvalue::Use(Operand::Slot(read)),
                            ..
                        } = block.stmts[j]
                        else {
                            return None;
                        };
                        let d = dst.slot();
                        let fits = match &block.stmts[i] {
                            Stmt::Assign { rv, .. } => !rv.reads(d),
                            Stmt::Call { args, .. } => {
                                matches!(dst, Place::Slot(_))
                                    && !args
                                        .iter()
                                        .any(|a| matches!(a, Operand::Slot(s) | Operand::Part(Part { slot: s, .. }) if *s == d))
                            }
                            _ => false,
                        };
                        (read == t
                            && d != t
                            && temps.contains(&d)
                            && ty(dst) == ty(Place::Slot(t))
                            && fits
                            && !block.stmts[i + 1..j].iter().any(|stmt| overlaps(stmt, dst)))
                        .then_some((j, dst))
                    });
                    if let Some((j, d)) = copy {
                        block.stmts.remove(j);
                        match &mut block.stmts[i] {
                            Stmt::Assign { dst, .. } => *dst = d,
                            Stmt::Call { dst, .. } => *dst = Some(d.slot()),
                            _ => unreachable!("the write of a temporary"),
                        }
                    }
                    i += 1;
                }
            }
        }
    }

    /// The stable text form behind `--dump=mir`.
    #[must_use]
    pub fn dump(&self, interner: &Interner, types: &Types) -> String {
        let names = Names { interner, types };
        let mut out = String::new();
        for (id, g) in self.globals.iter_enumerated() {
            let init = match &g.init[..] {
                [(0, c)] => operand_text(&Operand::Const(*c), Some(names)),
                parts => parts
                    .iter()
                    .map(|(word, c)| format!("+{word} {}", operand_text(&Operand::Const(*c), Some(names))))
                    .collect::<Vec<_>>()
                    .join(", "),
            };
            let _ = writeln!(out, "{id}: var {}: {} = {init}", interner.get(g.name), types.display(g.ty));
        }
        for (id, body) in self.bodies.iter_enumerated() {
            let params: Vec<String> = body.params().map(|p| p.to_string()).collect();
            let ret = if body.ret == TyId::UNIT {
                String::new()
            } else {
                format!(" -> {}", types.display(body.ret))
            };
            let effect = if body.effect == Effect::Once { " once" } else { "" };
            let start = match self.jobs.iter().find(|j| j.start == id) {
                Some(job) => format!("  // start of job {}", interner.get(job.name)),
                None => String::new(),
            };
            let _ = writeln!(
                out,
                "{id}: {} {}({}){effect}{ret}{start}",
                body.kind.keyword(),
                interner.get(body.name),
                params.join(", ")
            );
            for (slot, decl) in body.slots.iter_enumerated() {
                let what = match decl.kind {
                    SlotKind::Param(name) => format!("param {}", interner.get(name)),
                    SlotKind::Local(name) => format!("local {}", interner.get(name)),
                    SlotKind::Var(name) => format!("var {}", interner.get(name)),
                    SlotKind::Temp => "temp".to_string(),
                };
                let what = match body.in_place(slot) {
                    Some(at) => format!("{what}, read in place: {} {}", at.body, at.slot),
                    None => what,
                };
                let _ = writeln!(out, "    {slot}: {}  // {what}", types.display(decl.ty));
            }
            for (block, b) in body.blocks.iter_enumerated() {
                let _ = writeln!(out, "  {block}:");
                for stmt in &b.stmts {
                    let _ = writeln!(out, "    {}", self.stmt_text(stmt, names));
                }
                let _ = writeln!(out, "    {}", term_text(&b.term, names));
            }
            for l in &body.loops {
                let shape = match l.kind {
                    LoopKind::For { counter, lo, hi } => format!("for {counter} in {lo}..{hi}"),
                    LoopKind::While { left, bound } => format!("while, {left} from {bound}"),
                };
                let _ = writeln!(out, "  loop {}: {shape}, {} back edges from {}", l.head, l.back_edges, l.back);
            }
        }
        out
    }

    fn stmt_text(&self, stmt: &Stmt, names: Names<'_>) -> String {
        let interner = names.interner;
        match stmt {
            Stmt::Assign { dst, rv, .. } => match rv {
                Rvalue::Use(op) => format!("{dst} = {}", operand_text(op, Some(names))),
                Rvalue::Neg(op) => format!("{dst} = neg {}", operand_text(op, Some(names))),
                Rvalue::Abs(op) => format!("{dst} = abs {}", operand_text(op, Some(names))),
                Rvalue::Trig(trig, op) => format!("{dst} = {} {}", trig.name(), operand_text(op, Some(names))),
                Rvalue::Length(op) => format!("{dst} = length {}", operand_text(op, Some(names))),
                Rvalue::Direction(op) => format!("{dst} = unit {}", operand_text(op, Some(names))),
                Rvalue::Now => format!("{dst} = $clock::now"),
                Rvalue::Global(g) => format!("{dst} = {}", interner.get(self.globals[*g].name)),
                Rvalue::Binary { op, mode, l, r } => {
                    let op = match op {
                        ArithOp::Add => "add",
                        ArithOp::Sub => "sub",
                    };
                    let mode = match mode {
                        ArithMode::Checked => "checked",
                        ArithMode::Saturate => "saturate",
                        ArithMode::Wrap => "wrap",
                    };
                    format!(
                        "{dst} = {op}.{mode} {}, {}",
                        operand_text(l, Some(names)),
                        operand_text(r, Some(names))
                    )
                }
                Rvalue::Mul { l, r } => format!(
                    "{dst} = mul {}, {}",
                    operand_text(l, Some(names)),
                    operand_text(r, Some(names))
                ),
                Rvalue::VecProduct { op, l, r } => format!(
                    "{dst} = {} {}, {}",
                    match op {
                        VecProduct::Mxv => "mxv",
                        VecProduct::Vxm => "vxm",
                        _ => op.name(),
                    },
                    operand_text(l, Some(names)),
                    operand_text(r, Some(names))
                ),
                Rvalue::VecArith { op, l, r } => format!(
                    "{dst} = {} {}, {}",
                    op.name(),
                    operand_text(l, Some(names)),
                    operand_text(r, Some(names))
                ),
                Rvalue::Div { l, r, guard } => {
                    let guard = guard_text(*guard);
                    format!(
                        "{dst} = div.{guard} {}, {}",
                        operand_text(l, Some(names)),
                        operand_text(r, Some(names))
                    )
                }
                Rvalue::Convert { value, guard: None } => format!("{dst} = convert {}", operand_text(value, Some(names))),
                Rvalue::Convert {
                    value,
                    guard: Some(guard),
                } => format!("{dst} = convert.{} {}", guard_text(*guard), operand_text(value, Some(names))),
            },
            Stmt::Call { dst, callee, args, .. } => {
                let args: Vec<String> = args.iter().map(|a| operand_text(a, Some(names))).collect();
                let call = format!(
                    "call {callee} {}({})",
                    interner.get(self.bodies[*callee].name),
                    args.join(", ")
                );
                match dst {
                    Some(dst) => format!("{dst} = {call}"),
                    None => call,
                }
            }
            Stmt::Asm { op, operand, effect, .. } => {
                let asm = match effect {
                    Effect::Once => "asm",
                    Effect::Repeatable => "asm(repeatable)",
                };
                match operand {
                    AsmOperand::None => format!("{asm} {op}"),
                    AsmOperand::Runtime(symbol) => format!("{asm} {op} {symbol}"),
                    AsmOperand::Slot(slot) => format!("{asm} {op} ({slot})"),
                }
            }
            Stmt::SetRaw { slot, value, .. } => format!("set_raw {slot}, {}", operand_text(value, Some(names))),
            Stmt::TestEnd { end, .. } => format!("test_end {end}"),
            Stmt::Fail { check, .. } => format!("fail {} ({:05o})", check.name(), check.code()),
            Stmt::Alarm { code, .. } => format!("alarm ({code})"),
            Stmt::Request { request, target, .. } => {
                format!("{}({})", request.written(), operand_text(target, Some(names)))
            }
            Stmt::Arm { task, at, .. } => format!(
                "$core::arm({}, at: {})",
                operand_text(task, Some(names)),
                operand_text(at, Some(names))
            ),
            Stmt::StoreGlobal { global, value, .. } => {
                format!(
                    "{} = {}",
                    interner.get(self.globals[*global].name),
                    operand_text(value, Some(names))
                )
            }
        }
    }

    /// Checks the invariants later passes rely on, and returns every one that's broken. A
    /// failure is a compiler bug. Checking goes on after a broken statement or terminator.
    pub fn verify(&self, types: &Types) -> Vec<VerifyError> {
        let mut errors = Vec::new();
        if !self.jobs.contains(self.main) {
            errors.push(VerifyError::new(
                Where::Mir(None),
                format!("MAIN, {}, isn't a job", self.main),
            ));
        }
        if !self.jobs.contains(self.dsky) || self.dsky == self.main {
            errors.push(VerifyError::new(
                Where::Mir(None),
                format!("DSKY, {}, isn't a job other than MAIN", self.dsky),
            ));
        }
        for job in self.jobs.iter() {
            let start = self.bodies.get(job.start);
            if !start.is_some_and(|b| b.kind == BodyKind::State && b.param_count == 0) {
                errors.push(VerifyError::new(
                    Where::Mir(None),
                    format!("job start {} isn't a state without parameters", job.start),
                ));
            }
            if !hir::Job::PRIORITIES.contains(&i32::from(job.priority)) {
                errors.push(VerifyError::new(
                    Where::Mir(None),
                    format!("job priority {} isn't 1 to 31", job.priority),
                ));
            }
        }
        for (id, g) in self.globals.iter_enumerated() {
            let mut next = 0;
            for &(word, c) in &g.init {
                // A constant is a number of one or two words, or a word of anything else.
                let size = match c.ty() {
                    Ty::Num(n) => n.words(),
                    _ => 1,
                };
                if word < next || !part_holds(types, g.ty, word, c.ty()) {
                    errors.push(VerifyError::new(
                        Where::Mir(None),
                        format!("{id}'s first value has {c:?} at +{word}, which isn't one of its parts there, after the last"),
                    ));
                }
                next = word + size;
            }
        }
        for task in self.tasks.iter() {
            let run = self.bodies.get(task.run);
            if !run.is_some_and(|b| b.kind == BodyKind::Run && b.param_count == 0 && b.ret == TyId::UNIT) {
                errors.push(VerifyError::new(
                    Where::Mir(None),
                    format!("task run {} isn't a run without parameters", task.run),
                ));
            }
            if task
                .every
                .is_some_and(|cs| !i32::try_from(cs).is_ok_and(|cs| hir::Task::EVERY.contains(&cs)))
            {
                errors.push(VerifyError::new(
                    Where::Mir(None),
                    "a task's period is out of range".to_string(),
                ));
            }
            if task.on_error == hir::OnError::Restart {
                errors.push(VerifyError::new(Where::Mir(None), "a task restarts".to_string()));
            }
        }
        let runs = self.tasks.iter().filter(|t| self.bodies.contains(t.run)).map(|t| t.run);
        let mut is_run: IndexVec<BodyId, bool> = self.bodies.iter().map(|_| false).collect();
        for run in runs {
            is_run[run] = true;
        }
        for (id, body) in self.bodies.iter_enumerated() {
            if (body.kind == BodyKind::Run) != is_run[id] {
                errors.push(VerifyError::new(
                    Where::Mir(Some(id)),
                    "a run that isn't one task's, or a task's run that isn't a run".to_string(),
                ));
            }
        }
        for (id, body) in self.bodies.iter_enumerated() {
            let fail = |what: String| VerifyError::new(Where::Mir(Some(id)), what);
            if let Some(f) = body.origin
                && self.body_of.get(f) != Some(&id)
            {
                errors.push(fail(format!("isn't the body of its function {f}")));
            }
            let is_param = |d: &SlotDecl| matches!(d.kind, SlotKind::Param(_));
            let params = body.slots.iter().take_while(|d| is_param(d)).count();
            if params != body.params().len() || body.slots.iter().skip(params).any(is_param) {
                errors.push(fail("the parameters aren't the first slots".to_string()));
            }
            if body.blocks.is_empty() {
                errors.push(fail("no entry block".to_string()));
            }
            if body.in_place.len() > params || (!body.in_place.is_empty() && body.kind != BodyKind::State) {
                errors.push(fail("reads in place what aren't a state's parameters".to_string()));
            }
            for (s, at) in body
                .params()
                .skip(params.saturating_sub(body.in_place.len()))
                .zip(&body.in_place)
            {
                let kept = self.bodies.get(at.body).and_then(|b| b.slots.get(at.slot).map(|d| (b, d)));
                match kept {
                    Some((owner, decl)) if at.body != id && owner.in_place(at.slot).is_none() => {
                        if erased(types.get(decl.ty)) != erased(types.get(body.slots[s].ty)) {
                            errors.push(fail(format!("{s} is read in place from a slot of another type")));
                        }
                    }
                    _ => errors.push(fail(format!(
                        "{s} is read in place from {}'s {}, which isn't kept there",
                        at.body, at.slot
                    ))),
                }
            }
            for l in &body.loops {
                if let Err(what) = body.check_loop(l) {
                    errors.push(fail(format!("the loop at {}: {what}", l.head)));
                }
            }
            let reachable = body.reachable();
            let v = BodyVerifier {
                mir: self,
                id,
                body,
                types,
            };
            for (block, b) in body.blocks.iter_enumerated() {
                let checks = b.stmts.iter().map(|s| v.stmt(s)).chain([v.term(&b.term)]);
                for what in checks.filter_map(Result::err) {
                    errors.push(fail(what).in_block(block));
                }
                if reachable[block] && matches!(b.term, Terminator::Unreachable { .. }) {
                    errors.push(fail("a reachable block ends in unreachable".to_string()).in_block(block));
                }
                // The test words are written just before the end, so that nothing can fail after.
                let ends = b.stmts.iter().position(|s| matches!(s, Stmt::TestEnd { .. }));
                if ends.is_some_and(|i| i + 1 != b.stmts.len() || !matches!(b.term, Terminator::Done { .. })) {
                    errors.push(fail("a test_end isn't right before a done".to_string()).in_block(block));
                }
            }
        }
        errors
    }
}

/// Whether a value of type `ty` (erased) starts `word` words into one of type `whole`: as
/// [`Types::has_part`], with units and ranges ignored, as a constant has none.
fn part_holds(types: &Types, whole: TyId, word: u32, ty: Ty) -> bool {
    if word == 0 && erased(types.get(whole)) == ty {
        return true;
    }
    match types.get(whole) {
        Ty::Record(r) => types
            .record_def(r)
            .fields
            .iter()
            .any(|f| (f.offset..f.offset + types.words(f.ty)).contains(&word) && part_holds(types, f.ty, word - f.offset, ty)),
        Ty::Option(payload) => match types.option_layout(payload) {
            OptionLayout::Tagged { tag } if word == tag => ty == Ty::Bool,
            _ => word < types.words(payload) && part_holds(types, payload, word, ty),
        },
        Ty::Vec(c) | Ty::Mat(c) => {
            let n = types.words(c);
            word < 3 * n && part_holds(types, c, word % n, ty)
        }
        _ => false,
    }
}

/// `ty` with no unit and no range. Units were checked by `typeck` and generate no code (semantics
/// 2.2), and a constant has none, so the MIR's types are compared without them. So are ranges:
/// `typeck` checked that a value converts to its place's range, and the MIR that puts one in a
/// narrower range (`clamp`, a ranged `as`) tests it first, which a type can't say.
fn erased(ty: Ty) -> Ty {
    match ty {
        Ty::Num(n) => Ty::Num(Num::plain(n.repr)),
        ty => ty,
    }
}

/// Checks one body's statements and terminators against its slots' types.
struct BodyVerifier<'a> {
    mir: &'a Mir,
    id: BodyId,
    body: &'a Body,
    types: &'a Types,
}

impl BodyVerifier<'_> {
    /// A module-level `var`'s type, without its unit.
    fn global(&self, g: hir::GlobalId) -> Result<Ty, String> {
        match self.mir.globals.get(g) {
            Some(global) => Ok(erased(self.types.get(global.ty))),
            None => Err(format!("no {g}")),
        }
    }

    /// A slot's type, without its unit: see [`erased`].
    fn slot(&self, s: SlotId) -> Result<Ty, String> {
        self.body
            .slots
            .get(s)
            .map(|d| erased(self.types.get(d.ty)))
            .ok_or_else(|| format!("unknown slot {s}"))
    }

    fn operand(&self, op: &Operand) -> Result<Ty, String> {
        match op {
            Operand::Slot(s) => self.slot(*s),
            Operand::Part(p) => self.part(*p),
            Operand::Const(Const::Enum(e, v)) if v.index() >= self.types.enum_def(*e).variants.len() => {
                Err(format!("{e} has no variant {v}"))
            }
            Operand::Const(Const::None(payload)) if !self.has_niche(*payload) => {
                Err(format!("an Option of {payload} has no None constant"))
            }
            Operand::Const(c) => Ok(c.ty()),
        }
    }

    /// The number type of an operand, or why it isn't one.
    fn num(&self, op: &Operand) -> Result<agc::arith::Ty, String> {
        self.operand(op)?
            .num()
            .ok_or_else(|| format!("{} isn't a number", operand_text(op, None)))
    }

    /// Whether an `Option` of `payload` keeps `None` in a word its payload doesn't use.
    fn has_niche(&self, payload: TyId) -> bool {
        matches!(self.types.option_layout(payload), OptionLayout::Niche { .. })
    }

    /// A part's type, without its unit, if it's a part of its slot.
    fn part(&self, p: Part) -> Result<Ty, String> {
        self.slot(p.slot)?;
        if !self.types.has_part(self.body.slots[p.slot].ty, u32::from(p.word), p.ty) {
            return Err(format!("{p} isn't a part of {}", p.slot));
        }
        Ok(erased(self.types.get(p.ty)))
    }

    fn written(&self, dst: Place) -> Result<Ty, String> {
        let s = dst.slot();
        let ty = self.operand(&dst.operand())?;
        if matches!(self.body.slots[s].kind, SlotKind::Param(_)) {
            return Err(format!("writes parameter {s}"));
        }
        Ok(ty)
    }

    fn stmt(&self, stmt: &Stmt) -> Result<(), String> {
        match stmt {
            Stmt::Assign { dst, rv, .. } => self.assign(*dst, rv),
            Stmt::Call { dst, callee, args, .. } => {
                let Some(callee_body) = self.mir.bodies.get(*callee) else {
                    return Err(format!("call to unknown {callee}"));
                };
                if args.len() != callee_body.params().len() {
                    return Err(format!("call to {callee} has the wrong number of arguments"));
                }
                if dst.is_some() != (callee_body.ret != TyId::UNIT) {
                    return Err(format!("call to {callee}: result slot doesn't match its return type"));
                }
                if let Some(dst) = dst
                    && self.written(Place::Slot(*dst))? != erased(self.types.get(callee_body.ret))
                {
                    return Err(format!("call to {callee}: result slot has the wrong type"));
                }
                for (arg, param) in args.iter().zip(callee_body.params()) {
                    if self.operand(arg)? != erased(self.types.get(callee_body.slots[param].ty)) {
                        return Err(format!("call to {callee}: an argument has the wrong type"));
                    }
                }
                Ok(())
            }
            Stmt::Asm { op, operand, .. } => {
                if let AsmOperand::Slot(s) = operand {
                    if op.writes_operand() {
                        self.written(Place::Slot(*s))?;
                    } else {
                        self.slot(*s)?;
                    }
                }
                Ok(())
            }
            Stmt::SetRaw { slot, value, .. } => {
                let words = Num::plain(self.num(value)?).words();
                if u32::from(*slot) + words > u32::from(crate::TEST_WORDS) {
                    return Err(format!("set_raw at {slot} goes past the test words"));
                }
                Ok(())
            }
            Stmt::TestEnd {
                end: TestEnd::Fail { code },
                ..
            } if !(1..=TestEnd::MAX_CODE).contains(code) => Err(format!("a test fails with code {code}")),
            Stmt::TestEnd { .. } | Stmt::Fail { .. } | Stmt::Alarm { .. } => Ok(()),
            Stmt::Request { request, target, .. } => {
                let fits = match self.operand(target)? {
                    Ty::Job => request.handle() == TyId::JOB,
                    Ty::Task => request.handle() == TyId::TASK,
                    Ty::Program => request.handle() == TyId::PROGRAM,
                    _ => false,
                };
                if !fits {
                    return Err("a request names the wrong kind of handle".to_string());
                }
                Ok(())
            }
            Stmt::Arm { task, at, .. } => {
                if self.operand(task)? != Ty::Task {
                    return Err("an arm names something that isn't a task".to_string());
                }
                if self.operand(at)?.num() != Some(Num::time().repr) {
                    return Err("an arm's time isn't a time".to_string());
                }
                Ok(())
            }
            Stmt::StoreGlobal { global, value, .. } => {
                if self.operand(value)? != self.global(*global)? {
                    return Err(format!("the store to {global} has the wrong type"));
                }
                Ok(())
            }
        }
    }

    fn assign(&self, dst: Place, rv: &Rvalue) -> Result<(), String> {
        let want = self.written(dst)?;
        let wrong = || Err(format!("assignment to {dst} has the wrong type"));
        match rv {
            Rvalue::Use(op) => {
                if self.operand(op)? != want {
                    return wrong();
                }
            }
            Rvalue::Now => {
                if want.num() != Some(Num::time().repr) {
                    return wrong();
                }
            }
            Rvalue::Global(g) => {
                if self.global(*g)? != want {
                    return wrong();
                }
            }
            Rvalue::Neg(op) | Rvalue::Abs(op) | Rvalue::Binary { l: op, .. } => {
                if Ty::Num(Num::plain(self.num(op)?)) != want {
                    return wrong();
                }
                if let Rvalue::Binary { r, .. } = rv
                    && self.operand(r)? != want
                {
                    return wrong();
                }
            }
            Rvalue::Mul { l, r } => {
                let (a, b) = (self.num(l)?, self.num(r)?);
                let scale = i32::from(a.scale.exponent()) + i32::from(b.scale.exponent());
                if want
                    .num()
                    .is_none_or(|t| t.precision != Precision::Double || i32::from(t.scale.exponent()) != scale)
                {
                    return Err(format!("the product into {dst} isn't a dp at B{scale}"));
                }
            }
            Rvalue::VecProduct { op, l, r } => {
                let lane = |op: &Operand| {
                    match self.operand(op)? {
                        Ty::Vec(lane) => self.types.get(lane).num().filter(|t| t.precision == Precision::Double),
                        _ => None,
                    }
                    .ok_or_else(|| format!("{} isn't a vec<dp>", operand_text(op, None)))
                };
                let a = if op.matrix() {
                    match self.operand(l)? {
                        Ty::Mat(row) => match self.types.get(row) {
                            Ty::Vec(lane) => self.types.get(lane).num(),
                            _ => None,
                        },
                        _ => None,
                    }
                    .ok_or_else(|| format!("{} isn't a mat", operand_text(l, None)))?
                } else {
                    lane(l)?
                };
                let b = lane(r)?;
                let scale = i32::from(a.scale.exponent()) + i32::from(b.scale.exponent());
                let result = match (op, want) {
                    (VecProduct::Dot, want) => want.num(),
                    (_, Ty::Vec(lane)) => self.types.get(lane).num(),
                    (_, _) => None,
                };
                if result.is_none_or(|t| t.precision != Precision::Double || i32::from(t.scale.exponent()) != scale) {
                    return Err(format!("the {} product into {dst} has the wrong type", op.name()));
                }
            }
            Rvalue::Trig(trig, x) => {
                let takes = agc::arith::Ty::sp(agc::arith::Scale::new(-1));
                if self.num(x)? != takes || want.num() != Some(agc::arith::Ty::sp(agc::arith::Scale::new(0))) {
                    return Err(format!("the {} into {dst} has the wrong type", trig.name()));
                }
            }
            Rvalue::Length(v) => {
                let lane = match self.operand(v)? {
                    Ty::Vec(lane) => self.types.get(lane).num().filter(|t| t.precision == Precision::Double),
                    _ => None,
                };
                if lane.is_none() || want.num() != lane {
                    return Err(format!("the length into {dst} has the wrong type"));
                }
            }
            Rvalue::Direction(v) => {
                let double = match self.operand(v)? {
                    Ty::Vec(lane) => self.types.get(lane).num().is_some_and(|t| t.precision == Precision::Double),
                    _ => false,
                };
                let unit = match want {
                    Ty::Vec(lane) => self.types.get(lane).num() == Some(agc::arith::Ty::dp(agc::arith::Scale::new(1))),
                    _ => false,
                };
                if !double || !unit {
                    return Err(format!("the unit vector into {dst} has the wrong type"));
                }
            }
            Rvalue::VecArith { op, l, r } => {
                let lane = |ty: Ty| match ty {
                    Ty::Vec(lane) => self
                        .types
                        .get(lane)
                        .number()
                        .filter(|n| n.repr.precision == Precision::Double),
                    _ => None,
                };
                let wrong = || Err(format!("the {} into {dst} has the wrong types", op.name()));
                let (Some(a), Some(to)) = (lane(self.operand(l)?), lane(want)) else {
                    return wrong();
                };
                match op {
                    VecArith::Add | VecArith::Sub => {
                        if self.operand(l)? != want || self.operand(r)? != want || to.range.is_some() {
                            return wrong();
                        }
                    }
                    VecArith::Scale => {
                        let b = self.num(r)?;
                        let scale = i32::from(a.repr.scale.exponent()) + i32::from(b.scale.exponent());
                        if b.precision != Precision::Double || i32::from(to.repr.scale.exponent()) != scale {
                            return wrong();
                        }
                    }
                }
            }
            Rvalue::Div { l, r, .. } => {
                self.num(l)?;
                let precision = self.num(r)?.precision;
                if want
                    .num()
                    .is_none_or(|t| precision == Precision::Double && t.precision != precision)
                {
                    return Err(format!("the quotient into {dst} isn't a number, or is an sp by a dp"));
                }
            }
            Rvalue::Convert { value, guard } => {
                let from = self.num(value)?;
                let Some(to) = want.num() else {
                    return Err(format!("a conversion into {dst}, which isn't a number"));
                };
                if guard.is_none() && !to.holds(from) {
                    return Err(format!("an unguarded conversion from {from} to {to}"));
                }
            }
        }
        Ok(())
    }

    fn term(&self, term: &Terminator) -> Result<(), String> {
        let body = self.body;
        match (term, body.kind) {
            (Terminator::Return { .. }, BodyKind::State) => return Err("a state returns".to_string()),
            (Terminator::Done { .. }, BodyKind::Sub | BodyKind::Run) => return Err("a sub is done".to_string()),
            (Terminator::GotoState { .. } | Terminator::GotoRuntime { .. }, BodyKind::Sub | BodyKind::Run) => {
                return Err("a sub has a goto".to_string());
            }
            _ => {}
        }
        for target in term.successors() {
            if !body.blocks.contains(target) {
                return Err(format!("goes to unknown {target}"));
            }
        }
        match term {
            Terminator::Return { value, .. } => {
                if value.is_some() != (body.ret != TyId::UNIT) {
                    return Err("return doesn't match the return type".to_string());
                }
                if let Some(v) = value
                    && self.operand(v)? != erased(self.types.get(body.ret))
                {
                    return Err("return value has the wrong type".to_string());
                }
            }
            Terminator::Branch { cond, .. } => match cond {
                Cond::Test(op) => {
                    if self.operand(op)? != Ty::Bool {
                        return Err("a branch tests something that isn't a bool".to_string());
                    }
                }
                Cond::Compare { op, l, r } => {
                    let (l, r) = (self.operand(l)?, self.operand(r)?);
                    if l != r {
                        return Err("a comparison's operands have different types".to_string());
                    }
                    let fits = match l {
                        Ty::Num(_) => true,
                        Ty::Bool | Ty::Enum(_) => !op.is_ordering(),
                        // Only against `None`, which is a word no payload has.
                        Ty::Option(payload) => !op.is_ordering() && self.has_niche(payload),
                        Ty::Unit
                        | Ty::Error
                        | Ty::Unknown
                        | Ty::Record(_)
                        | Ty::Vec(_)
                        | Ty::Mat(_)
                        | Ty::Job
                        | Ty::Task
                        | Ty::Program => false,
                    };
                    if !fits {
                        return Err(format!("`{}` can't compare its operands' type", op.symbol()));
                    }
                }
            },
            Terminator::GotoState { state, args, .. } => {
                let Some(target) = self.mir.bodies.get(*state) else {
                    return Err(format!("goto to unknown {state}"));
                };
                if target.kind != BodyKind::State {
                    return Err(format!("goto to {state}, which isn't a state"));
                }
                if args.len() != target.saved_params().len() {
                    return Err(format!("goto to {state} has the wrong number of arguments"));
                }
                for (i, (arg, p)) in args.iter().zip(target.saved_params()).enumerate() {
                    if self.operand(arg)? != erased(self.types.get(target.slots[p].ty)) {
                        return Err(format!("goto to {state}: an argument has the wrong type"));
                    }
                    // The save writes the parameters in turn, so none may read one it writes,
                    // here or where an arm reads it in place, but as itself.
                    let reads = arg.slot().map(|s| match body.in_place(s) {
                        Some(at) => (at.body, at.slot),
                        None => (self.id, s),
                    });
                    if let Some((owner, s)) = reads
                        && owner == *state
                        && s.index() < target.saved_params().len()
                        && s.index() != i
                    {
                        return Err(format!("goto to {state}: argument {i} reads another of its parameters"));
                    }
                }
            }
            Terminator::Exit { state, site, blocks, .. } => {
                if body.kind != BodyKind::State {
                    return Err("an exit outside a state".to_string());
                }
                if self.operand(site)? != Ty::INT {
                    return Err("an exit dispatches on something that isn't an int".to_string());
                }
                // Lowering dispatches to each block's save through a table, so each is only its
                // `goto`, into a different arm.
                let mut arms = HashSet::new();
                for &b in blocks {
                    let target = &body.blocks[b];
                    let Terminator::GotoState { state, .. } = target.term else {
                        return Err(format!("an exit goes to {b}, which doesn't end in a goto"));
                    };
                    if !target.stmts.is_empty() {
                        return Err(format!("an exit goes to {b}, which has statements"));
                    }
                    if self.mir.bodies[state].arm_of.is_none() || !arms.insert(state) {
                        return Err(format!("an exit goes to {b}, whose goto isn't into another arm"));
                    }
                }
                // Lowering numbers the sites and fills the exit's table from the same list: block
                // `i` must be site `i`'s.
                for (i, &b) in blocks.iter().enumerate() {
                    if let Terminator::GotoState { state: arm, .. } = body.blocks[b].term
                        && let Some(of) = self.mir.bodies[arm].arm_of
                        && (of.state != *state || of.site.index() != i)
                    {
                        return Err(format!("an exit's block {i}, {b}, goes into the arm of another site"));
                    }
                }
            }
            Terminator::Goto { .. }
            | Terminator::Done { .. }
            | Terminator::GotoRuntime { .. }
            | Terminator::Unreachable { .. } => {}
        }
        Ok(())
    }
}

fn guard_text(guard: Guard) -> &'static str {
    match guard {
        Guard::Checked => "checked",
        Guard::Saturate => "saturate",
    }
}

/// The names a dump writes enums' variants with.
#[derive(Clone, Copy)]
struct Names<'a> {
    interner: &'a Interner,
    types: &'a Types,
}

/// An operand as the dump writes it. Without `names`, a variant is written with ids.
fn operand_text(op: &Operand, names: Option<Names<'_>>) -> String {
    match op {
        Operand::Slot(s) => s.to_string(),
        Operand::Part(p) => p.to_string(),
        Operand::Const(Const::Bool(b)) => b.to_string(),
        Operand::Const(Const::Num(n)) => num_text(*n),
        Operand::Const(Const::None(_)) => "None".to_string(),
        Operand::Const(Const::Enum(e, v)) => match names {
            Some(n) => {
                let def = n.types.enum_def(*e);
                format!("{}::{}", def.text, n.interner.get(def.variants[*v]))
            }
            None => format!("{e}::{v}"),
        },
        Operand::Const(Const::Job(job)) => job.to_string(),
        Operand::Const(Const::Task(task)) => task.to_string(),
        Operand::Const(Const::Program(program)) => program.to_string(),
        Operand::Const(Const::Site(state, site)) => format!("{state} {site}"),
    }
}

fn cond_text(cond: &Cond, names: Names<'_>) -> String {
    match cond {
        Cond::Test(op) => operand_text(op, Some(names)),
        Cond::Compare { op, l, r } => format!(
            "{} {} {}",
            operand_text(l, Some(names)),
            op.symbol(),
            operand_text(r, Some(names))
        ),
    }
}

fn term_text(term: &Terminator, names: Names<'_>) -> String {
    match term {
        Terminator::Goto { target, .. } => format!("goto {target}"),
        Terminator::Branch { cond, then, else_, .. } => {
            format!("if {} goto {then} else {else_}", cond_text(cond, names))
        }
        Terminator::Return { value: None, .. } => "return".to_string(),
        Terminator::Return { value: Some(op), .. } => format!("return {}", operand_text(op, Some(names))),
        Terminator::Done { .. } => "done".to_string(),
        Terminator::GotoState { state, args, .. } => {
            let args: Vec<String> = args.iter().map(|a| operand_text(a, Some(names))).collect();
            format!("goto state {state}({})", args.join(", "))
        }
        Terminator::GotoRuntime { state, alarm, .. } => format!("goto {}(alarm: {alarm})", state.name()),
        Terminator::Exit { site, blocks, .. } => {
            let blocks: Vec<String> = blocks.iter().map(ToString::to_string).collect();
            format!("exit on {} [{}]", operand_text(site, Some(names)), blocks.join(", "))
        }
        Terminator::Unreachable { .. } => "unreachable".to_string(),
    }
}
