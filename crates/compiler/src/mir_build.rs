//! HIR → MIR: flattens expressions into slots and statements, in evaluation order, and control
//! flow into blocks. It also reports the paths that run off the end of a body without a
//! `return` value or a `done` (E0207, E0503).

use std::{
    collections::{HashMap, HashSet},
    mem,
};

use agc::arith::{Fixed, Precision};
use syntax::{
    Code, Diagnostic, Diagnostics, Span,
    index::{Idx, IndexVec},
};

use crate::{
    alarm::Check,
    exits::Returns,
    guard,
    hir::{
        self, ArithMode, ArithOp, CmpOp, Conversion, ExprKind, FnId, FnKind, Guard, Hir, LocalId, LocalKind, LogicOp, Owner,
        PatternKind, StmtKind, UnOp,
    },
    mir::{
        self, ArmOf, Block, BlockId, Body, BodyId, BodyKind, Cond, Const, InPlace, LoopBound, LoopKind, Mir, Operand, Part,
        Place, RequiresCheck, Rvalue, SlotDecl, SlotId, SlotKind, Stmt, Terminator, VecArith, WaitFor,
    },
    symbol::Interner,
    types::{Component, FieldIdx, OptionLayout, Ty, TyId, Types, VariantIdx},
};

#[must_use]
pub fn build(hir: &Hir, returns: &Returns, types: &Types, interner: &mut Interner, diagnostics: &mut Diagnostics) -> Mir {
    // One body per function, in the same order.
    let body_of: IndexVec<FnId, BodyId> = hir.fns.ids().map(|f| BodyId::new(f.index())).collect();
    let mut requires_checks = Vec::new();
    let (bodies, built): (Vec<Body>, Vec<Built>) = hir
        .fns
        .ids()
        .map(|id| build_body(hir, returns, types, &body_of, id, interner, diagnostics, &mut requires_checks))
        .unzip();
    let mut bodies: IndexVec<BodyId, Body> = bodies.into_iter().collect();
    // Each arm reads its captures, and a pending return it hands on, where its caller keeps
    // them, or where the caller reads them from in place: an arm comes after its caller.
    for id in hir.fns.ids() {
        let in_place: Vec<InPlace> = built[id.index()]
            .in_place
            .iter()
            .map(|&(caller, what)| {
                debug_assert!(caller < id, "an arm comes after its caller");
                let slot = match what {
                    Root::Local(l) => built[caller.index()].locals[l.index()].expect("a captured local is declared"),
                    Root::Site => built[caller.index()]
                        .site
                        .expect("a return is handed on from where it's pending"),
                };
                bodies[body_of[caller]].in_place(slot).unwrap_or(InPlace {
                    body: body_of[caller],
                    slot,
                })
            })
            .collect();
        bodies[body_of[id]].in_place = in_place;
    }
    let jobs = hir
        .jobs
        .iter()
        .map(|job| mir::Job {
            name: job.name,
            priority: job.priority(),
            on_error: job.on_error(),
            start: body_of[job.start],
        })
        .collect();
    let tasks = hir
        .tasks
        .iter()
        .map(|task| mir::Task {
            name: task.name,
            every: task.every(),
            on_error: task.on_error(),
            timer: task.timer(),
            run: body_of[task.run],
        })
        .collect();
    let programs = hir
        .programs
        .iter()
        .map(|program| mir::Program {
            name: program.name,
            number: program.number(),
            abort: program.abort,
            jobs: program.jobs.clone(),
            tasks: program.tasks.clone(),
            span: program.span,
        })
        .collect();
    let globals = hir
        .globals
        .iter()
        .map(|g| mir::Global {
            name: g.name,
            ty: g.ty,
            init: {
                let mut parts = Vec::new();
                if let Some(value) = &g.value {
                    init_parts(value, 0, types, &mut parts);
                }
                parts
            },
            pad: g.value.is_none(),
            stdlib: g.module != hir::ModuleId::ENTRY,
            span: g.span,
        })
        .collect();
    Mir {
        bodies,
        body_of,
        jobs,
        main: hir.main,
        dsky: hir.dsky,
        tasks,
        programs,
        idle: hir.idle,
        requires_checks,
        globals,
        downlist: hir.downlist.clone(),
    }
}

/// The constants a module-level `var`'s folded first value `e` stores, at `word` on, in `parts`.
fn init_parts(e: &hir::Expr, word: u32, types: &Types, parts: &mut Vec<(u32, Const)>) {
    match &e.kind {
        ExprKind::Num(n) => parts.push((word, Const::Num(*n))),
        ExprKind::Bool(b) => parts.push((word, Const::Bool(*b))),
        ExprKind::Variant { of, variant } => parts.push((word, Const::Enum(*of, *variant))),
        ExprKind::Vector(components) => {
            let Some(lane) = types.components(e.ty) else {
                unreachable!("a `vec` literal is a `vec` or a `mat`");
            };
            let lane = types.words(lane);
            for (c, i) in components.iter().zip(0..) {
                init_parts(c, word + i * lane, types, parts);
            }
        }
        ExprKind::Record { of, fields } => {
            let def = types.record_def(*of);
            let mut fields: Vec<_> = fields.iter().map(|f| (def.fields[f.field].offset, &f.value)).collect();
            fields.sort_by_key(|&(offset, _)| offset);
            for (offset, value) in fields {
                init_parts(value, word + offset, types, parts);
            }
        }
        ExprKind::None | ExprKind::Some(_) => {
            let Ty::Option(payload) = types.get(e.ty) else {
                unreachable!("`None` and `Some` are `Option`s");
            };
            match (types.option_layout(payload), &e.kind) {
                (OptionLayout::Niche { .. }, ExprKind::None) => parts.push((word, Const::None(payload))),
                (OptionLayout::Niche { .. }, ExprKind::Some(v)) => init_parts(v, word, types, parts),
                (OptionLayout::Tagged { tag }, ExprKind::None) => parts.push((word + tag, Const::Bool(false))),
                (OptionLayout::Tagged { tag }, ExprKind::Some(v)) => {
                    init_parts(v, word, types, parts);
                    parts.push((word + tag, Const::Bool(true)));
                }
                _ => unreachable!("the outer match takes only `None` and `Some`"),
            }
        }
        _ => unreachable!("HIR checked that a global's value is folded"),
    }
}

/// What a body's build leaves for the arms after it: each HIR local's slot, the pending return's
/// site word, and what its own parameters read in place, by caller.
struct Built {
    locals: Vec<Option<SlotId>>,
    site: Option<SlotId>,
    in_place: Vec<(FnId, Root)>,
}

/// What a caller keeps that an arm reads: one of its locals, or its pending return's site word.
#[derive(Clone, Copy, PartialEq, Eq)]
enum Root {
    Local(LocalId),
    Site,
}

struct Builder<'a> {
    hir: &'a Hir,
    returns: &'a Returns,
    types: &'a Types,
    body_of: &'a IndexVec<FnId, BodyId>,
    /// The function being built, and its id.
    f: &'a hir::Function,
    id: FnId,
    /// How many of the slots are parameters: the HIR's, then an arm's captured values, then the
    /// pending return's.
    param_count: usize,
    /// The pending return's site word, in a state with exits or an arm that hands its home's on.
    ret: Option<SlotId>,
    /// An arm's parameters that it reads in place, after the HIR's, by caller.
    in_place: Vec<(FnId, Root)>,
    /// Where each parameter read in place is first kept: a named state's local or site word.
    roots: HashMap<SlotId, (FnId, Root)>,
    slots: IndexVec<SlotId, SlotDecl>,
    /// The slot of each HIR local, once its `let` has been reached.
    locals: Vec<Option<SlotId>>,
    blocks: IndexVec<BlockId, Block>,
    current: BlockId,
    /// The `requires` clauses an enclosing `if` proves, by `goto` and index, which check nothing.
    guarded: HashSet<(Span, usize)>,
    /// Each `goto` that checks a `requires`.
    checks: Vec<RequiresCheck>,
    /// Where each `goto … else` block ends, which must be unreachable (E0812).
    else_ends: Vec<(BlockId, Span)>,
    /// The `goto … else`s whose `if` proves the check, so that their `else` never runs (W0007).
    guarded_else: Vec<(FnId, Span)>,
    /// Each loop built, as `Body.loops`.
    loops: Vec<LoopBound>,
    /// Each `goto wait(for: d)` built, as `Body.waits`.
    waits: Vec<WaitFor>,
}

#[expect(clippy::too_many_arguments, reason = "what one body is built from")]
fn build_body(
    hir: &Hir,
    returns: &Returns,
    types: &Types,
    body_of: &IndexVec<FnId, BodyId>,
    id: FnId,
    interner: &mut Interner,
    diagnostics: &mut Diagnostics,
    requires_checks: &mut Vec<RequiresCheck>,
) -> (Body, Built) {
    let f = &hir.fns[id];
    let mut b = Builder {
        hir,
        returns,
        types,
        body_of,
        f,
        id,
        param_count: 0,
        ret: None,
        in_place: Vec::new(),
        roots: HashMap::new(),
        slots: IndexVec::new(),
        locals: vec![None; f.locals.len()],
        blocks: IndexVec::new(),
        current: BlockId::new(0),
        guarded: guard::guarded(hir, id),
        checks: Vec::new(),
        else_ends: Vec::new(),
        guarded_else: Vec::new(),
        loops: Vec::new(),
        waits: Vec::new(),
    };
    b.current = b.blocks.push(Block::new(f.body.end));

    b.params(interner);

    b.block(&f.body);
    // Falling off the end of a sub that returns nothing returns. Anywhere else, it's an error
    // if a path gets there; the block is left `Unreachable` for the check below.
    let end = f.body.end;
    if f.kind == FnKind::Sub && f.ret == TyId::UNIT {
        b.terminate(Terminator::Return { value: None, span: end });
    }
    let fall_off = b.current;
    let (checks, else_ends, guarded_else, loops, waits) = (b.checks, b.else_ends, b.guarded_else, b.loops, b.waits);
    let built = Built {
        locals: b.locals,
        site: b.ret,
        in_place: b.in_place,
    };

    let is_run = matches!(f.owner, Some(Owner::Task(task)) if hir.tasks[task].run == id);
    let body = Body {
        kind: if is_run { BodyKind::Run } else { f.kind.into() },
        origin: Some(id),
        name: interner.intern(&hir.qualified_name(id, interner)),
        owner: f.owner,
        arm_of: f.arm.as_ref().map(|arm| ArmOf {
            caller: arm.caller,
            state: body_of[arm.target],
            site: arm.site,
        }),
        effect: f.effect,
        ret: f.ret,
        param_count: u32::try_from(b.param_count).expect("a few parameters"),
        // Filled in once the callers are built.
        in_place: Vec::new(),
        slots: b.slots,
        blocks: b.blocks,
        loops,
        waits,
        span: f.span,
    };
    let reachable = body.reachable();
    for (end, span) in else_ends {
        if matches!(body.blocks[end].term, Terminator::Unreachable { .. }) && reachable[end] {
            diagnostics.emit(
                Diagnostic::error(
                    Code::GotoElseFallsThrough,
                    "this `else` can reach its end without leaving the state",
                    span,
                    "a path gets here",
                )
                .with_note("the `else` runs instead of the `goto`, so nothing may follow it")
                .with_help(
                    "end every path with a `goto`, perhaps `goto abort(alarm: code)`, or `done;`: `alarm(…)` records an alarm and goes on",
                ),
            );
        }
    }
    for (state, span) in guarded_else {
        let name = hir.qualified_name(state, interner);
        diagnostics.warn(else_never_runs(&name, span, "the `if` around it tests it already"));
    }
    if matches!(body.blocks[fall_off].term, Terminator::Unreachable { .. }) && reachable[fall_off] {
        diagnostics.emit(falls_off(f, interner, end));
    }
    requires_checks.extend(checks);
    (body, built)
}

/// W0007: a `goto … else` whose check can't fail, for the reason `why`.
pub fn else_never_runs(name: &str, span: Span, why: &str) -> Diagnostic {
    Diagnostic::warning(
        Code::ElseNeverRuns,
        format!("the `requires` of `{name}` always holds here, so this `else` never runs"),
        span,
        why,
    )
    .with_help("leave out the `else`")
}

/// A path reaches the end of a sub that returns a value, or of a state.
fn falls_off(f: &hir::Function, interner: &Interner, end: Span) -> Diagnostic {
    let name = interner.get(f.name);
    match f.kind {
        FnKind::Sub => Diagnostic::error(
            Code::MissingReturn,
            format!("`{name}` can reach its end without returning a value"),
            end,
            "a path gets here",
        )
        .with_secondary(f.span, "declared to return a value")
        .with_help("end every path with `return <value>;`"),
        FnKind::State if f.arm.is_some() => Diagnostic::error(
            Code::ArmFallsOff,
            format!("arm `{name}` can reach its end without leaving"),
            end,
            "a path gets here",
        )
        .with_note("an arm is a state of its own, so there's nothing after it to go on to")
        .with_help("end every path with a `goto`, `done;`, `goto abort(…)` or `goto restart(…)`"),
        FnKind::State => Diagnostic::error(
            Code::MissingDone,
            format!("state `{name}` can reach its end without being `done`"),
            end,
            "a path gets here",
        )
        .with_help("end every path with `done;`"),
    }
}

impl Builder<'_> {
    fn push(&mut self, stmt: Stmt) {
        self.blocks[self.current].stmts.push(stmt);
    }

    fn new_block(&mut self, span: Span) -> BlockId {
        self.blocks.push(Block::new(span))
    }

    /// Ends the current block with `term`.
    fn terminate(&mut self, term: Terminator) {
        self.blocks[self.current].term = term;
    }

    fn goto(&mut self, target: BlockId, span: Span) {
        self.terminate(Terminator::Goto { target, span });
    }

    /// Ends the current block with `term`, after which nothing is reachable. Whatever follows
    /// is dead, but still compiled and checked, in a new block.
    fn end_path(&mut self, term: Terminator) {
        let span = term.span();
        self.terminate(term);
        self.current = self.new_block(span);
    }

    fn temp(&mut self, ty: TyId, span: Span) -> SlotId {
        self.slots.push(SlotDecl {
            ty,
            kind: SlotKind::Temp,
            span,
        })
    }

    fn local(&self, l: LocalId) -> SlotId {
        self.locals[l.index()].expect("a local is used after its `let`")
    }

    /// Gives each parameter its slot, in order: the HIR's, then an arm's captured values, then
    /// the pending return's site word, if there is one (`exits`). An arm reads its captures and
    /// a return it hands on in place, where its caller keeps them.
    fn params(&mut self, interner: &mut Interner) {
        for p in self.f.params() {
            self.param(p);
        }
        if let Some(arm) = &self.f.arm {
            for &(local, of) in &arm.captures {
                let slot = self.param(local);
                self.in_place.push((arm.caller, Root::Local(of)));
                self.roots.insert(slot, root(self.hir, arm.caller, Root::Local(of)));
            }
        }
        let keeps = self.f.arm.as_ref().is_some_and(|arm| arm.keeps_return);
        if keeps || (self.f.arm.is_none() && !self.f.exits.is_empty()) {
            let site = self.slots.push(SlotDecl {
                ty: TyId::INT,
                kind: SlotKind::Param(interner.intern("$site")),
                span: self.f.span,
            });
            if let Some(arm) = self.f.arm.as_ref().filter(|_| keeps) {
                self.in_place.push((arm.caller, Root::Site));
                self.roots.insert(site, root(self.hir, arm.caller, Root::Site));
            }
            self.ret = Some(site);
        }
        self.param_count = self.slots.len();
    }

    /// Gives HIR local `p` a parameter's slot.
    fn param(&mut self, p: LocalId) -> SlotId {
        let local = &self.f.locals[p];
        let slot = self.slots.push(SlotDecl {
            ty: local.ty,
            kind: SlotKind::Param(local.name),
            span: local.span,
        });
        self.locals[p.index()] = Some(slot);
        slot
    }

    /// The pending return's site word, as an argument.
    fn ret_args(&self) -> Vec<Operand> {
        let site = self.ret.expect("a pending return is handed on only where there is one");
        vec![Operand::Slot(site)]
    }

    /// Which of `target`'s saved parameters `arg` reads, if any: one of this state's own, in a
    /// `goto` to itself, or one an arm reads in place.
    fn reads_param_of(&self, target: FnId, arg: Operand) -> Option<usize> {
        let s = arg.slot()?;
        if target == self.id && s.index() < self.param_count {
            return Some(s.index());
        }
        let &(owner, what) = self.roots.get(&s)?;
        let params = self.hir.fns[target].params().len();
        match what {
            _ if owner != target => None,
            Root::Local(l) => (l.index() < params).then_some(l.index()),
            Root::Site => Some(params),
        }
    }

    /// What a `goto … then` saves besides the arguments: the site's number. Its arms read the
    /// rest in place.
    fn site_args(&self, target: FnId, at: hir::SiteIdx) -> Vec<Operand> {
        vec![Operand::Const(Const::Site(self.body_of[target], at))]
    }

    /// `exit k(values)`: a `goto` into the arm for `k` of the site the pending return names.
    fn exit(&mut self, exit: hir::ExitIdx, args: &[hir::Arg], span: Span) {
        let home = self.f.home(self.id);
        let mut values: Vec<Option<Operand>> = vec![None; self.hir.fns[home].exits[exit].values.len()];
        for arg in args {
            values[arg.param.index()] = Some(self.value(&arg.value));
        }
        let values: Vec<Operand> = values
            .into_iter()
            .map(|v| v.expect("HIR checked every value is given"))
            .collect();
        let site_word = self.ret.expect("a state with exits has a pending return");
        let sites = self.returns.sites(home);
        if sites.is_empty() {
            // No `goto … then` enters the state, so nothing gets here.
            self.end_path(Terminator::Done { span });
            return;
        }
        let from = self.current;
        let blocks: Vec<BlockId> = sites
            .iter()
            .map(|site| {
                self.current = self.new_block(span);
                self.exit_to(site.arms[exit], &values, span);
                self.current
            })
            .collect();
        self.current = from;
        self.terminate(Terminator::Exit {
            state: self.body_of[home],
            site: Operand::Slot(site_word),
            blocks,
            span,
        });
        self.current = self.new_block(span);
    }

    /// Ends the block with the `goto` into `arm` that an `exit` with `values` takes. The arm
    /// reads the rest in place.
    fn exit_to(&mut self, arm: FnId, values: &[Operand], span: Span) {
        self.terminate(Terminator::GotoState {
            state: self.body_of[arm],
            args: values.to_vec(),
            span,
        });
    }

    /// Gives `l` its slot.
    fn declare(&mut self, l: LocalId) -> SlotId {
        let decl = &self.f.locals[l];
        let slot = self.slots.push(SlotDecl {
            ty: decl.ty,
            kind: match decl.kind {
                LocalKind::Var => SlotKind::Var(decl.name),
                LocalKind::Let | LocalKind::For | LocalKind::Param | LocalKind::Bound | LocalKind::Captured => {
                    SlotKind::Local(decl.name)
                }
            },
            span: decl.span,
        });
        self.locals[l.index()] = Some(slot);
        slot
    }

    fn block(&mut self, block: &hir::Block) {
        for stmt in &block.stmts {
            self.stmt(stmt);
        }
    }

    fn stmt(&mut self, stmt: &hir::Stmt) {
        let span = stmt.span;
        match &stmt.kind {
            StmtKind::Let { local, init } => {
                // The initialiser is evaluated before the local exists: `let x = x` can't
                // resolve, so it never reads its own slot.
                let slot = self.declare(*local);
                self.assign(Place::Slot(slot), init);
            }
            StmtKind::Assign { target, value } => {
                if let ExprKind::Global(global) = target.kind {
                    let value = self.value(value);
                    self.push(Stmt::StoreGlobal { global, value, span });
                } else {
                    let place = self.place(target);
                    self.assign(place, value);
                }
            }
            StmtKind::Expr(e) => {
                self.expr(e);
            }
            StmtKind::Match { scrutinee, arms } => {
                let s = self.scrutinee(scrutinee);
                self.arms(s, arms, span, Self::block);
            }
            StmtKind::If { cond, then, else_ } => {
                let then_bb = self.new_block(then.end);
                let join = self.new_block(span);
                let else_bb = match else_ {
                    Some(e) => self.new_block(e.end),
                    None => join,
                };
                self.cond(cond, then_bb, else_bb);
                self.current = then_bb;
                self.block(then);
                self.goto(join, then.end);
                if let Some(e) = else_ {
                    self.current = else_bb;
                    self.block(e);
                    self.goto(join, e.end);
                }
                self.current = join;
            }
            StmtKind::For { local, lo, hi, body } => {
                // i = lo; loop: body; if i == hi exit, else i += 1 and loop again. Both ends
                // are included and lo <= hi, so the body runs at least once and `i + 1` is
                // never past `hi`.
                let i = self.declare(*local);
                self.push(Stmt::Assign {
                    dst: Place::Slot(i),
                    rv: Rvalue::Use(int(*lo)),
                    span,
                });
                let body_bb = self.new_block(body.end);
                let latch = self.new_block(body.end);
                let step = self.new_block(body.end);
                let exit = self.new_block(span);
                self.goto(body_bb, span);
                self.current = body_bb;
                self.block(body);
                self.goto(latch, body.end);
                self.current = latch;
                self.terminate(Terminator::Branch {
                    cond: Cond::Compare {
                        op: CmpOp::Eq,
                        l: Operand::Slot(i),
                        r: int(*hi),
                    },
                    then: exit,
                    else_: step,
                    span: body.end,
                });
                self.current = step;
                self.push(Stmt::Assign {
                    dst: Place::Slot(i),
                    rv: Rvalue::Binary {
                        op: ArithOp::Add,
                        mode: ArithMode::Wrap,
                        l: Operand::Slot(i),
                        r: int(1),
                    },
                    span: body.end,
                });
                let back = self.current;
                self.loops.push(LoopBound {
                    kind: LoopKind::For {
                        counter: i,
                        lo: *lo,
                        hi: *hi,
                    },
                    head: body_bb,
                    back,
                    back_edges: u32::from(hi.abs_diff(*lo)),
                    span,
                });
                self.goto(body_bb, body.end);
                self.current = exit;
            }
            StmtKind::While {
                cond,
                bound,
                body,
                else_,
            } => {
                // left = bound; header: if !cond exit; if left == 0 ran out; left -= 1; body;
                // back to header. The body runs at most `bound` times.
                let left = self.temp(TyId::INT, span);
                let bound = i16::try_from(*bound).expect("a bound fits in a word");
                self.push(Stmt::Assign {
                    dst: Place::Slot(left),
                    rv: Rvalue::Use(int(bound)),
                    span,
                });
                let header = self.new_block(span);
                let check = self.new_block(span);
                let step = self.new_block(body.end);
                let ran_out = self.new_block(span);
                let exit = self.new_block(span);
                self.goto(header, span);
                self.current = header;
                self.cond(cond, check, exit);
                self.current = check;
                self.terminate(Terminator::Branch {
                    cond: Cond::Compare {
                        op: CmpOp::Eq,
                        l: Operand::Slot(left),
                        r: int(0),
                    },
                    then: ran_out,
                    else_: step,
                    span,
                });
                self.current = step;
                self.push(Stmt::Assign {
                    dst: Place::Slot(left),
                    rv: Rvalue::Binary {
                        op: ArithOp::Sub,
                        mode: ArithMode::Wrap,
                        l: Operand::Slot(left),
                        r: int(1),
                    },
                    span,
                });
                self.block(body);
                self.goto(header, body.end);
                self.loops.push(LoopBound {
                    kind: LoopKind::While { left, bound },
                    head: header,
                    back: self.current,
                    back_edges: u32::from(bound.unsigned_abs()),
                    span,
                });
                // Running out without an `else` is a failed check. Under `OnError::Continue`
                // the loop is left, as with an `else`.
                self.current = ran_out;
                match else_ {
                    Some(e) => {
                        self.block(e);
                        self.goto(exit, e.end);
                    }
                    None => {
                        self.push(Stmt::Fail {
                            check: Check::LoopBound,
                            span,
                        });
                        self.goto(exit, span);
                    }
                }
                self.current = exit;
            }
            StmtKind::Return(value) => {
                let value = value.as_ref().map(|v| self.value(v));
                self.end_path(Terminator::Return { value, span });
            }
            StmtKind::Done => self.end_path(Terminator::Done { span }),
            StmtKind::Exit { exit, args } => self.exit(*exit, args, span),
            &StmtKind::GotoRuntime { state, alarm } => self.end_path(Terminator::GotoRuntime { state, alarm, span }),
            &StmtKind::GotoTest(end) => {
                self.push(Stmt::TestEnd { end, span });
                self.end_path(Terminator::Done { span });
            }
            StmtKind::Goto {
                state,
                args,
                else_,
                then,
            } => {
                let (mut args, gap) = match (self.hir.fns[*state].wait, args.as_slice()) {
                    (Some(hir::Wait::For), [arg]) => {
                        let (due, gap) = self.due(&arg.value);
                        (vec![due], Some(gap))
                    }
                    _ => (self.args(*state, args), None),
                };
                // The save writes the parameters in turn, so it mustn't read one it may have
                // written already: an argument that reads another of the target's parameters,
                // its own in a `goto` to itself or one an arm reads in place, is copied first.
                // Saving a parameter as itself copies nothing.
                for (i, arg) in args.iter_mut().enumerate() {
                    if self.reads_param_of(*state, *arg).is_some_and(|j| j != i) {
                        let ty = self.operand_ty(*arg);
                        let temp = self.temp(ty, span);
                        self.push(Stmt::Assign {
                            dst: Place::Slot(temp),
                            rv: Rvalue::Use(*arg),
                            span,
                        });
                        *arg = Operand::Slot(temp);
                    }
                }
                // A pending return goes along as itself, so it needs no copy even into the state
                // it's the return of.
                match then {
                    hir::Then::None => {}
                    hir::Then::Pass => args.extend(self.ret_args()),
                    hir::Then::Arms { site, .. } => {
                        args.extend(self.site_args(*state, *site));
                    }
                }
                let target = *state;
                let state = self.body_of[target];
                let target_fn = &self.hir.fns[target];
                let checked: Vec<(usize, &hir::Expr)> = target_fn
                    .requires
                    .iter()
                    .enumerate()
                    .filter(|&(i, _)| !self.guarded.contains(&(span, i)))
                    .collect();
                if let Some(gap) = gap {
                    // A wait has no `requires`, so its save ends this block.
                    debug_assert!(target_fn.requires.is_empty());
                    self.waits.push(WaitFor {
                        block: self.current,
                        gap,
                    });
                }
                if checked.is_empty() {
                    if else_.is_some() && !target_fn.requires.is_empty() {
                        self.guarded_else.push((target, span));
                    }
                    self.end_path(Terminator::GotoState { state, args, span });
                    return;
                }
                // The check runs on the arguments, before the save: each clause as if in the
                // state, with each parameter the slot of its argument, and each failing to a
                // block of its own, so that range analysis says which ones can fail.
                let mut locals = vec![None; target_fn.locals.len()];
                for (p, &arg) in target_fn.params().zip(&args) {
                    let slot = match arg {
                        Operand::Slot(s) => s,
                        _ => {
                            let temp = self.temp(target_fn.locals[p].ty, span);
                            self.push(Stmt::Assign {
                                dst: Place::Slot(temp),
                                rv: Rvalue::Use(arg),
                                span,
                            });
                            temp
                        }
                    };
                    locals[p.index()] = Some(slot);
                }
                let outer = (mem::replace(&mut self.f, target_fn), mem::replace(&mut self.locals, locals));
                let mut fails = Vec::new();
                for (i, requires) in checked {
                    let next = self.new_block(span);
                    let fail = self.new_block(requires.span);
                    self.cond(requires, next, fail);
                    fails.push((i, fail));
                    self.current = next;
                }
                (self.f, self.locals) = outer;
                let pass = self.current;
                self.checks.push(RequiresCheck {
                    body: self.body_of[self.id],
                    pass,
                    fails: fails.clone(),
                    span,
                    state: target,
                    has_else: else_.is_some(),
                });
                match else_ {
                    Some(else_) => {
                        let start = self.new_block(else_.end);
                        for &(_, fail) in &fails {
                            self.current = fail;
                            self.goto(start, span);
                        }
                        self.current = start;
                        self.block(else_);
                        self.else_ends.push((self.current, else_.end));
                    }
                    // Without an `else`, each clause must be proven: its failing edge must be
                    // dead (E0811), and goes to the same save so that the MIR is whole.
                    None => {
                        for &(_, fail) in &fails {
                            self.current = fail;
                            self.terminate(Terminator::GotoState {
                                state,
                                args: args.clone(),
                                span,
                            });
                        }
                    }
                }
                self.current = pass;
                self.end_path(Terminator::GotoState { state, args, span });
            }
            StmtKind::Asm { op, operand, effect } => {
                let operand = match operand {
                    hir::AsmOperand::None => mir::AsmOperand::None,
                    hir::AsmOperand::Runtime(symbol) => mir::AsmOperand::Runtime(*symbol),
                    hir::AsmOperand::Local(l) => mir::AsmOperand::Slot(self.local(*l)),
                };
                self.push(Stmt::Asm {
                    op: *op,
                    operand,
                    effect: *effect,
                    span,
                });
            }
        }
    }

    /// Branches to `then` if `e`, a `bool`, holds, and to `else_` if not. `and` and `or` only
    /// evaluate their right side when it decides.
    fn cond(&mut self, e: &hir::Expr, then: BlockId, else_: BlockId) {
        let span = e.span;
        match &e.kind {
            ExprKind::Bool(b) => self.goto(if *b { then } else { else_ }, span),
            ExprKind::Unary { op: UnOp::Not, operand } => self.cond(operand, else_, then),
            ExprKind::Logic { op, lhs, rhs } => {
                let rhs_bb = self.new_block(rhs.span);
                match op {
                    LogicOp::And => self.cond(lhs, rhs_bb, else_),
                    LogicOp::Or => self.cond(lhs, then, rhs_bb),
                }
                self.current = rhs_bb;
                self.cond(rhs, then, else_);
            }
            ExprKind::Compare { op, lhs, rhs } => {
                let l = self.value(lhs);
                let r = self.value(rhs);
                self.compare(*op, l, r, then, else_, span);
            }
            _ => {
                let v = self.value(e);
                self.terminate(Terminator::Branch {
                    cond: Cond::Test(v),
                    then,
                    else_,
                    span,
                });
            }
        }
    }

    /// Branches to `then` if `l op r` holds, and to `else_` if not; straight there when both are
    /// constants.
    fn compare(&mut self, op: CmpOp, l: Operand, r: Operand, then: BlockId, else_: BlockId, span: Span) {
        match (l, r) {
            (Operand::Const(l), Operand::Const(r)) => {
                let order = match (l, r) {
                    (Const::Num(l), Const::Num(r)) => Fixed::compare(l, r),
                    (Const::Enum(_, l), Const::Enum(_, r)) => l.index().cmp(&r.index()),
                    (l, r) => (l == Const::Bool(true)).cmp(&(r == Const::Bool(true))),
                };
                self.goto(if op.holds(order) { then } else { else_ }, span);
            }
            (l, r) => self.terminate(Terminator::Branch {
                cond: Cond::Compare { op, l, r },
                then,
                else_,
                span,
            }),
        }
    }

    /// The value a `match` tests. A constant `None` goes in a temporary, so the arms can ask its
    /// type and read its parts.
    fn scrutinee(&mut self, e: &hir::Expr) -> Operand {
        match self.value(e) {
            none @ Operand::Const(Const::None(_)) => {
                let s = self.temp(e.ty, e.span);
                self.push(Stmt::Assign {
                    dst: Place::Slot(s),
                    rv: Rvalue::Use(none),
                    span: e.span,
                });
                Operand::Slot(s)
            }
            s => s,
        }
    }

    /// A `match`: tests the arms in order and runs `run` on the first whose pattern matches `s`,
    /// after copying what the pattern binds into its local. The last arm isn't tested, as typeck
    /// proved the `match` exhaustive: a value no other arm matched matches it. A `_` is always
    /// last, since an arm after one is unreachable.
    fn arms<B>(&mut self, s: Operand, arms: &[hir::Arm<B>], span: Span, mut run: impl FnMut(&mut Self, &B)) {
        let join = self.new_block(span);
        for (i, arm) in arms.iter().enumerate() {
            let (pattern, at) = (arm.pattern.kind, arm.pattern.span);
            let next = if i + 1 < arms.len() && pattern != PatternKind::Wild {
                let body = self.new_block(arm.span);
                let next = self.new_block(arm.span);
                match pattern {
                    PatternKind::Bool(b) => self.compare(CmpOp::Eq, s, Operand::Const(Const::Bool(b)), body, next, at),
                    PatternKind::Variant(of, v) => {
                        self.compare(CmpOp::Eq, s, Operand::Const(Const::Enum(of, v)), body, next, at);
                    }
                    PatternKind::Some(_) => self.is_none(s, next, body, at),
                    PatternKind::None => self.is_none(s, body, next, at),
                    PatternKind::Wild => unreachable!("tested above"),
                }
                self.current = body;
                Some(next)
            } else {
                None
            };
            if let PatternKind::Some(Some(l)) = pattern {
                let local = self.declare(l);
                let payload = self.payload(s);
                self.push(Stmt::Assign {
                    dst: Place::Slot(local),
                    rv: Rvalue::Use(Operand::Part(payload)),
                    span: at,
                });
            }
            run(self, &arm.body);
            self.goto(join, arm.span);
            match next {
                Some(next) => self.current = next,
                None => break,
            }
        }
        self.current = join;
    }

    /// Branches to `then` if the `Option` `s` is `None`, and to `else_` if it has a value: on
    /// its tag, or on whether its word is the one its payload doesn't use.
    fn is_none(&mut self, s: Operand, then: BlockId, else_: BlockId, span: Span) {
        let ty = self.operand_ty(s);
        let Ty::Option(payload) = self.types.get(ty) else {
            unreachable!("HIR checked that `None` matches an `Option`")
        };
        match self.types.option_layout(payload) {
            OptionLayout::Niche { .. } => {
                self.compare(CmpOp::Eq, s, Operand::Const(Const::None(payload)), then, else_, span);
            }
            OptionLayout::Tagged { tag } => {
                let tag = self.part(s, tag, TyId::BOOL);
                self.terminate(Terminator::Branch {
                    cond: Cond::Test(Operand::Part(tag)),
                    then: else_,
                    else_: then,
                    span,
                });
            }
        }
    }

    /// The payload of the `Option` `s`: its first words.
    fn payload(&self, s: Operand) -> Part {
        let Ty::Option(payload) = self.types.get(self.operand_ty(s)) else {
            unreachable!("HIR checked that `Some` matches an `Option`")
        };
        self.part(s, 0, payload)
    }

    /// `dst = Some(value)`: the payload, then the tag if it has one. The value is evaluated
    /// first, so it may read `dst`.
    fn some(&mut self, dst: Place, ty: TyId, value: &hir::Expr, span: Span) {
        let Ty::Option(payload) = self.types.get(ty) else {
            unreachable!("HIR checked that `Some` is an `Option`")
        };
        let value = self.value(value);
        let whole = dst.operand();
        self.push(Stmt::Assign {
            dst: Place::Part(self.part(whole, 0, payload)),
            rv: Rvalue::Use(value),
            span,
        });
        if let OptionLayout::Tagged { tag } = self.types.option_layout(payload) {
            self.push(Stmt::Assign {
                dst: Place::Part(self.part(whole, tag, TyId::BOOL)),
                rv: Rvalue::Use(Operand::Const(Const::Bool(true))),
                span,
            });
        }
    }

    /// `dst = None`: the word no payload has, or a false tag over a zero payload. Nothing reads
    /// the payload of a `None` as a value, but a copy of the whole `Option` reads its words: they
    /// get a value here, so that a word is never read before something writes it, which the
    /// overlay verifier (crate::verify::overlay) would take for a value live since the start.
    fn none(&mut self, dst: Place, ty: TyId, span: Span) {
        let Ty::Option(payload) = self.types.get(ty) else {
            unreachable!("HIR checked that `None` is an `Option`")
        };
        let (dst, value) = match self.types.option_layout(payload) {
            OptionLayout::Niche { .. } => (dst, Const::None(payload)),
            OptionLayout::Tagged { tag } => {
                self.zero(dst.operand(), 0, payload, span);
                (Place::Part(self.part(dst.operand(), tag, TyId::BOOL)), Const::Bool(false))
            }
        };
        self.push(Stmt::Assign {
            dst,
            rv: Rvalue::Use(Operand::Const(value)),
            span,
        });
    }

    /// Zeroes the value of type `ty` `word` words into `base`, one scalar at a time: a `None`'s
    /// payload. A handle has no zero, and no `Option` holds one.
    fn zero(&mut self, base: Operand, word: u32, ty: TyId, span: Span) {
        let value = match self.types.get(ty) {
            Ty::Bool => Const::Bool(false),
            Ty::Num(n) => Const::Num(Fixed::zero(n.repr)),
            Ty::Enum(e) => Const::Enum(e, VariantIdx::new(0)),
            Ty::Record(r) => {
                let fields: Vec<_> = self.types.record_def(r).fields.iter().map(|f| (f.offset, f.ty)).collect();
                for (offset, field) in fields {
                    self.zero(base, word + offset, field, span);
                }
                return;
            }
            Ty::Vec(lane) | Ty::Mat(lane) => {
                let words = self.types.words(lane);
                for i in 0..3 {
                    self.zero(base, word + i * words, lane, span);
                }
                return;
            }
            Ty::Option(_) => {
                let part = self.part(base, word, ty);
                return self.none(Place::Part(part), ty, span);
            }
            Ty::Unit | Ty::Error | Ty::Unknown | Ty::Job | Ty::Task | Ty::Program => return,
        };
        let part = self.part(base, word, ty);
        self.push(Stmt::Assign {
            dst: Place::Part(part),
            rv: Rvalue::Use(Operand::Const(value)),
            span,
        });
    }

    /// The type of the value `op`, which is in a slot.
    fn operand_ty(&self, op: Operand) -> TyId {
        match op {
            Operand::Slot(s) => self.slots[s].ty,
            Operand::Part(p) => p.ty,
            Operand::Const(_) => unreachable!("only a slot or a part of one is asked its type"),
        }
    }

    /// The value of type `ty` `word` words into `base`, which is in a slot.
    fn part(&self, base: Operand, word: u32, ty: TyId) -> Part {
        let (slot, at) = match base {
            Operand::Slot(s) => (s, 0),
            Operand::Part(p) => (p.slot, p.word),
            Operand::Const(_) => unreachable!("a constant has no parts"),
        };
        Part {
            slot,
            word: at + u8::try_from(word).expect("a value is at most 255 words (E0136)"),
            ty,
        }
    }

    /// `dst = clamp(value, lo, hi)`. The ends are evaluated before anything is written.
    fn clamp(&mut self, dst: Place, ty: TyId, value: &hir::Expr, lo: &hir::Expr, hi: &hir::Expr, span: Span) {
        let value = self.value(value);
        let lo = self.value(lo);
        let hi = self.value(hi);
        self.bound(dst, ty, value, Some(lo), Some(hi), None, span);
    }

    /// `dst = value as ty` into a ranged type of the same representation: `value`, moved into
    /// the range if it's outside it, which is a failed `Narrowing` check unless it saturates.
    /// Only the ends `value`'s type can be past are tested.
    fn range_check(&mut self, dst: Place, ty: TyId, value: &hir::Expr, guard: Guard, span: Span) {
        let from = self.types.get(value.ty).number().expect("HIR checked this converts a number");
        let into = self.types.get(ty).number().expect("HIR checked this converts to a number");
        let value = self.value(value);
        let ((from_lo, from_hi), (lo, hi)) = (from.bounds(), into.bounds());
        let lo = Fixed::compare(from_lo, lo).is_lt().then_some(Operand::Const(Const::Num(lo)));
        let hi = Fixed::compare(from_hi, hi).is_gt().then_some(Operand::Const(Const::Num(hi)));
        let fail = (guard == Guard::Checked).then_some(Check::Narrowing);
        self.bound(dst, ty, value, lo, hi, fail, span);
    }

    /// `dst = value`, raised to `lo` if it's below it, then lowered to `hi` if it's above it, so
    /// when `lo > hi` the result is `hi`. Each end is tested only if there is one, and moving the
    /// value to it is the failed check `fail`, if there is one. The result goes through a
    /// temporary when `hi` reads `dst`, which is written before `hi` is compared, and when `dst`
    /// is a `var`, a value or a part, which range analysis knows only by its type: every write is
    /// the final value.
    #[expect(clippy::too_many_arguments, reason = "each end is optional, so they don't group")]
    fn bound(
        &mut self,
        dst: Place,
        ty: TyId,
        value: Operand,
        lo: Option<Operand>,
        hi: Option<Operand>,
        fail: Option<Check>,
        span: Span,
    ) {
        let by_type = match dst {
            Place::Slot(s) => matches!(self.slots[s].kind, SlotKind::Var(_)),
            Place::Part(_) => true,
        };
        let result = if hi == Some(dst.operand()) || by_type {
            Place::Slot(self.temp(ty, span))
        } else {
            dst
        };
        let failed = |cx: &mut Self| {
            if let Some(check) = fail {
                cx.push(Stmt::Fail { check, span });
            }
        };
        match lo {
            Some(lo) => {
                let raise = self.new_block(span);
                let keep = self.new_block(span);
                let upper = self.new_block(span);
                self.compare(CmpOp::Lt, value, lo, raise, keep, span);
                for (block, from) in [(raise, lo), (keep, value)] {
                    self.current = block;
                    self.push(Stmt::Assign {
                        dst: result,
                        rv: Rvalue::Use(from),
                        span,
                    });
                    if block == raise {
                        failed(self);
                    }
                    self.goto(upper, span);
                }
                self.current = upper;
            }
            None => self.push(Stmt::Assign {
                dst: result,
                rv: Rvalue::Use(value),
                span,
            }),
        }
        if let Some(hi) = hi {
            let lower = self.new_block(span);
            let join = self.new_block(span);
            self.compare(CmpOp::Gt, result.operand(), hi, lower, join, span);
            self.current = lower;
            self.push(Stmt::Assign {
                dst: result,
                rv: Rvalue::Use(hi),
                span,
            });
            failed(self);
            self.goto(join, span);
            self.current = join;
        }
        if result != dst {
            self.push(Stmt::Assign {
                dst,
                rv: Rvalue::Use(result.operand()),
                span,
            });
        }
    }

    fn value(&mut self, e: &hir::Expr) -> Operand {
        self.expr(e).expect("HIR checked that this expression has a value")
    }

    /// Lowers `e`, returning where its value is, or `None` for a call that returns nothing.
    fn expr(&mut self, e: &hir::Expr) -> Option<Operand> {
        match &e.kind {
            ExprKind::Num(n) => Some(Operand::Const(Const::Num(*n))),
            ExprKind::Bool(b) => Some(Operand::Const(Const::Bool(*b))),
            // A change of unit alone is the value itself: the MIR doesn't see units.
            ExprKind::Convert {
                operand,
                kind: Conversion::Widen,
            } if self.types.lane_num(operand.ty) == self.types.lane_num(e.ty) => Some(self.value(operand)),
            ExprKind::Variant { of, variant } => Some(Operand::Const(Const::Enum(*of, *variant))),
            ExprKind::Job(job) => Some(Operand::Const(Const::Job(*job))),
            ExprKind::Task(task) => Some(Operand::Const(Const::Task(*task))),
            ExprKind::Program(program) => Some(Operand::Const(Const::Program(*program))),
            ExprKind::Request { request, target } => {
                let target = self.value(target);
                self.push(Stmt::Request {
                    request: *request,
                    target,
                    span: e.span,
                });
                None
            }
            ExprKind::Arm { task, at } => {
                let task = self.value(task);
                let at = self.value(at);
                self.push(Stmt::Arm { task, at, span: e.span });
                None
            }
            ExprKind::None => match self.types.get(e.ty) {
                Ty::Option(payload) if matches!(self.types.option_layout(payload), OptionLayout::Niche { .. }) => {
                    Some(Operand::Const(Const::None(payload)))
                }
                _ => {
                    let dst = self.temp(e.ty, e.span);
                    self.none(Place::Slot(dst), e.ty, e.span);
                    Some(Operand::Slot(dst))
                }
            },
            ExprKind::SetRaw { slot, value } => {
                let value = self.value(value);
                self.push(Stmt::SetRaw {
                    slot: *slot,
                    value,
                    span: e.span,
                });
                None
            }
            ExprKind::Alarm(code) => {
                self.push(Stmt::Alarm {
                    code: *code,
                    span: e.span,
                });
                None
            }
            ExprKind::Check { cond, code } => {
                // A failed check under `OnError::Continue` goes on after it, as one that held.
                let fail = self.new_block(e.span);
                let ok = self.new_block(e.span);
                self.cond(cond, ok, fail);
                self.current = fail;
                self.push(Stmt::Fail {
                    check: Check::User(*code),
                    span: e.span,
                });
                self.goto(ok, e.span);
                self.current = ok;
                None
            }
            ExprKind::Local(l) => Some(Operand::Slot(self.local(*l))),
            ExprKind::Field { base, field } => {
                let base = self.value(base);
                Some(Operand::Part(self.field(base, *field)))
            }
            ExprKind::Component { base, component } => {
                let base = self.value(base);
                Some(Operand::Part(self.component(base, *component)))
            }
            ExprKind::Call { .. } if e.ty == TyId::UNIT => {
                self.call(None, e);
                None
            }
            _ => {
                let dst = self.temp(e.ty, e.span);
                self.assign(Place::Slot(dst), e);
                Some(Operand::Slot(dst))
            }
        }
    }

    /// Evaluates `e` into `dst`. `dst` is written last, so `e` may read it.
    fn assign(&mut self, dst: Place, e: &hir::Expr) {
        let span = e.span;
        let rv = match &e.kind {
            ExprKind::Num(_)
            | ExprKind::Bool(_)
            | ExprKind::Variant { .. }
            | ExprKind::Job(_)
            | ExprKind::Task(_)
            | ExprKind::Program(_)
            | ExprKind::Local(_)
            | ExprKind::Field { .. }
            | ExprKind::Component { .. } => Rvalue::Use(self.value(e)),
            ExprKind::Unary { op: UnOp::Neg, operand } => Rvalue::Neg(self.value(operand)),
            ExprKind::Unary { op: UnOp::Abs, operand } if matches!(self.types.get(operand.ty), Ty::Vec(_)) => {
                Rvalue::Length(self.value(operand))
            }
            ExprKind::Unary { op: UnOp::Abs, operand } => Rvalue::Abs(self.value(operand)),
            ExprKind::Unary { op: UnOp::Unit, operand } => Rvalue::Direction(self.value(operand)),
            ExprKind::Unary { op: UnOp::Sin, operand } => Rvalue::Trig(mir::Trig::Sin, self.value(operand)),
            ExprKind::Unary { op: UnOp::Cos, operand } => Rvalue::Trig(mir::Trig::Cos, self.value(operand)),
            ExprKind::Now => Rvalue::Now,
            ExprKind::Global(g) => Rvalue::Global(*g),
            ExprKind::Mul { lhs, rhs } => {
                let l = self.value(lhs);
                let r = self.value(rhs);
                Rvalue::Mul { l, r }
            }
            ExprKind::VecProduct { op, lhs, rhs } => {
                let l = self.value(lhs);
                let r = self.value(rhs);
                Rvalue::VecProduct { op: *op, l, r }
            }
            ExprKind::Div { lhs, rhs, guard } => {
                let l = self.value(lhs);
                let r = self.value(rhs);
                Rvalue::Div { l, r, guard: *guard }
            }
            // Into a range of the same representation: a compare and pick, which the range
            // analysis sees through, not a conversion. (A `vec` has no range, and no `num`.)
            ExprKind::Convert {
                operand,
                kind: Conversion::Narrow(guard),
            } if self
                .types
                .get(e.ty)
                .num()
                .is_some_and(|to| self.types.get(operand.ty).num() == Some(to)) =>
            {
                return self.range_check(dst, e.ty, operand, *guard, span);
            }
            ExprKind::Convert { operand, kind } => match self.value(operand) {
                // A widened constant is a constant: no bits are lost when the type holds it.
                Operand::Const(Const::Num(n)) if self.types.get(e.ty).num().is_some_and(|t| t.holds(n.ty())) => {
                    let ty = self.types.get(e.ty).num().expect("checked above");
                    Rvalue::Use(Operand::Const(Const::Num(n.widen(ty))))
                }
                value => Rvalue::Convert {
                    value,
                    guard: match kind {
                        Conversion::Widen => None,
                        Conversion::Narrow(guard) => Some(*guard),
                    },
                },
            },
            ExprKind::Binary { op, mode, lhs, rhs } => {
                let l = self.value(lhs);
                let r = self.value(rhs);
                Rvalue::Binary {
                    op: *op,
                    mode: *mode,
                    l,
                    r,
                }
            }
            ExprKind::Call { .. } => match dst {
                Place::Slot(dst) => return self.call(Some(dst), e),
                // A call's result goes in a slot: one for a part is copied there.
                Place::Part(_) => Rvalue::Use(self.value(e)),
            },
            ExprKind::Record { fields, .. } => return self.record(dst, e.ty, fields, span),
            ExprKind::Vector(components) => return self.vector(dst, e.ty, components, span),
            ExprKind::Unary {
                op: UnOp::Transpose,
                operand,
            } => return self.transpose(dst, operand, span),
            ExprKind::Some(value) => return self.some(dst, e.ty, value, span),
            ExprKind::None => return self.none(dst, e.ty, span),
            ExprKind::Clamp { value, lo, hi } => return self.clamp(dst, e.ty, value, lo, hi, span),
            ExprKind::Match { scrutinee, arms } => {
                // The arms are tested before any is run, so an arm may read `dst`.
                let s = self.scrutinee(scrutinee);
                return self.arms(s, arms, span, |b, body| b.assign(dst, body));
            }
            ExprKind::Unary { op: UnOp::Not, .. } | ExprKind::Compare { .. } | ExprKind::Logic { .. } => {
                // A `bool` value: branch, and write +1 or +0 on each side.
                let yes = self.new_block(span);
                let no = self.new_block(span);
                let join = self.new_block(span);
                self.cond(e, yes, no);
                for (block, value) in [(yes, true), (no, false)] {
                    self.current = block;
                    self.push(Stmt::Assign {
                        dst,
                        rv: Rvalue::Use(Operand::Const(Const::Bool(value))),
                        span,
                    });
                    self.goto(join, span);
                }
                self.current = join;
                return;
            }
            ExprKind::SetRaw { .. }
            | ExprKind::Alarm(_)
            | ExprKind::Check { .. }
            | ExprKind::Request { .. }
            | ExprKind::Arm { .. } => {
                unreachable!("this has no value")
            }
            ExprKind::Literal(_)
            | ExprKind::Const(_)
            | ExprKind::As { .. }
            | ExprKind::SaturateProduct(_)
            | ExprKind::FieldName { .. }
            | ExprKind::Index { .. } => {
                unreachable!("typeck replaces these")
            }
            ExprKind::Error(_) => unreachable!("HIR with errors doesn't reach MIR"),
        };
        // Arithmetic on a `vec` is on each component, but for a copy, a read of a `var`, a
        // cross product, a unit vector and what the interpreter does on the whole vector.
        match self.types.get(e.ty) {
            Ty::Vec(c)
                if !matches!(
                    rv,
                    Rvalue::Use(_) | Rvalue::Global(_) | Rvalue::VecProduct { .. } | Rvalue::Direction(_)
                ) =>
            {
                match self.whole_vector(&rv, c) {
                    Some(rv) => self.push(Stmt::Assign { dst, rv, span }),
                    None => self.per_component(dst, c, &rv, span),
                }
            }
            _ => self.push(Stmt::Assign { dst, rv, span }),
        }
    }

    /// `rv`, into a `vec` of `lane`s, as the interpreter's op on the whole vector if it has one:
    /// a checked `+` or `-` of `vec<dp>`s with no declared range (`VAD`, `VSU`; a range would
    /// need a check of its own), or a `vec<dp>` times a `dp` (`VXSC`).
    fn whole_vector(&self, rv: &Rvalue, lane: TyId) -> Option<Rvalue> {
        let lane = self.types.get(lane).number()?;
        if lane.repr.precision != Precision::Double {
            return None;
        }
        match *rv {
            Rvalue::Binary {
                op,
                mode: ArithMode::Checked,
                l,
                r,
            } if lane.range.is_none() => Some(Rvalue::VecArith {
                op: match op {
                    ArithOp::Add => VecArith::Add,
                    ArithOp::Sub => VecArith::Sub,
                },
                l,
                r,
            }),
            Rvalue::Mul { l, r } => {
                let is_dp = |op: Operand| {
                    let ty = match op {
                        Operand::Const(c) => c.ty(),
                        _ => self.types.get(self.operand_ty(op)),
                    };
                    matches!(ty, Ty::Num(n) if n.repr.precision == Precision::Double)
                };
                let (v, s) = if is_dp(r) { (l, r) } else { (r, l) };
                let lanes_dp = |op: Operand| match op {
                    Operand::Const(_) => false,
                    _ => self
                        .types
                        .lane_num(self.operand_ty(op))
                        .is_some_and(|t| t.precision == Precision::Double),
                };
                (is_dp(s) && lanes_dp(v)).then_some(Rvalue::VecArith {
                    op: VecArith::Scale,
                    l: v,
                    r: s,
                })
            }
            _ => None,
        }
    }

    /// `dst = rv` for a `vec` `dst`, one component at a time, as the MIR's arithmetic is on
    /// numbers: a `vec` operand gives its component, and a number, such as `v * s`'s `s`, is used
    /// for each. Component `k` of `dst` is written after component `k` of each operand is read,
    /// and two `vec`s in one slot are the same words or none of the same, so `dst` may be an
    /// operand.
    fn per_component(&mut self, dst: Place, component: TyId, rv: &Rvalue, span: Span) {
        let words = self.types.words(component);
        for k in Component::ALL {
            let rv = rv.clone().map_operands(|op| match op {
                Operand::Const(_) => op,
                _ => match self.types.get(self.operand_ty(op)) {
                    Ty::Vec(c) => Operand::Part(self.part(op, k.index() * self.types.words(c), c)),
                    _ => op,
                },
            });
            let dst = Place::Part(self.part(dst.operand(), k.index() * words, component));
            self.push(Stmt::Assign { dst, rv, span });
        }
    }

    /// `dst = [x, y, z]`: as for a record literal, every component is evaluated before any is
    /// written, and the `vec` is built in a temporary when one reads `dst`'s slot.
    fn vector(&mut self, dst: Place, ty: TyId, components: &[hir::Expr; 3], span: Span) {
        let Some(component) = self.types.components(ty) else {
            unreachable!("HIR checked that a vector literal is a `vec` or a `mat`")
        };
        let values = components.each_ref().map(|c| self.value(c));
        let into = if values.iter().any(|v| v.slot() == Some(dst.slot())) {
            Place::Slot(self.temp(ty, span))
        } else {
            dst
        };
        let words = self.types.words(component);
        for (k, value) in Component::ALL.into_iter().zip(values) {
            self.push(Stmt::Assign {
                dst: Place::Part(self.part(into.operand(), k.index() * words, component)),
                rv: Rvalue::Use(value),
                span,
            });
        }
        if into != dst {
            self.push(Stmt::Assign {
                dst,
                rv: Rvalue::Use(into.operand()),
                span,
            });
        }
    }

    /// `dst = transpose(m)`: an 18-word move, element `[i][j]` of `dst` from `[j][i]` of `m`, built
    /// in a temporary when `m` is in `dst`'s slot.
    fn transpose(&mut self, dst: Place, m: &hir::Expr, span: Span) {
        let ty = m.ty;
        let m = self.value(m);
        let into = if m.slot() == Some(dst.slot()) {
            Place::Slot(self.temp(ty, span))
        } else {
            dst
        };
        for i in Component::ALL {
            let to = Operand::Part(self.component(into.operand(), i));
            for j in Component::ALL {
                let from = Operand::Part(self.component(Operand::Part(self.component(m, j)), i));
                self.push(Stmt::Assign {
                    dst: Place::Part(self.component(to, j)),
                    rv: Rvalue::Use(from),
                    span,
                });
            }
        }
        if into != dst {
            self.push(Stmt::Assign {
                dst,
                rv: Rvalue::Use(into.operand()),
                span,
            });
        }
    }

    /// The place `target`, a local or a part of one, is.
    fn place(&self, target: &hir::Expr) -> Place {
        match &target.kind {
            ExprKind::Local(l) => Place::Slot(self.local(*l)),
            ExprKind::Field { base, field } => Place::Part(self.field(self.place(base).operand(), *field)),
            ExprKind::Component { base, component } => Place::Part(self.component(self.place(base).operand(), *component)),
            _ => unreachable!("HIR checked that an assignment's target is a place"),
        }
    }

    /// Field `field` of the record `base` is: a part of the same slot, further in.
    fn field(&self, base: Operand, field: FieldIdx) -> Part {
        let Ty::Record(r) = self.types.get(self.operand_ty(base)) else {
            unreachable!("HIR checked that a field is of a record")
        };
        let f = &self.types.record_def(r).fields[field];
        self.part(base, f.offset, f.ty)
    }

    /// Component `k` of the `vec` `base`, or row `k` of the `mat`, is: a part of the same slot,
    /// further in.
    fn component(&self, base: Operand, k: Component) -> Part {
        let Some(c) = self.types.components(self.operand_ty(base)) else {
            unreachable!("HIR checked that a component is of a `vec` or a `mat`")
        };
        self.part(base, k.index() * self.types.words(c), c)
    }

    /// `dst = R { f: e, … }`: each field written in turn, and a field that is a record literal
    /// itself written field by field too. Every value is evaluated, in the order written, before
    /// any field is written, and the record is built in a temporary when a value reads `dst`'s
    /// slot.
    fn record(&mut self, dst: Place, ty: TyId, fields: &[hir::FieldValue], span: Span) {
        let mut values = Vec::new();
        self.record_values(ty, 0, fields, &mut values);
        let into = if values.iter().any(|(_, _, v)| v.slot() == Some(dst.slot())) {
            Place::Slot(self.temp(ty, span))
        } else {
            dst
        };
        let (slot, base) = match into {
            Place::Slot(s) => (s, 0),
            Place::Part(p) => (p.slot, p.word),
        };
        for (word, ty, value) in values {
            self.push(Stmt::Assign {
                dst: Place::Part(Part {
                    slot,
                    word: base + word,
                    ty,
                }),
                rv: Rvalue::Use(value),
                span,
            });
        }
        if into != dst {
            self.push(Stmt::Assign {
                dst,
                rv: Rvalue::Use(into.operand()),
                span,
            });
        }
    }

    /// Evaluates the values of a literal of the record type `ty`, `word` words into the record
    /// being built, and adds where each goes, its type and where it is to `out`.
    fn record_values(&mut self, ty: TyId, word: u8, fields: &[hir::FieldValue], out: &mut Vec<(u8, TyId, Operand)>) {
        let Ty::Record(r) = self.types.get(ty) else {
            unreachable!("HIR checked that a record literal is of a record")
        };
        for f in fields {
            let field = &self.types.record_def(r).fields[f.field];
            let at = word + u8::try_from(field.offset).expect("a value is at most 255 words (E0136)");
            match &f.value.kind {
                ExprKind::Record { fields, .. } => self.record_values(field.ty, at, fields, out),
                _ => {
                    let value = self.value(&f.value);
                    out.push((at, field.ty, value));
                }
            }
        }
    }

    /// The arguments to `callee`'s parameters, in their order. Every argument is evaluated, in
    /// the order written, before any parameter is written: an argument may call the same sub
    /// and overwrite its parameters.
    fn args(&mut self, callee: FnId, args: &[hir::Arg]) -> Vec<Operand> {
        let mut values: Vec<Option<Operand>> = vec![None; self.hir.fns[callee].params().len()];
        for arg in args {
            values[arg.param.index()] = Some(self.value(&arg.value));
        }
        values
            .into_iter()
            .map(|v| v.expect("HIR checked every parameter is given"))
            .collect()
    }

    /// `goto wait(for: d)`'s argument, `$clock::now() + d` as `resolve` makes it: the due time,
    /// and `d`, which stays as it is until the save.
    fn due(&mut self, e: &hir::Expr) -> (Operand, Operand) {
        let ExprKind::Binary {
            op: ArithOp::Add,
            mode: ArithMode::Wrap,
            lhs,
            rhs,
        } = &e.kind
        else {
            unreachable!("resolve makes `for:` the due time");
        };
        // In the order `value` makes them, so the MIR is as for any other sum.
        let due = self.temp(e.ty, e.span);
        let now = self.value(lhs);
        let gap = self.value(rhs);
        self.push(Stmt::Assign {
            dst: Place::Slot(due),
            rv: Rvalue::Binary {
                op: ArithOp::Add,
                mode: ArithMode::Wrap,
                l: now,
                r: gap,
            },
            span: e.span,
        });
        (Operand::Slot(due), gap)
    }

    fn call(&mut self, dst: Option<SlotId>, e: &hir::Expr) {
        let ExprKind::Call { callee, args } = &e.kind else {
            unreachable!("only called for calls");
        };
        let args = self.args(*callee, args);
        self.push(Stmt::Call {
            dst,
            callee: self.body_of[*callee],
            args,
            span: e.span,
        });
    }
}

/// The `int` constant `n`.
fn int(n: i16) -> Operand {
    Operand::int(n)
}

/// Where `what`, kept by `caller`, is first kept: an arm's capture, or a return it hands on, is
/// its own caller's.
fn root(hir: &Hir, mut caller: FnId, mut what: Root) -> (FnId, Root) {
    while let Some(arm) = &hir.fns[caller].arm {
        let next = match what {
            Root::Local(l) => match arm.captures.iter().find(|&&(c, _)| c == l) {
                Some(&(_, of)) => Root::Local(of),
                None => break,
            },
            Root::Site if arm.keeps_return => Root::Site,
            Root::Site => break,
        };
        (caller, what) = (arm.caller, next);
    }
    (caller, what)
}
