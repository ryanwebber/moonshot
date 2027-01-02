//! Type checking: gives every expression in the HIR its type (semantics 2 and 3).
//!
//! `resolve` leaves the types `UNKNOWN`, literals as written and `as` unchecked. This pass walks
//! each body in order and, for each expression, checks it against the type its context expects.
//! A literal takes its type from that context (semantics 2.3), a number widens implicitly to a
//! type that holds its range (2.4), and an `as` becomes a `Convert`. Units (2.2) are checked here
//! and nowhere else: `+`, `-`, comparisons and implicit conversions need the same unit on both
//! sides, and `*` and `/` combine them. Every error is reported, and an expression that fails
//! becomes `ExprKind::Error`, so one mistake doesn't cause others.

use std::{cmp::Ordering, collections::HashMap, mem};

use agc::arith::{self, Fixed, Precision, fixed::decimal};
use syntax::{
    Code, Diagnostic, Diagnostics, ErrorReported, Span,
    index::{Idx, IndexVec},
};

use crate::{
    TEST_WORDS,
    hir::{
        Arg, ArithMode, ArithOp, Arm, Block, CmpOp, ConstDef, ConstDefId, Conversion, ExitIdx, Expr, ExprKind, Field, FieldValue,
        FnId, Function, GlobalId, Guard, Hir, Local, LocalId, LocalKind, LogicOp, Pattern, PatternKind, Stmt, StmtKind, Timer,
        UnOp, VecProduct,
    },
    literal::{self, Literal},
    pattern,
    resolve::handle_held,
    symbol::{Interner, Symbol},
    types::{self, Component, FieldIdx, Num, RecordId, Ty, TyId, Types, exact, scale_in_range},
    units::{Factor, MAX_POWER, Unit},
};

/// Checks every body in `hir`, filling in the types `resolve` left unknown.
pub fn check(hir: &mut Hir, interner: &Interner, types: &mut Types, diagnostics: &mut Diagnostics) {
    // Every parameter has a written type, so calls can be checked before their callee's body is,
    // and a body can call itself.
    let params: IndexVec<FnId, Vec<(Symbol, TyId)>> = hir
        .fns
        .iter()
        .map(|f| f.params().map(|p| (f.locals[p].name, f.locals[p].ty)).collect())
        .collect();
    let globals: IndexVec<GlobalId, (Symbol, TyId)> = hir.globals.iter().map(|g| (g.name, g.ty)).collect();
    // Each `const` names only those before it (`resolve` orders them), and is folded to a value
    // that each use copies.
    for id in hir.consts.ids() {
        let c = &mut hir.consts[id];
        let (name, ty, span) = (c.name, c.ty, c.span);
        let placeholder = Expr {
            kind: ExprKind::Bool(false),
            ty: TyId::UNKNOWN,
            span,
        };
        let value = mem::replace(&mut c.value, placeholder);
        let value = Checker {
            fns: &hir.fns,
            params: &params,
            consts: &hir.consts,
            globals: &globals,
            interner,
            types,
            diagnostics,
            // A `const`'s value has no locals and no `return`.
            f: hir.jobs[hir.main].start,
            locals: &mut IndexVec::new(),
        }
        .const_value(value, name, ty);
        hir.consts[id].value = value;
    }
    let start = hir.jobs[hir.main].start;
    // A module-level `var`'s first value is what a `const`'s may be, folded the same way. A `pad
    // var` has none: the ground loads it, so its type must hold whatever words it loads (E0141).
    for id in hir.globals.ids() {
        let g = &mut hir.globals[id];
        let (name, ty, span) = (g.name, g.ty, g.span);
        let Some(value) = g.value.take() else {
            check_pad_type(name, ty, span, interner, types, diagnostics);
            continue;
        };
        let value = Checker {
            fns: &hir.fns,
            params: &params,
            consts: &hir.consts,
            globals: &globals,
            interner,
            types,
            diagnostics,
            f: start,
            locals: &mut IndexVec::new(),
        }
        .const_value(value, name, ty);
        hir.globals[id].value = Some(value);
    }
    // The jobs', tasks' and programs' headers, which name only `const`s (a program's `abort` is
    // resolved already).
    let jobs = hir.jobs.iter_mut().map(|job| {
        let fields = [
            (Field::Priority, Some(&mut job.priority)),
            (Field::OnError, job.on_error.as_mut()),
            (Field::Period, job.period.as_mut()),
            (Field::Deadline, job.deadline.as_mut()),
        ];
        (job.name, fields)
    });
    let tasks = hir.tasks.iter_mut().map(|task| {
        (
            task.name,
            [
                (Field::Every, task.every.as_mut()),
                (Field::OnError, task.on_error.as_mut()),
                (Field::Timer, task.timer.as_mut()),
                (Field::Every, None),
            ],
        )
    });
    let programs = hir.programs.iter_mut().map(|program| {
        (
            program.name,
            [
                (Field::Number, Some(&mut program.number)),
                (Field::Abort, None),
                (Field::LoadLimit, program.load_limit.as_mut()),
                (Field::Background, program.background.as_mut()),
            ],
        )
    });
    for (name, fields) in jobs.chain(tasks).chain(programs) {
        for (field, header) in fields {
            let Some(header) = header else { continue };
            let placeholder = Expr {
                kind: ExprKind::Bool(false),
                ty: TyId::UNKNOWN,
                span: header.value.span,
            };
            let value = mem::replace(&mut header.value, placeholder);
            header.value = Checker {
                fns: &hir.fns,
                params: &params,
                consts: &hir.consts,
                globals: &globals,
                interner,
                types,
                diagnostics,
                f: start,
                locals: &mut IndexVec::new(),
            }
            .header_value(value, name, field, header.ty);
        }
    }
    // Each program's number is its own: PROG shows it, and nothing else tells two apart.
    let mut numbered: HashMap<u16, &crate::hir::Program> = HashMap::new();
    for program in hir.programs.iter() {
        let ExprKind::Num(_) = program.number.value.kind else {
            continue;
        };
        if let Some(first) = numbered.insert(program.number(), program) {
            let (name, first_name) = (interner.get(program.name), interner.get(first.name));
            diagnostics.emit(
                Diagnostic::error(
                    Code::ProgramNumber,
                    format!("`{name}` and `{first_name}` have the same number, {}", program.number()),
                    program.number.value.span,
                    "the same number again",
                )
                .with_secondary(first.number.value.span, format!("`{first_name}`'s number"))
                .with_note("PROG shows the selected program's number, so each program needs its own"),
            );
        }
    }
    t5_tasks(hir, interner, diagnostics);
    // A program's background load leaves room for its jobs and tasks only below its load limit.
    for program in hir.programs.iter() {
        let (Some(background), limit) = (&program.background, &program.load_limit) else {
            continue;
        };
        let folded = |value: &crate::hir::HeaderValue| matches!(value.value.kind, ExprKind::Num(_));
        if !folded(background) || limit.as_ref().is_some_and(|limit| !folded(limit)) {
            continue;
        }
        if program.background() >= program.load_limit() {
            let name = interner.get(program.name);
            let mut diagnostic = Diagnostic::error(
                Code::Overload,
                format!(
                    "`{name}`'s background takes {}%, and its load limit is {}%",
                    program.background(),
                    program.load_limit()
                ),
                background.value.span,
                "nothing else would fit",
            )
            .with_note("its jobs and tasks run in what the background leaves below the load limit")
            .with_help("lower `background` below `load_limit`");
            if let Some(limit) = limit {
                diagnostic = diagnostic.with_secondary(limit.value.span, "its load limit");
            }
            diagnostics.emit(diagnostic);
        }
    }
    for id in hir.fns.ids() {
        // An arm's captured locals have its caller's types, which the caller, checked first,
        // has given its `let`s.
        if let Some(arm) = &hir.fns[id].arm {
            let tys: Vec<(LocalId, TyId)> = arm
                .captures
                .iter()
                .map(|&(l, c)| (l, hir.fns[arm.caller].locals[c].ty))
                .collect();
            for (l, ty) in tys {
                hir.fns[id].locals[l].ty = ty;
            }
        }
        let f = &mut hir.fns[id];
        let mut locals = mem::take(&mut f.locals);
        let end = f.body.end;
        let body = mem::replace(&mut f.body, Block { stmts: Vec::new(), end });
        let requires = mem::take(&mut f.requires);
        let mut checker = Checker {
            fns: &hir.fns,
            params: &params,
            consts: &hir.consts,
            globals: &globals,
            interner,
            types,
            diagnostics,
            f: id,
            locals: &mut locals,
        };
        let requires = requires.into_iter().map(|r| checker.requires(r)).collect();
        let body = checker.block(body);
        let f = &mut hir.fns[id];
        f.locals = locals;
        f.body = body;
        f.requires = requires;
    }
    check_sizes(hir, interner, types, diagnostics);
}

/// Reports each task on `Timer::T5` that T5RUPT can't run (E0924): one with no `every`, one whose
/// `every` is over [`Timer::T5_EVERY`], one whose `every` isn't the first T5 task's, since T5RUPT
/// runs them in turn in one round, and one past a centisecond a task in that round
/// (runtime/adapted/t5disp.agc).
fn t5_tasks(hir: &Hir, interner: &Interner, diagnostics: &mut Diagnostics) {
    let mut first: Option<(&crate::hir::Task, i32)> = None;
    let mut count = 0;
    for task in hir.tasks.iter().filter(|task| task.timer() == Timer::T5) {
        let name = interner.get(task.name);
        let at = task.timer.as_ref().expect("a T5 task's header names its timer").value.span;
        let Some(every) = &task.every else {
            diagnostics.emit(
                Diagnostic::error(Code::T5Task, format!("`{name}` is on T5 with no `every`"), at, "on T5")
                    .with_note("T5RUPT runs its tasks every period, so a T5 task is periodic")
                    .with_help(format!("give it an `every` of at most {}cs", Timer::T5_EVERY)),
            );
            continue;
        };
        let ExprKind::Num(cs) = every.value.kind else { continue };
        let cs = cs.units();
        if cs > Timer::T5_EVERY {
            diagnostics.emit(
                Diagnostic::error(
                    Code::T5Task,
                    format!("`{name}` is on T5 every {cs}cs, over T5's {}cs", Timer::T5_EVERY),
                    every.value.span,
                    "too long for T5",
                )
                .with_secondary(at, "on T5")
                .with_note("T5RUPT comes at least every 100 ms, which the Rupt Lock check counts on")
                .with_help("put it on `Timer::T3`, or shorten its `every`"),
            );
            continue;
        }
        let Some((first, round)) = first else {
            first = Some((task, cs));
            count = 1;
            continue;
        };
        let first_name = interner.get(first.name);
        let first_at = first.every.as_ref().expect("the first T5 task has an `every`").value.span;
        if cs != round {
            diagnostics.emit(
                Diagnostic::error(
                    Code::T5Task,
                    format!("`{name}` is on T5 every {cs}cs, but `{first_name}` every {round}cs"),
                    every.value.span,
                    "another period",
                )
                .with_secondary(first_at, format!("`{first_name}` is on T5 every {round}cs"))
                .with_note("T5RUPT runs its tasks in turn, one a run, in one round each `every`")
                .with_help(format!("give it `every: {round}cs`, or put it on `Timer::T3`")),
            );
            continue;
        }
        count += 1;
        if count > round {
            diagnostics.emit(
                Diagnostic::error(
                    Code::T5Task,
                    format!("`{name}` is task {count} on T5, over one a centisecond of its {round}cs"),
                    at,
                    "one too many for T5",
                )
                .with_secondary(first_at, format!("the round is `{first_name}`'s {round}cs"))
                .with_note("T5RUPT runs its tasks in turn, a centisecond apart at least: TIME5 counts whole centiseconds")
                .with_help("do two of the tasks' work in one"),
            );
        }
    }
}

/// The most words a value may take: the MIR and LIR address a value's words with a byte.
pub const MAX_VALUE_WORDS: u32 = 255;

/// Reports a `pad var` whose type says more than any words the ground loads can keep to (E0141):
/// one that is or holds a ranged type, a `bool`, an enum, an `Option` or a handle. Numbers, and
/// records, `vec`s and `mat`s of them, are what it may be: every word is one of their values.
fn check_pad_type(name: Symbol, ty: TyId, span: Span, interner: &Interner, types: &Types, diagnostics: &mut Diagnostics) {
    /// The part of `ty` no loaded word is sure to be, if there is one.
    fn unloadable(ty: TyId, types: &Types) -> Option<TyId> {
        match types.get(ty) {
            Ty::Error | Ty::Unknown => None,
            Ty::Num(num) => num.range.map(|_| ty),
            Ty::Vec(of) | Ty::Mat(of) => unloadable(of, types),
            Ty::Record(id) => types.record_def(id).fields.iter().find_map(|f| unloadable(f.ty, types)),
            Ty::Unit | Ty::Bool | Ty::Enum(_) | Ty::Option(_) | Ty::Job | Ty::Task | Ty::Program => Some(ty),
        }
    }
    if let Some(part) = unloadable(ty, types) {
        let what = if part == ty {
            format!("`{}`", types.display(ty))
        } else {
            format!("`{}`, which holds a `{}`", types.display(ty), types.display(part))
        };
        diagnostics.emit(Diagnostic::error(
            Code::PadType,
            format!(
                "`pad var {}` can't be of type {what}: the ground can load words that are no `{}`",
                interner.get(name),
                types.display(part)
            ),
            span,
            "a pad var is made of numbers: `sp`, `dp`, `int` and `time`, and records, `vec`s and `mat`s of them",
        ));
    }
}

/// Reports each module-level `var`, local, parameter and return value longer than
/// [`MAX_VALUE_WORDS`] (E0136). `Checker::expr` reports any other value.
fn check_sizes(hir: &Hir, interner: &Interner, types: &Types, diagnostics: &mut Diagnostics) {
    let globals = hir.globals.iter().map(|g| (g.name, "is", g.ty, g.span));
    let locals = hir
        .fns
        .iter()
        .flat_map(|f| f.locals.iter().map(|l| (l.name, "is", l.ty, l.span)));
    let rets = hir.fns.iter().map(|f| (f.name, "returns", f.ret, f.span));
    for (name, is, ty, span) in globals.chain(locals).chain(rets) {
        let words = types.words(ty);
        if words > MAX_VALUE_WORDS {
            diagnostics.emit(Diagnostic::error(
                Code::ValueTooLong,
                format!(
                    "`{}` {is} a `{}`, which is {words} words",
                    interner.get(name),
                    types.display(ty)
                ),
                span,
                format!("more than {MAX_VALUE_WORDS} words"),
            ));
        }
    }
}

struct Checker<'a> {
    /// Every function's signature. The one being checked has its locals and body taken out.
    fns: &'a IndexVec<FnId, Function>,
    /// Each function's parameters' names and types.
    params: &'a IndexVec<FnId, Vec<(Symbol, TyId)>>,
    /// The `const`s checked so far: all of them once functions are checked.
    consts: &'a IndexVec<ConstDefId, ConstDef>,
    /// Each module-level `var`'s name and type.
    globals: &'a IndexVec<GlobalId, (Symbol, TyId)>,
    interner: &'a Interner,
    types: &'a mut Types,
    diagnostics: &'a mut Diagnostics,
    f: FnId,
    locals: &'a mut IndexVec<LocalId, Local>,
}

/// Where a value goes, for the errors that say it doesn't fit there.
#[derive(Debug, Clone, Copy)]
enum Place {
    /// `let a: T = …`.
    Let(Symbol),
    /// `const A: T = …`.
    Const(Symbol),
    /// `a = …`.
    Assign(Symbol),
    /// `return …` in a sub.
    Return(FnId),
    /// An argument.
    Param { callee: FnId, name: Symbol },
    /// One of `clamp`'s ends, `lo` or `hi`.
    ClampEnd(&'static str),
    /// An arm of a `match` that gives a value. `first` is the index of the arm whose type the
    /// others take: the first that isn't a literal.
    MatchArm { first: usize },
    /// A field of a record literal, or `a.f = …`.
    Field { record: RecordId, field: FieldIdx },
    /// The value of a `Some` that goes in a place of this `Option` type.
    Payload(TyId),
    /// A component of a `vec` of this type: `v[0] = …`.
    Component(TyId),
    /// A value of an exit of the state being checked: `exit name(value: …)`.
    ExitValue { exit: Symbol, name: Symbol },
    /// A field in a job's or a task's header: `job ROD(priority: …)`.
    Header { owner: Symbol, field: Field },
    /// When `$core::arm` arms its task for: `$core::arm(T, at: …)`.
    ArmAt,
}

/// What a literal takes its type from (semantics 2.3), a quotient its scale (3.1), and `None`
/// its type.
#[derive(Debug, Clone, Copy)]
enum Hint {
    /// Nothing: a whole literal is an `int`, and a fraction is an error.
    None,
    /// The type of the place it goes, or of the other operand.
    Num(Num),
    /// An operand of `*` or `/`: a literal gets the smallest `sp` that holds it.
    Factor,
    /// A place whose type had an error: a literal takes the smallest `sp` that holds it, as for
    /// [`Hint::Factor`], and a `None` is not reported again.
    Error,
    /// The `Option` type of the place it goes: what `None` is, and `Some`'s value converts to.
    Option(TyId),
}

impl Hint {
    /// The hint for an operand of arithmetic, which forgets ranges (semantics 2.5): a literal in
    /// `a + 1` takes `a`'s type without its range.
    fn base(self) -> Hint {
        match self {
            Hint::Num(num) => Hint::Num(num.base()),
            hint => hint,
        }
    }
}

impl Checker<'_> {
    fn error(&mut self, diagnostic: Diagnostic) -> ErrorReported {
        self.diagnostics.emit(diagnostic)
    }

    /// Proof of the error behind a type that failed to resolve.
    fn reported(&self) -> ErrorReported {
        self.diagnostics
            .error_reported()
            .expect("a type that failed to resolve was reported")
    }

    fn name(&self, symbol: Symbol) -> &str {
        self.interner.get(symbol)
    }

    fn block(&mut self, block: Block) -> Block {
        Block {
            stmts: block.stmts.into_iter().map(|s| self.stmt(s)).collect(),
            end: block.end,
        }
    }

    fn stmt(&mut self, stmt: Stmt) -> Stmt {
        let span = stmt.span;
        let kind = match stmt.kind {
            StmtKind::Let { local, init } => {
                let ty = self.locals[local].ty;
                let init = if ty == TyId::UNKNOWN {
                    let init = self.value(init, Hint::None);
                    self.locals[local].ty = init.ty;
                    init
                } else {
                    let init = self.value(init, self.hint(ty));
                    self.coerce(init, ty, Place::Let(self.locals[local].name))
                };
                if self.locals[local].kind == LocalKind::Var && self.locals[local].ty.is_handle() {
                    self.error(handle_held(self.locals[local].span, "a `var`", self.locals[local].ty));
                }
                StmtKind::Let { local, init }
            }
            StmtKind::Assign { target, value } => {
                let target = self.value(target, Hint::None);
                let place = match &target.kind {
                    ExprKind::Local(l) => Some(Place::Assign(self.locals[*l].name)),
                    ExprKind::Global(g) => Some(Place::Assign(self.globals[*g].0)),
                    ExprKind::Field { base, field } => match self.types.get(base.ty) {
                        Ty::Record(record) => Some(Place::Field { record, field: *field }),
                        _ => unreachable!("a field is of a record"),
                    },
                    ExprKind::Component { base, .. } => Some(Place::Component(base.ty)),
                    // An error, already reported.
                    _ => None,
                };
                let mut root = &target;
                while let ExprKind::Field { base, .. } | ExprKind::Component { base, .. } = &root.kind {
                    root = base;
                }
                if let ExprKind::Global(g) = root.kind
                    && !std::ptr::eq(root, &target)
                {
                    let name = self.interner.get(self.globals[g].0);
                    let reported = self.error(
                        Diagnostic::error(
                            Code::BadAssignTarget,
                            format!("a module-level `var` is assigned whole: `{name}` has no parts to assign"),
                            target.span,
                            "a part of a module-level `var`",
                        )
                        .with_help(format!("assign `{name}` a new value, built from its old one")),
                    );
                    return Stmt {
                        kind: StmtKind::Expr(error_expr(reported, target.span)),
                        span,
                    };
                }
                let value = self.value(value, self.hint(target.ty));
                let value = match place {
                    Some(place) => self.coerce(value, target.ty, place),
                    None => value,
                };
                StmtKind::Assign { target, value }
            }
            StmtKind::Expr(e) => StmtKind::Expr(self.expr(e, Hint::None)),
            StmtKind::If { cond, then, else_ } => StmtKind::If {
                cond: self.condition(cond),
                then: self.block(then),
                else_: else_.map(|b| self.block(b)),
            },
            StmtKind::For { local, lo, hi, body } => StmtKind::For {
                local,
                lo,
                hi,
                body: self.block(body),
            },
            StmtKind::While {
                cond,
                bound,
                body,
                else_,
            } => StmtKind::While {
                cond: self.condition(cond),
                bound,
                body: self.block(body),
                else_: else_.map(|b| self.block(b)),
            },
            StmtKind::Match { scrutinee, arms } => {
                let scrutinee = self.value(scrutinee, Hint::None);
                let patterns: Vec<_> = arms.iter().map(|a| a.pattern).collect();
                let covered = self.patterns(&scrutinee, &patterns);
                let arms: Vec<_> = arms
                    .into_iter()
                    .map(|arm| Arm {
                        body: self.block(arm.body),
                        ..arm
                    })
                    .collect();
                match covered {
                    Ok(()) => StmtKind::Match { scrutinee, arms },
                    Err(reported) => StmtKind::Expr(error_expr(reported, span)),
                }
            }
            StmtKind::Return(value) => StmtKind::Return(self.return_value(value, span)),
            StmtKind::Goto {
                state,
                args,
                else_,
                then,
            } => {
                let args = self.args(state, args);
                let else_ = else_.map(|b| self.block(b));
                match args {
                    Ok(args) => StmtKind::Goto {
                        state,
                        args,
                        else_,
                        then,
                    },
                    Err(reported) => StmtKind::Expr(error_expr(reported, span)),
                }
            }
            StmtKind::Exit { exit, args } => match self.exit_values(exit, args) {
                Ok(args) => StmtKind::Exit { exit, args },
                Err(reported) => StmtKind::Expr(error_expr(reported, span)),
            },
            kind @ (StmtKind::Done | StmtKind::GotoRuntime { .. } | StmtKind::GotoTest(_) | StmtKind::Asm { .. }) => kind,
        };
        Stmt { kind, span }
    }

    /// The value a sub returns, which must match its return type. `resolve` has already reported
    /// a `return` in a state.
    fn return_value(&mut self, value: Option<Expr>, span: Span) -> Option<Expr> {
        let f = &self.fns[self.f];
        let (name, ret) = (self.name(f.name).to_string(), f.ret);
        match (value, ret == TyId::UNIT) {
            (Some(v), true) => {
                let v = self.value(v, Hint::None);
                let ty = self.types.display(v.ty);
                self.error(
                    Diagnostic::error(
                        Code::UnexpectedReturnValue,
                        format!("`{name}` doesn't return a value"),
                        v.span,
                        "this value has nowhere to go",
                    )
                    .with_help(format!("declare the return type: `sub {name}(…) -> {ty}`")),
                );
                Some(v)
            }
            (None, false) => {
                self.error(Diagnostic::error(
                    Code::MissingReturnValue,
                    format!("`{name}` must return a value"),
                    span,
                    "returns nothing",
                ));
                None
            }
            (Some(v), false) => {
                let v = self.value(v, self.hint(ret));
                Some(self.coerce(v, ret, Place::Return(self.f)))
            }
            (None, true) => None,
        }
    }

    /// A state's `requires`: a condition. One that is false whatever the arguments, as far as
    /// folding its constants shows, is a warning (W0006): no `goto` can enter the state.
    fn requires(&mut self, e: Expr) -> Expr {
        let cond = self.condition(e);
        if const_bool(&cond) == Some(false) {
            let name = self.interner.get(self.fns[self.f].name).to_string();
            self.diagnostics.warn(
                Diagnostic::warning(
                    Code::RequiresNeverHolds,
                    format!("`{name}` can never be entered: its `requires` is always false"),
                    cond.span,
                    "never holds",
                )
                .with_note("every `goto` into the state takes its `else`, and a plain `goto` is an error"),
            );
        }
        cond
    }

    /// A condition, which must be a `bool`.
    fn condition(&mut self, e: Expr) -> Expr {
        let cond = self.value(e, Hint::None);
        self.expect(cond, TyId::BOOL, "a condition must be a `bool`".to_string())
    }

    /// What a literal or a quotient in an expression whose place has type `ty` takes its type
    /// from.
    fn hint(&self, ty: TyId) -> Hint {
        // A place whose type had an error takes any literal, which is then not reported again.
        if ty == TyId::ERROR {
            return Hint::Error;
        }
        match self.types.get(ty) {
            Ty::Num(n) => Hint::Num(n),
            Ty::Option(_) => Hint::Option(ty),
            // A literal component takes the type of the components, and a row's of the rows'.
            Ty::Vec(c) | Ty::Mat(c) => self.hint(c),
            _ => Hint::None,
        }
    }

    /// "field `f` of `R`", for a message.
    fn field_name(&self, record: RecordId, field: FieldIdx) -> String {
        let def = self.types.record_def(record);
        format!("field `{}` of `{}`", self.name(def.fields[field].name), self.name(def.name))
    }

    /// The arm of a `match` whose type the others take, for a message.
    fn first_arm(first: usize) -> &'static str {
        if first == 0 {
            "the first arm of this `match`"
        } else {
            "the first arm of this `match` that isn't a literal"
        }
    }

    /// What `place` is declared, for a note: "`a` is declared `sp<B9, m/s>`".
    fn declared(&self, place: Place, ty: TyId) -> String {
        let ty = self.types.display(ty);
        match place {
            Place::Let(name) | Place::Const(name) => format!("`{}` is declared `{ty}`", self.name(name)),
            Place::Assign(name) => format!("`{}` is a `{ty}`", self.name(name)),
            Place::Return(f) => format!("`{}` returns `{ty}`", self.name(self.fns[f].name)),
            Place::Param { callee, name } => {
                format!(
                    "parameter `{}` of `{}` is `{ty}`",
                    self.name(name),
                    self.name(self.fns[callee].name)
                )
            }
            Place::ClampEnd(which) => format!("`clamp`'s `{which}` converts to its value's type, `{ty}`"),
            Place::MatchArm { first } => format!("{} is `{ty}`", Self::first_arm(first)),
            Place::Field { record, field } => format!("{} is `{ty}`", self.field_name(record, field)),
            Place::Payload(option) => format!("`{}` holds `{ty}`", self.types.display(option)),
            Place::Component(vec) => format!("a component of `{}` is `{ty}`", self.types.display(vec)),
            Place::ExitValue { exit, name } => format!("value `{}` of exit `{}` is `{ty}`", self.name(name), self.name(exit)),
            Place::Header { owner, field } => format!("`{}`'s `{}` is `{ty}`", self.name(owner), field.name()),
            Place::ArmAt => format!("`$core::arm`'s `at` is `{ty}`"),
        }
    }

    /// What unit `place` has, for a message: "`a` is declared in `m/s`".
    fn place_unit(&self, place: Place, unit: Unit) -> String {
        let (is_in, has) = if unit.is_none() {
            ("has no unit".to_string(), "with no unit".to_string())
        } else {
            (format!("is in `{unit}`"), format!("in `{unit}`"))
        };
        match place {
            Place::Let(name) | Place::Const(name) => format!("`{}` is declared {has}", self.name(name)),
            Place::Assign(name) => format!("`{}` {is_in}", self.name(name)),
            Place::Return(f) if unit.is_none() => format!("`{}` returns a plain number", self.name(self.fns[f].name)),
            Place::Return(f) => format!("`{}` returns a value in `{unit}`", self.name(self.fns[f].name)),
            Place::Param { callee, name } => {
                format!(
                    "parameter `{}` of `{}` {is_in}",
                    self.name(name),
                    self.name(self.fns[callee].name)
                )
            }
            Place::ClampEnd(_) => format!("`clamp`'s value {is_in}"),
            Place::MatchArm { first } => format!("{} {is_in}", Self::first_arm(first)),
            Place::Field { record, field } => format!("{} {is_in}", self.field_name(record, field)),
            Place::Payload(option) => format!("the value of `{}` {is_in}", self.types.display(option)),
            Place::Component(vec) => format!("the components of `{}` are {has}", self.types.display(vec)),
            Place::ExitValue { exit, name } => format!("value `{}` of exit `{}` {is_in}", self.name(name), self.name(exit)),
            Place::Header { owner, field } => format!("`{}`'s `{}` {is_in}", self.name(owner), field.name()),
            Place::ArmAt => format!("`$core::arm`'s `at` {is_in}"),
        }
    }

    /// `e`, converted to `want` if that's implicit (semantics 2.4): a number widens to a type that
    /// holds its range, in the same unit. Otherwise the error says how to convert it, or that it's
    /// the wrong type.
    fn coerce(&mut self, e: Expr, want: TyId, place: Place) -> Expr {
        // A `vec` widens as its components do.
        let (Some((from, from_vec)), Some((to, to_vec))) = (self.lanes(e.ty), self.lanes(want)) else {
            let label = self.declared(place, want);
            return self.expect(e, want, label);
        };
        if from_vec != to_vec {
            let label = self.declared(place, want);
            return self.expect(e, want, label);
        }
        if from == to {
            return e;
        }
        if from.unit != to.unit {
            let what = self
                .describe(&e)
                .map_or_else(|| "this value".to_string(), |text| format!("`{text}`"));
            let has = if from.unit.is_none() {
                "has no unit".to_string()
            } else {
                format!("is in `{}`", from.unit)
            };
            let got = self.types.display(e.ty);
            let d = Diagnostic::error(
                Code::UnitMismatch,
                format!("{what} {has}, but {}", self.place_unit(place, to.unit)),
                e.span,
                format!("this is `{got}`"),
            )
            .with_note(self.declared(place, want));
            let d = self.unit_advice(d, &e, from.unit, to.unit, want);
            let reported = self.error(d);
            return error_expr(reported, e.span);
        }
        if to.holds(from) {
            return widen(e, want);
        }
        let (want_name, got_name) = (self.types.display(want), self.types.display(e.ty));
        let help = match to.range {
            // `as` takes a type's name, and a ranged one has a name only when a `type` gives it.
            Some(_) if to.repr.holds(from.repr) => {
                let (lo, hi) = to.bounds();
                format!(
                    "bound it with `clamp(…, lo: {}, hi: {})`, or check it with `as` and the name its `type` gives it",
                    exact(lo),
                    exact(hi)
                )
            }
            _ => format!("convert it with `as {want_name}`, which checks that the value fits"),
        };
        let reported = self.error(
            Diagnostic::error(
                Code::NoImplicitConversion,
                format!("`{got_name}` doesn't implicitly convert to `{want_name}`"),
                e.span,
                format!("this is `{got_name}`"),
            )
            .with_note(self.declared(place, want))
            .with_note(format!("`{want_name}` doesn't hold every value of `{got_name}`"))
            .with_help(help),
        );
        error_expr(reported, e.span)
    }

    /// `e`, if it has type `want`. Otherwise reports the mismatch, with `label` saying why `want`
    /// was expected, and gives an error expression. An expression that already failed is passed
    /// through, so one mistake isn't reported twice.
    fn expect(&mut self, e: Expr, want: TyId, label: String) -> Expr {
        if e.ty == want || e.ty == TyId::ERROR || want == TyId::ERROR {
            return e;
        }
        let (want_name, got_name) = (self.types.display(want), self.types.display(e.ty));
        let d = Diagnostic::error(
            Code::TypeMismatch,
            format!("expected `{want_name}`, found `{got_name}`"),
            e.span,
            format!("this is `{got_name}`"),
        )
        .with_note(label);
        // An `Option` isn't made implicitly: say how, when the value would be its payload.
        let d = match self.types.get(want) {
            Ty::Option(payload)
                if payload == e.ty || matches!((self.types.get(payload), self.types.get(e.ty)), (Ty::Num(_), Ty::Num(_))) =>
            {
                d.with_help("write `Some(…)` for an `Option` that holds it")
            }
            _ => d,
        };
        let reported = self.error(d);
        error_expr(reported, e.span)
    }

    /// Checks an expression whose value is used: one with no value, such as a call to a sub that
    /// returns nothing, is an error here.
    fn value(&mut self, e: Expr, hint: Hint) -> Expr {
        let value = self.expr(e, hint);
        if value.ty != TyId::UNIT {
            return value;
        }
        let d = match &value.kind {
            ExprKind::Call { callee, .. } => {
                let callee = &self.fns[*callee];
                Diagnostic::error(
                    Code::NoValue,
                    format!("`{}` doesn't return a value, but its result is used", self.name(callee.name)),
                    value.span,
                    "used as a value here",
                )
                .with_secondary(callee.span, "declared with no return type here")
            }
            _ => Diagnostic::error(
                Code::NoValue,
                "this has no value, but it's used as one",
                value.span,
                "used as a value here",
            ),
        };
        error_expr(self.error(d), value.span)
    }

    /// Checks an expression, and that its value fits in [`MAX_VALUE_WORDS`] (E0136): the MIR
    /// keeps every value in a slot, an unnamed one too. A read of a `var`, local or parameter
    /// and a call are left to `check_sizes`, which reports where each is declared, and so is a
    /// `None`, which takes the size of the place it goes to.
    fn expr(&mut self, e: Expr, hint: Hint) -> Expr {
        let e = self.expr_of(e, hint);
        let words = self.types.words(e.ty);
        let named = matches!(
            e.kind,
            ExprKind::Local(_) | ExprKind::Global(_) | ExprKind::Call { .. } | ExprKind::None
        );
        if words > MAX_VALUE_WORDS && !named {
            let d = Diagnostic::error(
                Code::ValueTooLong,
                format!("this is a `{}`, which is {words} words", self.types.display(e.ty)),
                e.span,
                format!("more than {MAX_VALUE_WORDS} words"),
            );
            return error_expr(self.error(d), e.span);
        }
        e
    }

    fn expr_of(&mut self, e: Expr, hint: Hint) -> Expr {
        let span = e.span;
        match e.kind {
            ExprKind::Literal(literal) => self.literal(literal, span, hint),
            ExprKind::Bool(b) => self.typed(ExprKind::Bool(b), TyId::BOOL, span),
            ExprKind::Const(c) => {
                let value = &self.consts[c].value;
                let kind = match value.kind {
                    ExprKind::Num(n) => ExprKind::Num(n),
                    ExprKind::Bool(b) => ExprKind::Bool(b),
                    ExprKind::Error(reported) => ExprKind::Error(reported),
                    _ => unreachable!("a `const`'s value is folded"),
                };
                Expr {
                    kind,
                    ty: value.ty,
                    span,
                }
            }
            ExprKind::Local(l) => {
                let ty = self.locals[l].ty;
                self.typed(ExprKind::Local(l), ty, span)
            }
            ExprKind::Global(g) => self.typed(ExprKind::Global(g), self.globals[g].1, span),
            ExprKind::Call { callee, args } => self.call(callee, args, span),
            ExprKind::Unary { op: UnOp::Unit, operand } => {
                let operand = self.value(*operand, Hint::Factor);
                self.unit(operand, span)
            }
            ExprKind::Unary {
                op: UnOp::Transpose,
                operand,
            } => {
                let operand = self.value(*operand, Hint::None);
                self.transpose(operand, span)
            }
            ExprKind::Unary {
                op: op @ (UnOp::Sin | UnOp::Cos),
                operand,
            } => {
                let operand = self.value(*operand, Hint::Num(angle()));
                self.trig(op, operand, span)
            }
            ExprKind::Unary {
                op: op @ (UnOp::Neg | UnOp::Abs),
                operand,
            } => {
                let operand = self.value(*operand, hint.base());
                self.number_op(op, operand, span)
            }
            ExprKind::Unary { op: UnOp::Not, operand } => {
                let operand = self.value(*operand, Hint::None);
                let operand = self.expect(operand, TyId::BOOL, "`not` works on `bool`".to_string());
                if let ExprKind::Error(reported) = operand.kind {
                    return error_expr(reported, span);
                }
                let operand = Box::new(operand);
                self.typed(ExprKind::Unary { op: UnOp::Not, operand }, TyId::BOOL, span)
            }
            ExprKind::Binary { op, mode, lhs, rhs } => self.sum(op, mode, *lhs, *rhs, span, hint.base()),
            ExprKind::Mul { lhs, rhs } => self.product(*lhs, *rhs, span),
            ExprKind::VecProduct { op, lhs, rhs } => self.vec_product(op, *lhs, *rhs, span),
            ExprKind::Div { lhs, rhs, guard } => self.quotient(*lhs, *rhs, guard, span, hint.base()),
            ExprKind::Compare { op, lhs, rhs } => {
                if let Some(none) = [&lhs, &rhs].into_iter().find(|side| matches!(side.kind, ExprKind::None)) {
                    return error_expr(self.no_option_compare(op, none.span), span);
                }
                let (lhs, rhs) = self.operands(*lhs, *rhs, Hint::None);
                self.compare(op, lhs, rhs, span)
            }
            ExprKind::Logic { op, lhs, rhs } => self.logic(op, *lhs, *rhs, span),
            ExprKind::As { operand, to, guard } => self.cast(*operand, to, guard, span),
            ExprKind::SaturateProduct(product) => match hint {
                Hint::Num(num) => {
                    // A `vec`'s place hints its components' type: a `vec` product goes into a
                    // `vec` of them.
                    let product = self.value(*product, Hint::Factor);
                    let vector = self.lanes(product.ty).is_some_and(|(_, vector)| vector);
                    let to = self.lanes_ty(num, vector);
                    self.convert_to(product, to, Guard::Saturate, false, span)
                }
                _ => {
                    let reported = self.error(
                        Diagnostic::error(
                            Code::NothingToHandle,
                            "`saturate` has no type to saturate this product into",
                            span,
                            "a product can't fail, only its conversion into a place",
                        )
                        .with_help("put it where a number type is wanted, as in `let x: T = saturate(a * b)`, or write `saturate((a * b) as T)`"),
                    );
                    error_expr(reported, span)
                }
            },
            ExprKind::SetRaw { slot, value } => self.set_raw(slot, *value, span),
            ExprKind::Alarm(code) => self.typed(ExprKind::Alarm(code), TyId::UNIT, span),
            ExprKind::Now => {
                let time = self.types.time();
                self.typed(ExprKind::Now, time, span)
            }
            ExprKind::Job(job) => self.typed(ExprKind::Job(job), TyId::JOB, span),
            ExprKind::Task(task) => self.typed(ExprKind::Task(task), TyId::TASK, span),
            ExprKind::Program(program) => self.typed(ExprKind::Program(program), TyId::PROGRAM, span),
            ExprKind::Request { request, target } => {
                let target = self.value(*target, Hint::None);
                let handle = request.handle();
                let takes = match handle {
                    TyId::TASK => "a task",
                    TyId::PROGRAM => "a program",
                    _ => "a job",
                };
                let target = self.expect(target, handle, format!("`{}` takes {takes}", request.written()));
                if let ExprKind::Error(reported) = target.kind {
                    return error_expr(reported, span);
                }
                let target = Box::new(target);
                self.typed(ExprKind::Request { request, target }, TyId::UNIT, span)
            }
            ExprKind::Arm { task, at } => {
                let task = self.value(*task, Hint::None);
                let task = self.expect(task, TyId::TASK, "`$core::arm` takes a task".to_string());
                let time = self.types.time();
                let at = self.value(*at, self.hint(time));
                let at = self.coerce(at, time, Place::ArmAt);
                for e in [&task, &at] {
                    if let ExprKind::Error(reported) = e.kind {
                        return error_expr(reported, span);
                    }
                }
                let (task, at) = (Box::new(task), Box::new(at));
                self.typed(ExprKind::Arm { task, at }, TyId::UNIT, span)
            }
            ExprKind::Check { cond, code } => {
                let cond = self.condition(*cond);
                if let ExprKind::Error(reported) = cond.kind {
                    return error_expr(reported, span);
                }
                let cond = Box::new(cond);
                self.typed(ExprKind::Check { cond, code }, TyId::UNIT, span)
            }
            ExprKind::Clamp { value, lo, hi } => self.clamp(*value, *lo, *hi, span, hint),
            ExprKind::Variant { of, variant } => {
                let ty = self.types.intern(Ty::Enum(of));
                self.typed(ExprKind::Variant { of, variant }, ty, span)
            }
            ExprKind::Match { scrutinee, arms } => self.match_value(*scrutinee, arms, span, hint),
            ExprKind::FieldName {
                base,
                name,
                span: name_span,
            } => self.field(*base, name, name_span, span),
            ExprKind::Record { of, fields } => self.record(of, fields, span),
            ExprKind::Some(value) => self.some(*value, span, hint),
            ExprKind::None => self.none(span, hint),
            ExprKind::Index { base, index } => self.index(*base, *index, span),
            ExprKind::Vector(components) => self.vector(*components, span, hint),
            ExprKind::Field { .. } => unreachable!("only typeck finds fields"),
            ExprKind::Component { .. } => unreachable!("only typeck finds components"),
            ExprKind::Error(reported) => error_expr(reported, span),
            ExprKind::Num(_) | ExprKind::Convert { .. } => unreachable!("only typeck makes numbers and conversions"),
        }
    }

    /// `base.name`: the field `name` of the record `base` is.
    fn field(&mut self, base: Expr, name: Symbol, name_span: Span, span: Span) -> Expr {
        let base = self.value(base, Hint::None);
        if let ExprKind::Error(reported) = base.kind {
            return error_expr(reported, span);
        }
        let Ty::Record(record) = self.types.get(base.ty) else {
            let d = Diagnostic::error(
                Code::NotARecord,
                format!("`{}` has no fields", self.types.display(base.ty)),
                name_span,
                "no such field",
            )
            .with_secondary(base.span, format!("this is `{}`", self.types.display(base.ty)));
            return error_expr(self.error(d), span);
        };
        let def = self.types.record_def(record);
        let Some(field) = def.field(name) else {
            let d = Diagnostic::error(
                Code::UnknownField,
                format!("`{}` has no field `{}`", self.name(def.name), self.name(name)),
                name_span,
                "no such field",
            );
            return error_expr(self.error(d), span);
        };
        let ty = def.fields[field].ty;
        let base = Box::new(base);
        self.typed(ExprKind::Field { base, field }, ty, span)
    }

    /// `R { f: e, … }`: each value converts to its field's type.
    /// `Some(e)`: an `Option` of the place's type, if it has one, which `e` converts to, or else
    /// of `e`'s.
    fn some(&mut self, value: Expr, span: Span, hint: Hint) -> Expr {
        let (value, ty) = if let Hint::Option(option) = hint {
            let Ty::Option(payload) = self.types.get(option) else {
                unreachable!("an `Option` hint is an `Option`")
            };
            let value = self.value(value, self.hint(payload));
            (self.coerce(value, payload, Place::Payload(option)), option)
        } else {
            let value = self.value(value, Hint::None);
            let ty = if value.ty == TyId::ERROR {
                TyId::ERROR
            } else {
                self.types.intern(Ty::Option(value.ty))
            };
            (value, ty)
        };
        if value.ty.is_handle() {
            return error_expr(self.error(handle_held(value.span, "an `Option`'s payload", value.ty)), span);
        }
        if let ExprKind::Error(reported) = value.kind {
            return error_expr(reported, span);
        }
        self.typed(ExprKind::Some(Box::new(value)), ty, span)
    }

    /// `None`, which takes its type from its place: nothing else says what it's an `Option` of.
    fn none(&mut self, span: Span, hint: Hint) -> Expr {
        if let Hint::Option(option) = hint {
            return self.typed(ExprKind::None, option, span);
        }
        if matches!(hint, Hint::Error) {
            return error_expr(self.reported(), span);
        }
        let reported = self.error(
            Diagnostic::error(
                Code::UntypedNone,
                "`None` needs a type from its place",
                span,
                "nothing says what this is an `Option` of",
            )
            .with_help("put it where an `Option` goes, as in `let a: Option<Rate> = None;`"),
        );
        error_expr(reported, span)
    }

    fn record(&mut self, of: RecordId, fields: Vec<FieldValue>, span: Span) -> Expr {
        let fields: Vec<FieldValue> = fields
            .into_iter()
            .map(|FieldValue { field, value }| {
                let ty = self.types.record_def(of).fields[field].ty;
                let value = self.value(value, self.hint(ty));
                let value = self.coerce(value, ty, Place::Field { record: of, field });
                FieldValue { field, value }
            })
            .collect();
        if let Some(reported) = fields.iter().find_map(|f| match f.value.kind {
            ExprKind::Error(reported) => Some(reported),
            _ => None,
        }) {
            return error_expr(reported, span);
        }
        let ty = self.types.intern(Ty::Record(of));
        self.typed(ExprKind::Record { of, fields }, ty, span)
    }

    /// `v[k]`: component `k` of the `vec` `v`, or row `k` of the `mat`. `k` is a constant for now: an index in a variable
    /// needs a type that says it's in 0..2, which ranged types bring.
    fn index(&mut self, base: Expr, index: Expr, span: Span) -> Expr {
        let base = self.value(base, Hint::None);
        let int = Num::plain(arith::Ty::INT);
        let index = self.value(index, Hint::Num(int));
        let index = self.fold(index);
        for side in [&base, &index] {
            if let ExprKind::Error(reported) = side.kind {
                return error_expr(reported, span);
            }
        }
        let Some(component_ty) = self.types.components(base.ty) else {
            let ty = self.types.display(base.ty);
            let d = Diagnostic::error(
                Code::NotAVec,
                format!("`{ty}` has no components to index"),
                index.span,
                "indexed here",
            )
            .with_secondary(base.span, format!("this is `{ty}`"))
            .with_note("only a `vec` or a `mat` is indexed");
            return error_expr(self.error(d), span);
        };
        let component = match index.kind {
            ExprKind::Num(k) if index.ty == TyId::INT => Component::new(i64::from(k.units())),
            _ => None,
        };
        let Some(component) = component else {
            let label = if matches!(index.kind, ExprKind::Num(_)) {
                "not 0, 1 or 2"
            } else {
                "not a constant"
            };
            let d = Diagnostic::error(
                Code::BadVecIndex,
                "a `vec`'s index is a constant 0, 1 or 2",
                index.span,
                label,
            )
            .with_note("an index that varies needs a type that keeps it in 0..2, which isn't supported yet");
            return error_expr(self.error(d), span);
        };
        Expr {
            kind: ExprKind::Component {
                base: Box::new(base),
                component,
            },
            ty: component_ty,
            span,
        }
    }

    /// `[x, y, z]`: a `vec` of the components' common type, in their one unit. A literal component
    /// takes its type from the place, or else from the first component that isn't a literal.
    fn vector(&mut self, components: [Expr; 3], span: Span, hint: Hint) -> Expr {
        let mut hint = match hint {
            Hint::Num(_) | Hint::Factor | Hint::Error => hint,
            Hint::None | Hint::Option(_) => Hint::None,
        };
        let (literals, others): (Vec<_>, Vec<_>) = components
            .into_iter()
            .enumerate()
            .partition(|(_, c)| matches!(c.kind, ExprKind::Literal(_)));
        let mut checked = Vec::with_capacity(3);
        for (i, c) in others {
            let c = self.value(c, hint);
            if let (Hint::None, Some(num)) = (hint, self.types.get(c.ty).number()) {
                hint = Hint::Num(num.base());
            }
            checked.push((i, c));
        }
        for (i, c) in literals {
            checked.push((i, self.value(c, hint)));
        }
        checked.sort_by_key(|&(i, _)| i);
        let components: Vec<Expr> = checked.into_iter().map(|(_, c)| c).collect();
        if components.iter().any(|c| matches!(self.types.get(c.ty), Ty::Vec(_))) {
            return self.matrix(components, span);
        }
        let mut nums = Vec::with_capacity(3);
        for c in &components {
            match self.operand_num(c, || "a `vec`'s components are numbers".to_string()) {
                Ok(num) => nums.push(num),
                Err(reported) => return error_expr(reported, span),
            }
        }
        if let Some(i) = (1..3).find(|&i| nums[i].unit != nums[0].unit) {
            let message = format!(
                "a `vec`'s components are in one unit, not {} and {}",
                unit_name(nums[0].unit),
                unit_name(nums[i].unit)
            );
            let reported = self.unit_mismatch(message, &components[0], &components[i], span);
            return error_expr(reported, span);
        }
        let repr = nums
            .iter()
            .map(|n| n.repr)
            .reduce(arith::Ty::common)
            .expect("three components");
        let component_ty = self.types.number(Num::new(repr, nums[0].unit));
        let components: Box<[Expr; 3]> = components
            .into_iter()
            .map(|c| widen(c, component_ty))
            .collect::<Box<[Expr]>>()
            .try_into()
            .unwrap_or_else(|_| unreachable!("three components"));
        let ty = self.types.intern(Ty::Vec(component_ty));
        Expr {
            kind: ExprKind::Vector(components),
            ty,
            span,
        }
    }

    /// `[r0, r1, r2]` of three `vec<dp>`s: a `mat` of the rows, all of one type.
    fn matrix(&mut self, rows: Vec<Expr>, span: Span) -> Expr {
        if let Some(reported) = rows.iter().find_map(|r| match r.kind {
            ExprKind::Error(reported) => Some(reported),
            _ => None,
        }) {
            return error_expr(reported, span);
        }
        let row_ty = rows[0].ty;
        let dp_vec = |r: &Expr| {
            matches!(self.types.get(r.ty), Ty::Vec(_))
                && matches!(self.types.lane_num(r.ty), Some(t) if t.precision == Precision::Double)
        };
        let not_dp = rows.iter().find(|r| !dp_vec(r));
        let bad = not_dp.or_else(|| rows.iter().find(|r| r.ty != row_ty));
        if let Some(bad) = bad {
            let (want, got) = (self.types.display(row_ty), self.types.display(bad.ty));
            let d = if not_dp.is_none() {
                Diagnostic::error(
                    Code::TypeMismatch,
                    format!("a `mat`'s rows are of one type, not `{want}` and `{got}`"),
                    bad.span,
                    format!("this is `{got}`"),
                )
                .with_secondary(rows[0].span, format!("this is `{want}`"))
            } else {
                Diagnostic::error(
                    Code::TypeMismatch,
                    format!("a `mat`'s rows are `vec<dp>`s, not `{got}`"),
                    bad.span,
                    format!("this is `{got}`"),
                )
            };
            return error_expr(self.error(d), span);
        }
        let rows: Box<[Expr; 3]> = rows
            .into_boxed_slice()
            .try_into()
            .unwrap_or_else(|_| unreachable!("three rows"));
        let ty = self.types.intern(Ty::Mat(row_ty));
        Expr {
            kind: ExprKind::Vector(rows),
            ty,
            span,
        }
    }

    /// A job's or a task's header value, checked as a `const`'s.
    fn header_value(&mut self, value: Expr, owner: Symbol, field: Field, ty: TyId) -> Expr {
        let value = self.value(value, self.hint(ty));
        let value = self.coerce(value, ty, Place::Header { owner, field });
        self.fold(value)
    }

    /// A `const`'s value, checked as a `let`'s would be and folded to a number or a `bool`.
    fn const_value(&mut self, value: Expr, name: Symbol, ty: TyId) -> Expr {
        let value = self.value(value, self.hint(ty));
        let value = self.coerce(value, ty, Place::Const(name));
        self.fold(value)
    }

    /// `e`, a `const`'s or a `var`'s checked value, with the minus and the widening done: one
    /// number, or for a `var` a record, `vec` or `Option` of them.
    fn fold(&self, e: Expr) -> Expr {
        let kind = match e.kind {
            ExprKind::Vector(components) => ExprKind::Vector(Box::new(components.map(|c| self.fold(c)))),
            ExprKind::Record { of, fields } => ExprKind::Record {
                of,
                fields: fields
                    .into_iter()
                    .map(|f| FieldValue {
                        value: self.fold(f.value),
                        ..f
                    })
                    .collect(),
            },
            ExprKind::Some(payload) => ExprKind::Some(Box::new(self.fold(*payload))),
            ExprKind::Unary { op: UnOp::Neg, operand } => match self.fold(*operand).kind {
                ExprKind::Num(n) => ExprKind::Num(-n),
                kind => kind,
            },
            ExprKind::Convert {
                operand,
                kind: Conversion::Widen,
            } => return self.widened(self.fold(*operand), e.ty),
            kind => kind,
        };
        Expr { kind, ..e }
    }

    /// `e`, folded, widened to `ty`: a number to its wider form, and a `vec` or `Some` part by
    /// part, so every number in it has the type its place in `ty` says.
    fn widened(&self, e: Expr, ty: TyId) -> Expr {
        let kind = match (e.kind, self.types.get(ty)) {
            (ExprKind::Num(n), Ty::Num(to)) => ExprKind::Num(n.widen(to.repr)),
            (ExprKind::Vector(components), Ty::Vec(lane) | Ty::Mat(lane)) => {
                ExprKind::Vector(Box::new(components.map(|c| self.widened(c, lane))))
            }
            (ExprKind::Some(payload), Ty::Option(of)) => ExprKind::Some(Box::new(self.widened(*payload, of))),
            (kind @ ExprKind::None, _) => kind,
            (kind, _) => {
                return Expr {
                    kind: ExprKind::Convert {
                        operand: Box::new(Expr { kind, ..e }),
                        kind: Conversion::Widen,
                    },
                    ty,
                    span: e.span,
                };
            }
        };
        Expr { kind, ty, span: e.span }
    }

    /// A `match` that gives a value. Every arm converts implicitly to the first arm's type
    /// (semantics 2.5), except that a literal arm takes its type from the others: the arms' type
    /// is the first arm's that isn't a literal, and a literal takes it as it would from the other
    /// operand of `+`. When every arm is a literal, they take their type from the place.
    fn match_value(&mut self, scrutinee: Expr, arms: Vec<Arm<Expr>>, span: Span, hint: Hint) -> Expr {
        let scrutinee = self.value(scrutinee, Hint::None);
        let patterns: Vec<_> = arms.iter().map(|a| a.pattern).collect();
        let covered = self.patterns(&scrutinee, &patterns);
        // `None` takes its type from the other arms, as a literal does.
        let is_literal = |e: &Expr| matches!(e.kind, ExprKind::Literal(_) | ExprKind::None);
        let (literals, others): (Vec<_>, Vec<_>) = arms.into_iter().enumerate().partition(|(_, a)| is_literal(&a.body));
        let mut checked: Vec<(usize, Arm<Expr>)> = others
            .into_iter()
            .map(|(i, a)| {
                let body = self.value(a.body, hint);
                (i, Arm { body, ..a })
            })
            .collect();
        let first = checked.first().map(|(i, a)| (*i, a.body.ty));
        let literal_hint = first.map_or(hint, |(_, ty)| self.hint(ty));
        for (i, a) in literals {
            let body = self.value(a.body, literal_hint);
            checked.push((i, Arm { body, ..a }));
        }
        checked.sort_by_key(|&(i, _)| i);
        let (first, ty) = first.unwrap_or((0, checked[0].1.body.ty));
        let arms: Vec<_> = checked
            .into_iter()
            .map(|(_, a)| Arm {
                body: self.coerce(a.body, ty, Place::MatchArm { first }),
                ..a
            })
            .collect();
        if let Err(reported) = covered {
            return error_expr(reported, span);
        }
        if let Some(reported) = arms.iter().find_map(|a| match a.body.kind {
            ExprKind::Error(reported) => Some(reported),
            _ => None,
        }) {
            return error_expr(reported, span);
        }
        let scrutinee = Box::new(scrutinee);
        Expr {
            kind: ExprKind::Match { scrutinee, arms },
            ty,
            span,
        }
    }

    /// Checks a `match`'s patterns against its scrutinee (semantics 4): that each can match its
    /// type, that each arm can be reached, and that together they match every value. It gives the
    /// names the patterns bind their types first: the scrutinee's payload, or `Error` if it has
    /// none, which is reported here.
    fn patterns(&mut self, scrutinee: &Expr, patterns: &[Pattern]) -> Result<(), ErrorReported> {
        let payload = match self.types.get(scrutinee.ty) {
            Ty::Option(payload) => payload,
            _ => TyId::ERROR,
        };
        for p in patterns {
            if let PatternKind::Some(Some(l)) = p.kind {
                self.locals[l].ty = payload;
            }
        }
        if let ExprKind::Error(reported) = scrutinee.kind {
            return Err(reported);
        }
        let ty = scrutinee.ty;
        let ty_name = self.types.display(ty).to_string();
        let mut result = Ok(());
        let mut fitting = true;
        let mut earlier = Vec::with_capacity(patterns.len());
        for p in patterns {
            let matches = match p.kind {
                PatternKind::Wild => None,
                PatternKind::Bool(_) => (ty != TyId::BOOL).then(|| "a `bool`".to_string()),
                PatternKind::Variant(of, _) => {
                    let other = self.types.intern(Ty::Enum(of));
                    (other != ty).then(|| format!("a `{}`", self.types.display(other)))
                }
                PatternKind::Some(_) | PatternKind::None => (payload == TyId::ERROR).then(|| "an `Option`".to_string()),
            };
            if let Some(other) = matches {
                let mut d = Diagnostic::error(
                    Code::BadPattern,
                    format!("this pattern can't match a `{ty_name}`"),
                    p.span,
                    format!("this matches {other}"),
                )
                .with_secondary(scrutinee.span, format!("this is a `{ty_name}`"));
                if self.types.get(ty).num().is_some() {
                    d = d.with_help("a number is matched only by `_`; compare it with `==` instead");
                }
                result = Err(self.error(d));
                fitting = false;
                continue;
            }
            if !pattern::reachable(self.types, self.interner, ty, &earlier, p.kind) {
                result = Err(self.error(
                    Diagnostic::error(
                        Code::UnreachableArm,
                        "this arm can't be reached",
                        p.span,
                        "the arms above match everything this would",
                    )
                    .with_help("remove the arm"),
                ));
            }
            earlier.push(p.kind);
        }
        let missing = pattern::uncovered(self.types, self.interner, ty, &earlier);
        if fitting && !missing.is_empty() {
            let d = if missing == ["_"] {
                Diagnostic::error(
                    Code::NonExhaustiveMatch,
                    format!("a `match` on a `{ty_name}` needs a `_` arm"),
                    scrutinee.span,
                    format!("a `{ty_name}` has too many values to list"),
                )
                .with_help("add `_ => …` for the values the other arms don't match")
            } else {
                let (all, any) = (list(&missing, "and"), list(&missing, "or"));
                let verb = if missing.len() == 1 { "isn't" } else { "aren't" };
                Diagnostic::error(
                    Code::NonExhaustiveMatch,
                    format!("this `match` isn't exhaustive: {all} {verb} covered"),
                    scrutinee.span,
                    format!("this `{ty_name}` can be {any}"),
                )
                .with_help("add an arm for each, or `_ => …` for the rest")
            };
            result = Err(self.error(d));
        }
        result
    }

    /// An expression of type `ty`. A local or a call whose type failed to resolve is an error
    /// expression, so everything that has type `Error` is `ExprKind::Error`.
    fn typed(&self, kind: ExprKind, ty: TyId, span: Span) -> Expr {
        if ty == TyId::ERROR {
            return error_expr(self.reported(), span);
        }
        Expr { kind, ty, span }
    }

    /// The number type of an operand, or the error that it isn't one. `label` says what needs a
    /// number.
    fn operand_num(&mut self, e: &Expr, label: impl FnOnce() -> String) -> Result<Num, ErrorReported> {
        if let ExprKind::Error(reported) = e.kind {
            return Err(reported);
        }
        match self.types.get(e.ty).number() {
            Some(ty) => Ok(ty),
            None => {
                let got = self.types.display(e.ty);
                Err(self.error(
                    Diagnostic::error(
                        Code::TypeMismatch,
                        format!("expected a number, found `{got}`"),
                        e.span,
                        format!("this is `{got}`"),
                    )
                    .with_note(label()),
                ))
            }
        }
    }

    /// The number type of `ty`, or of its components if it's a `vec`, and whether it is one:
    /// what arithmetic works on, component by component on a `vec`.
    fn lanes(&self, ty: TyId) -> Option<(Num, bool)> {
        match self.types.get(ty) {
            Ty::Num(n) => Some((n, false)),
            Ty::Vec(c) => self.types.get(c).number().map(|n| (n, true)),
            _ => None,
        }
    }

    /// The number type `num`, or a `vec` of it.
    fn lanes_ty(&mut self, num: Num, vector: bool) -> TyId {
        let ty = self.types.number(num);
        if vector { self.types.intern(Ty::Vec(ty)) } else { ty }
    }

    /// The type of an operand of arithmetic, a number or a `vec`, or the error that it's neither.
    fn operand_lanes(&mut self, e: &Expr, symbol: &str) -> Result<(Num, bool), ErrorReported> {
        if let ExprKind::Error(reported) = e.kind {
            return Err(reported);
        }
        match self.lanes(e.ty) {
            Some(lanes) => Ok(lanes),
            None => {
                let got = self.types.display(e.ty);
                Err(self.error(
                    Diagnostic::error(
                        Code::TypeMismatch,
                        format!("expected a number, found `{got}`"),
                        e.span,
                        format!("this is `{got}`"),
                    )
                    .with_note(format!("`{symbol}` works on numbers")),
                ))
            }
        }
    }

    /// Both operands of an arithmetic operator, as numbers or `vec`s.
    fn operand_nums(&mut self, lhs: &Expr, rhs: &Expr, symbol: &str) -> Result<[(Num, bool); 2], ErrorReported> {
        match (self.operand_lanes(lhs, symbol), self.operand_lanes(rhs, symbol)) {
            (Ok(a), Ok(b)) => Ok([a, b]),
            (Err(reported), _) | (_, Err(reported)) => Err(reported),
        }
    }

    /// `-x` or `abs(x)`: a number of the same type, less its range (semantics 2.5). `-v` negates each component of a `vec<sp>`;
    /// `abs(v)` is the length of a `vec`, a `dp` at its scale in its unit.
    fn number_op(&mut self, op: UnOp, operand: Expr, span: Span) -> Expr {
        let (num, vector) = match self.operand_lanes(&operand, op.symbol().trim()) {
            Ok(lanes) => lanes,
            Err(reported) => return error_expr(reported, span),
        };
        if vector && op == UnOp::Abs {
            // The interpreter's `ABVAL` takes a `vec<dp>`: a `vec<sp>` is widened to one.
            let to = self.lanes_ty(Num::new(arith::Ty::dp(num.repr.scale), num.unit), true);
            let operand = if operand.ty == to {
                operand
            } else {
                self.widened(operand, to)
            };
            return Expr {
                kind: ExprKind::Unary {
                    op,
                    operand: Box::new(operand),
                },
                ty: self.lanes_ty(Num::new(arith::Ty::dp(num.repr.scale), num.unit), false),
                span,
            };
        }
        let ty = self.lanes_ty(num.base(), vector);
        // The result drops a range (`-` and `abs` of an `int in -40 .. 40` are `int`s), so the
        // operand widens to it first.
        let operand = Box::new(if operand.ty == ty {
            operand
        } else {
            self.widened(operand, ty)
        });
        Expr {
            kind: ExprKind::Unary { op, operand },
            ty,
            span,
        }
    }

    /// `unit(v)`: the direction of a `vec`, a dimensionless `vec<dp<B1>>` (semantics 3.4), on
    /// the interpreter's `UNIT`, which takes a `vec<dp>`: a `vec<sp>` is widened to one.
    fn unit(&mut self, operand: Expr, span: Span) -> Expr {
        let (num, vector) = match self.operand_lanes(&operand, "unit") {
            Ok(lanes) => lanes,
            Err(reported) => return error_expr(reported, span),
        };
        if !vector {
            let reported = self.error(Diagnostic::error(
                Code::TypeMismatch,
                "`unit` takes a `vec`",
                operand.span,
                "a number",
            ));
            return error_expr(reported, span);
        }
        let to = self.lanes_ty(Num::new(arith::Ty::dp(num.repr.scale), num.unit), true);
        let operand = if operand.ty == to {
            operand
        } else {
            self.widened(operand, to)
        };
        Expr {
            kind: ExprKind::Unary {
                op: UnOp::Unit,
                operand: Box::new(operand),
            },
            ty: self.lanes_ty(Num::new(arith::Ty::dp(arith::Scale::new(1)), Unit::NONE), true),
            span,
        }
    }

    /// `sin(x)` or `cos(x)`: an `sp<B0>`, on `SPSIN` or `SPCOS`, which take an angle in A scaled
    /// at π, an `sp<B-1, rev>` (vectors-and-maths.md 3.2). Only that type for now: a `rev` at
    /// another scale converts to it with `as`.
    fn trig(&mut self, op: UnOp, operand: Expr, span: Span) -> Expr {
        if let ExprKind::Error(reported) = operand.kind {
            return error_expr(reported, span);
        }
        let takes = angle();
        if self
            .lanes(operand.ty)
            .is_none_or(|(num, vector)| vector || num.base() != takes)
        {
            let shown = self.types.display(operand.ty);
            let name = op.symbol();
            let reported = self.error(
                Diagnostic::error(
                    Code::TypeMismatch,
                    format!("`{name}` takes an `sp<B-1, rev>`"),
                    operand.span,
                    format!("this is `{shown}`"),
                )
                .with_note("an angle in revolutions scaled at half a revolution, as `SPSIN` takes it: convert another with `as`"),
            );
            return error_expr(reported, span);
        }
        Expr {
            kind: ExprKind::Unary {
                op,
                operand: Box::new(operand),
            },
            ty: self.lanes_ty(Num::new(arith::Ty::sp(arith::Scale::new(0)), Unit::NONE), false),
            span,
        }
    }

    /// `transpose(m)`: the `mat` `m`'s columns as its rows, of the same type.
    fn transpose(&mut self, operand: Expr, span: Span) -> Expr {
        if let ExprKind::Error(reported) = operand.kind {
            return error_expr(reported, span);
        }
        if !matches!(self.types.get(operand.ty), Ty::Mat(_)) {
            let shown = self.types.display(operand.ty);
            let reported = self.error(Diagnostic::error(
                Code::TypeMismatch,
                "`transpose` takes a `mat`",
                operand.span,
                format!("this is `{shown}`"),
            ));
            return error_expr(reported, span);
        }
        let ty = operand.ty;
        Expr {
            kind: ExprKind::Unary {
                op: UnOp::Transpose,
                operand: Box::new(operand),
            },
            ty,
            span,
        }
    }

    /// The two operands of `+`, `-` or a comparison. A literal takes its type from the other
    /// operand (semantics 2.3), so that one is checked first.
    fn operands(&mut self, lhs: Expr, rhs: Expr, hint: Hint) -> (Expr, Expr) {
        let from = |cx: &Self, e: &Expr| cx.lanes(e.ty).map_or(hint, |(n, _)| Hint::Num(n.base()));
        let is_literal = |e: &Expr| matches!(e.kind, ExprKind::Literal(_));
        match (is_literal(&lhs), is_literal(&rhs)) {
            (false, true) => {
                let lhs = self.value(lhs, hint);
                let rhs = self.value(rhs, from(self, &lhs));
                (lhs, rhs)
            }
            (true, false) => {
                let rhs = self.value(rhs, hint);
                let lhs = self.value(lhs, from(self, &rhs));
                (lhs, rhs)
            }
            _ => (self.value(lhs, hint), self.value(rhs, hint)),
        }
    }

    /// `a + b` or `a - b`: at the larger scale, and `dp` if either is (semantics 3.1), in the
    /// unit both are in. On two `vec<sp>`s, component by component.
    fn sum(&mut self, op: ArithOp, mode: ArithMode, lhs: Expr, rhs: Expr, span: Span, hint: Hint) -> Expr {
        let (lhs, rhs) = self.operands(lhs, rhs, hint);
        let [(a, va), (b, vb)] = match self.operand_nums(&lhs, &rhs, op.symbol()) {
            Ok(tys) => tys,
            Err(reported) => return error_expr(reported, span),
        };
        if va != vb {
            let d = self.mixed_vec(op.symbol(), &lhs, &rhs, span);
            let reported = self.error(d);
            return error_expr(reported, span);
        }
        if a.unit != b.unit {
            let (ua, ub) = (unit_name(a.unit), unit_name(b.unit));
            let message = match op {
                ArithOp::Add => format!("can't add {ua} and {ub}"),
                ArithOp::Sub => format!("can't subtract {ub} from {ua}"),
            };
            let reported = self.unit_mismatch(message, &lhs, &rhs, span);
            return error_expr(reported, span);
        }
        let repr = arith::Ty::common(a.repr, b.repr);
        let ty = self.lanes_ty(Num::new(repr, a.unit), va);
        let (lhs, rhs) = (Box::new(widen(lhs, ty)), Box::new(widen(rhs, ty)));
        Expr {
            kind: ExprKind::Binary { op, mode, lhs, rhs },
            ty,
            span,
        }
    }

    /// `+` or `-` on a `vec` and a number: they work on two of a kind.
    fn mixed_vec(&self, symbol: &str, lhs: &Expr, rhs: &Expr, span: Span) -> Diagnostic {
        Diagnostic::error(
            Code::TypeMismatch,
            format!("`{symbol}` can't combine a `vec` and a number"),
            span,
            "a `vec` and a number",
        )
        .with_secondary(lhs.span, format!("this is `{}`", self.types.display(lhs.ty)))
        .with_secondary(rhs.span, format!("this is `{}`", self.types.display(rhs.ty)))
        .with_help(format!(
            "`{symbol}` works on two numbers, or on two `vec`s component by component"
        ))
    }

    /// `a * b`: a `dp` at the sum of the scales. A `vec<sp>` times a number is a `vec<dp>`.
    fn product(&mut self, lhs: Expr, rhs: Expr, span: Span) -> Expr {
        let lhs = self.value(lhs, Hint::Factor);
        let rhs = self.value(rhs, Hint::Factor);
        if matches!(self.types.get(lhs.ty), Ty::Mat(_)) {
            return self.matrix_product(lhs, rhs, span);
        }
        let [(a, va), (b, vb)] = match self.operand_nums(&lhs, &rhs, "*") {
            Ok(tys) => tys,
            Err(reported) => return error_expr(reported, span),
        };
        if va && vb {
            let reported = self.error(
                Diagnostic::error(Code::TypeMismatch, "`*` can't multiply two `vec`s", span, "two `vec`s")
                    .with_note("`*` multiplies a `vec` by a number, component by component")
                    .with_help(
                        "`dot(a, b)` and `cross(a, b)` are their dot and cross products; for each component's product, multiply the components",
                    ),
            );
            return error_expr(reported, span);
        }
        let k = i64::from(a.repr.scale.exponent()) + i64::from(b.repr.scale.exponent());
        let Some(scale) = scale_in_range(k) else {
            let reported = self.error(scale_out_of_range(
                format!("the product's scale, B{k}, is out of range"),
                span,
            ));
            return error_expr(reported, span);
        };
        let Some(unit) = a.unit * b.unit else {
            let reported = self.error(unit_too_large(span, a.unit, "times", b.unit));
            return error_expr(reported, span);
        };
        let (lhs, rhs) = (Box::new(lhs), Box::new(rhs));
        Expr {
            kind: ExprKind::Mul { lhs, rhs },
            ty: self.lanes_ty(Num::new(arith::Ty::dp(scale), unit), va || vb),
            span,
        }
    }

    /// `dot(a, b)` of two `vec`s, a `dp`, or `cross(a, b)`, a `vec<dp>`: at the sum of their
    /// scales, its unit theirs multiplied. A `vec<sp>` is widened to a `vec<dp>`, as the
    /// interpreter's `DOT` and `VXV` take them.
    fn vec_product(&mut self, op: VecProduct, lhs: Expr, rhs: Expr, span: Span) -> Expr {
        let name = op.name();
        let lhs = self.value(lhs, Hint::Factor);
        let rhs = self.value(rhs, Hint::Factor);
        let [(a, va), (b, vb)] = match self.operand_nums(&lhs, &rhs, name) {
            Ok(tys) => tys,
            Err(reported) => return error_expr(reported, span),
        };
        if let Some(number) = [(&lhs, va), (&rhs, vb)].into_iter().find_map(|(e, v)| (!v).then_some(e.span)) {
            let reported = self.error(
                Diagnostic::error(Code::TypeMismatch, format!("`{name}` takes two `vec`s"), number, "a number")
                    .with_help("multiply a `vec` by a number with `*`"),
            );
            return error_expr(reported, span);
        }
        let k = i64::from(a.repr.scale.exponent()) + i64::from(b.repr.scale.exponent());
        let Some(scale) = scale_in_range(k) else {
            let reported = self.error(scale_out_of_range(
                format!("the {name} product's scale, B{k}, is out of range"),
                span,
            ));
            return error_expr(reported, span);
        };
        let Some(unit) = a.unit * b.unit else {
            let reported = self.error(unit_too_large(span, a.unit, "times", b.unit));
            return error_expr(reported, span);
        };
        let double = |this: &mut Self, e: Expr, n: Num| {
            let to = this.lanes_ty(Num::new(arith::Ty::dp(n.repr.scale), n.unit), true);
            if e.ty == to { e } else { this.widened(e, to) }
        };
        let (lhs, rhs) = (Box::new(double(self, lhs, a)), Box::new(double(self, rhs, b)));
        Expr {
            kind: ExprKind::VecProduct { op, lhs, rhs },
            ty: self.lanes_ty(Num::new(arith::Ty::dp(scale), unit), op != VecProduct::Dot),
            span,
        }
    }

    /// `m * v`, a `mat` times a `vec`: a `vec<dp>` at the sum of their scales, its unit theirs
    /// multiplied, on the interpreter's `MXV`. `transpose(m) * v` is `VXM` on `m`, which moves
    /// nothing. A `vec<sp>` is widened to a `vec<dp>`, as both take one.
    fn matrix_product(&mut self, lhs: Expr, rhs: Expr, span: Span) -> Expr {
        let (op, lhs) = match lhs.kind {
            ExprKind::Unary {
                op: UnOp::Transpose,
                operand,
            } => (VecProduct::Vxm, *operand),
            _ => (VecProduct::Mxv, lhs),
        };
        if let ExprKind::Error(reported) = rhs.kind {
            return error_expr(reported, span);
        }
        let (a, _) = self
            .types
            .components(lhs.ty)
            .and_then(|row| self.lanes(row))
            .expect("a `mat`'s rows are `vec<dp>`s");
        let b = match self.lanes(rhs.ty) {
            Some((b, true)) => b,
            _ => {
                let got = self.types.display(rhs.ty);
                let reported = self.error(
                    Diagnostic::error(
                        Code::TypeMismatch,
                        "`*` multiplies a `mat` by a `vec`",
                        rhs.span,
                        format!("this is `{got}`"),
                    )
                    .with_help("for each element times a number, multiply the rows"),
                );
                return error_expr(reported, span);
            }
        };
        let k = i64::from(a.repr.scale.exponent()) + i64::from(b.repr.scale.exponent());
        let Some(scale) = scale_in_range(k) else {
            let reported = self.error(scale_out_of_range(
                format!("the product's scale, B{k}, is out of range"),
                span,
            ));
            return error_expr(reported, span);
        };
        let Some(unit) = a.unit * b.unit else {
            let reported = self.error(unit_too_large(span, a.unit, "times", b.unit));
            return error_expr(reported, span);
        };
        let to = self.lanes_ty(Num::new(arith::Ty::dp(b.repr.scale), b.unit), true);
        let rhs = if rhs.ty == to { rhs } else { self.widened(rhs, to) };
        Expr {
            kind: ExprKind::VecProduct {
                op,
                lhs: Box::new(lhs),
                rhs: Box::new(rhs),
            },
            ty: self.lanes_ty(Num::new(arith::Ty::dp(scale), unit), true),
            span,
        }
    }

    /// `a / b`: at the scale of what the quotient goes into, or B(a−b) (semantics 3.1); an `sp`,
    /// or a `dp` for a `dp` divisor or where a `dp` goes. A `vec<sp>` divided by an `sp` divides
    /// each component.
    fn quotient(&mut self, lhs: Expr, rhs: Expr, guard: Guard, span: Span, hint: Hint) -> Expr {
        let lhs = self.value(lhs, Hint::Factor);
        let rhs = self.value(rhs, Hint::Factor);
        let [(a, va), (b, vb)] = match self.operand_nums(&lhs, &rhs, "/") {
            Ok(tys) => tys,
            Err(reported) => return error_expr(reported, span),
        };
        if vb {
            let reported = self.error(Diagnostic::error(
                Code::TypeMismatch,
                "`/` divides by a number, not a `vec`",
                rhs.span,
                "a `vec`",
            ));
            return error_expr(reported, span);
        }
        let scale = match hint {
            Hint::Num(ty) => ty.repr.scale,
            Hint::None | Hint::Factor | Hint::Error | Hint::Option(_) => {
                let k = i64::from(a.repr.scale.exponent()) - i64::from(b.repr.scale.exponent());
                let Some(scale) = scale_in_range(k) else {
                    let reported = self.error(scale_out_of_range(
                        format!("the quotient's scale, B{k}, is out of range"),
                        span,
                    ));
                    return error_expr(reported, span);
                };
                scale
            }
        };
        let Some(unit) = a.unit / b.unit else {
            let reported = self.error(unit_too_large(span, a.unit, "divided by", b.unit));
            return error_expr(reported, span);
        };
        let (lhs, rhs) = (Box::new(lhs), Box::new(rhs));
        // A scalar quotient that goes into a `dp` is one, by an `sp` too: an `sp` at a `dp`'s
        // scale would keep only its upper word.
        let precision = match hint {
            Hint::Num(ty) if !va && ty.repr.precision == Precision::Double => Precision::Double,
            _ => b.repr.precision,
        };
        Expr {
            kind: ExprKind::Div { lhs, rhs, guard },
            ty: self.lanes_ty(Num::new(arith::Ty { precision, scale }, unit), va),
            span,
        }
    }

    /// `a and b`, `a or b`: on `bool`s.
    fn logic(&mut self, op: LogicOp, lhs: Expr, rhs: Expr, span: Span) -> Expr {
        let label = || format!("`{}` works on `bool`", op.symbol());
        let lhs = self.value(lhs, Hint::None);
        let rhs = self.value(rhs, Hint::None);
        let lhs = self.expect(lhs, TyId::BOOL, label());
        let rhs = self.expect(rhs, TyId::BOOL, label());
        for side in [&lhs, &rhs] {
            if let ExprKind::Error(reported) = side.kind {
                return error_expr(reported, span);
            }
        }
        let (lhs, rhs) = (Box::new(lhs), Box::new(rhs));
        Expr {
            kind: ExprKind::Logic { op, lhs, rhs },
            ty: TyId::BOOL,
            span,
        }
    }

    /// `==` on an `Option`, which a `match` tests instead, so that the value is only read when
    /// it's there.
    fn no_option_compare(&mut self, op: CmpOp, span: Span) -> ErrorReported {
        self.error(
            Diagnostic::error(
                Code::TypeMismatch,
                format!("`{}` can't compare `Option`s", op.symbol()),
                span,
                "an `Option`",
            )
            .with_help("test it with `match`: `match a { Some(v) => …, None => … }`"),
        )
    }

    /// A comparison. Numbers of different types are compared exactly, both converted to a type
    /// that holds each exactly; `==` and `!=` also compare two `bool`s.
    fn compare(&mut self, op: CmpOp, lhs: Expr, rhs: Expr, span: Span) -> Expr {
        let symbol = op.symbol();
        for side in [&lhs, &rhs] {
            if let ExprKind::Error(reported) = side.kind {
                return error_expr(reported, span);
            }
        }
        let (lhs, rhs) = match (self.types.get(lhs.ty).number(), self.types.get(rhs.ty).number()) {
            (Some(a), Some(b)) => {
                if a.unit != b.unit {
                    let message = format!("can't compare {} with {}", unit_name(a.unit), unit_name(b.unit));
                    let reported = self.unit_mismatch(message, &lhs, &rhs, span);
                    return error_expr(reported, span);
                }
                let Some(exact) = exact_common(a.repr, b.repr) else {
                    let reported = self.error(
                        Diagnostic::error(
                            Code::Unsupported,
                            format!(
                                "comparing an `{}` with a `{}` exactly needs more than two words",
                                self.types.display(lhs.ty),
                                self.types.display(rhs.ty)
                            ),
                            span,
                            "not supported",
                        )
                        .with_help("convert one side with `as` first"),
                    );
                    return error_expr(reported, span);
                };
                let ty = self.types.number(Num::new(exact, a.unit));
                (widen(lhs, ty), widen(rhs, ty))
            }
            _ if op.is_ordering() => {
                let label = || format!("`{symbol}` compares numbers");
                for side in [&lhs, &rhs] {
                    if let Err(reported) = self.operand_num(side, label) {
                        return error_expr(reported, span);
                    }
                }
                unreachable!("one side isn't a number")
            }
            _ if matches!(self.types.get(lhs.ty), Ty::Option(_)) => {
                return error_expr(self.no_option_compare(op, lhs.span), span);
            }
            _ if [&lhs, &rhs].iter().any(|side| side.ty.is_handle()) => {
                let side = if lhs.ty.is_handle() { &lhs } else { &rhs };
                let handle = if side.ty == TyId::TASK { "Task" } else { "Job" };
                let reported = self.error(
                    Diagnostic::error(
                        Code::Handle,
                        format!("`{symbol}` can't compare `{handle}`s"),
                        side.span,
                        format!("a `{handle}`"),
                    )
                    .with_note(
                        "a handle has no `==`: which roots code may name is what the compiler finds, not a value it tests",
                    ),
                );
                return error_expr(reported, span);
            }
            _ if [&lhs, &rhs].iter().any(|side| matches!(self.types.get(side.ty), Ty::Vec(_))) => {
                let reported = self.error(
                    Diagnostic::error(
                        Code::TypeMismatch,
                        format!("`{symbol}` can't compare `vec`s"),
                        span,
                        "a `vec`",
                    )
                    .with_help("compare their components, as in `a[0] == b[0]`"),
                );
                return error_expr(reported, span);
            }
            _ if [&lhs, &rhs].iter().any(|side| matches!(self.types.get(side.ty), Ty::Mat(_))) => {
                let reported = self.error(
                    Diagnostic::error(
                        Code::TypeMismatch,
                        format!("`{symbol}` can't compare `mat`s"),
                        span,
                        "a `mat`",
                    )
                    .with_help("compare their elements, as in `a[0][0] == b[0][0]`"),
                );
                return error_expr(reported, span);
            }
            _ if matches!(self.types.get(lhs.ty), Ty::Record(_)) => {
                let ty = self.types.display(lhs.ty);
                let reported = self.error(
                    Diagnostic::error(
                        Code::TypeMismatch,
                        format!("`{symbol}` can't compare records"),
                        lhs.span,
                        format!("this is `{ty}`"),
                    )
                    .with_help("compare their fields"),
                );
                return error_expr(reported, span);
            }
            _ => {
                let rhs = self.expect(rhs, lhs.ty, format!("`{symbol}` compares two values of one type"));
                if let ExprKind::Error(reported) = rhs.kind {
                    return error_expr(reported, span);
                }
                (lhs, rhs)
            }
        };
        let (lhs, rhs) = (Box::new(lhs), Box::new(rhs));
        Expr {
            kind: ExprKind::Compare { op, lhs, rhs },
            ty: TyId::BOOL,
            span,
        }
    }

    /// `as` between types it doesn't convert.
    fn bad_cast(&mut self, from: TyId, to: TyId, span: Span) -> ErrorReported {
        let vectors = [from, to].map(|ty| matches!(self.types.get(ty), Ty::Vec(_)));
        let (from, to) = (self.types.display(from), self.types.display(to));
        let message = format!("`as` can't convert `{from}` to `{to}`");
        self.error(match vectors {
            [false, false] => Diagnostic::error(Code::BadCast, message, span, "`as` converts a number to a number")
                .with_help("use an `if` to choose a number for each value"),
            [true, false] => Diagnostic::error(Code::BadCast, message, span, "`as` converts a `vec` to a `vec`")
                .with_help("convert one component, as in `v[0] as T`"),
            _ => Diagnostic::error(Code::BadCast, message, span, "`as` converts a `vec` to a `vec`")
                .with_help("build a `vec` from numbers, as in `[x, y, z]`"),
        })
    }

    /// W0009: `value`, a `from`, converts to `to` through `product`, the `dp` its multiply by the
    /// factor gives, and that product's last bit is coarser than `from`'s, in one unit, and more
    /// than one bit coarser than `to`'s. Both are needed: a `dp` operand's product always drops
    /// under a bit of it, and a `to` no finer than the product can't keep what it drops. The
    /// help narrows `value` first, in its own unit, to the finest scale that holds `to`'s range.
    fn lossy_conversion(&mut self, value: &Expr, from: Num, to: Num, product: Num, want: TyId, span: Span) {
        let vector = self.lanes(want).is_some_and(|(_, vector)| vector);
        let Some((num, den)) = from.unit.factor_to(to.unit).and_then(Factor::ratio) else {
            return;
        };
        let (p, o, t) = (
            product.repr.unit_exponent(),
            from.repr.unit_exponent(),
            to.repr.unit_exponent(),
        );
        // In `to`'s unit, `from`'s last bit is 2^o · num/den.
        if compare_pow2(p - o, den, num) != Ordering::Greater || p <= t + 1 {
            return;
        }
        // The smallest scale whose largest value, converted, reaches `to`'s: 2^s · num/den >= 2^k.
        let k = i32::from(to.repr.scale.exponent());
        let Some(m) = (-200..=200).find(|&m| compare_pow2(m, num, den) != Ordering::Less) else {
            return;
        };
        let scale = (k + m).min(i32::from(from.repr.scale.exponent()));
        let narrow = Num::new(
            arith::Ty {
                precision: to.repr.precision,
                scale: arith::fixed::Scale::new(scale as i16),
            },
            from.unit,
        );
        let lanes = |n: Num| if vector { format!("vec<{n}>") } else { n.to_string() };
        let (narrow, want) = (lanes(narrow), self.types.display(want));
        let help = match self.describe(value) {
            Some(text) if compound(value) => format!("narrow it first, in `{}`: `(({text}) as {narrow}) as {want}`", from.unit),
            Some(text) => format!("narrow it first, in `{}`: `({text} as {narrow}) as {want}`", from.unit),
            None => format!(
                "narrow it first, in `{}`, to `{narrow}`, then convert it to `{want}`",
                from.unit
            ),
        };
        let step = |exponent: i32, unit: Unit| match exponent {
            e if e.abs() > 60 => format!("2^{e} {unit}"),
            e if e >= 0 => format!("{} {unit}", 1u128 << e),
            e => format!("1/{} {unit}", 1u128 << -e),
        };
        self.diagnostics.warn(
            Diagnostic::warning(
                Code::LossyConversion,
                format!(
                    "converting `{}` to `{want}` loses precision: the product, a `{}`, counts in steps of {}",
                    lanes(from),
                    lanes(product),
                    step(p, to.unit)
                ),
                span,
                format!("steps of {}", step(p, to.unit)),
            )
            .with_note(format!(
                "`{}` counts in steps of {}, and `{want}` in steps of {}",
                lanes(from),
                step(o, from.unit),
                step(t, to.unit)
            ))
            .with_help(help),
        );
    }

    /// `value as to`: a conversion between numbers, checked when it can lose range (semantics
    /// 2.4). `resolve` has reported a `to` that failed to resolve.
    fn cast(&mut self, value: Expr, to: TyId, guard: Guard, span: Span) -> Expr {
        // `saturate(a / b as T)` saturates the quotient, which the `as` gives its type; around
        // another `as`, it applies to that one only.
        let of_division = matches!(value.kind, ExprKind::Div { .. });
        let value = self.value(value, self.hint(to));
        self.convert_to(value, to, guard, of_division, span)
    }

    /// The typed `value` converted to `to`, as `as` converts it. `of_division`: `value` is a
    /// quotient, which a saturating conversion saturates.
    fn convert_to(&mut self, mut value: Expr, to: TyId, guard: Guard, of_division: bool, span: Span) -> Expr {
        if let ExprKind::Error(reported) = value.kind {
            return error_expr(reported, span);
        }
        // A `vec` converts to a `vec`, component by component.
        let (Some((from_num, from_vec)), Some((to_num, to_vec))) = (self.lanes(value.ty), self.lanes(to)) else {
            return error_expr(self.bad_cast(value.ty, to, span), span);
        };
        if from_vec != to_vec {
            return error_expr(self.bad_cast(value.ty, to, span), span);
        }
        let factor = match self.cast_unit(from_num.unit, to_num.unit, span) {
            Ok(factor) => factor,
            Err(reported) => return error_expr(reported, span),
        };
        if guard == Guard::Saturate
            && of_division
            && from_num.repr == to_num.repr
            && let ExprKind::Div { guard: g, .. } = &mut value.kind
        {
            *g = guard;
        }
        // Between units with a factor: the product with it, a `dp` at the summed scale, is what
        // converts to `to`. The units are `to`'s from here.
        let (value, from_num) = match factor {
            None => (value, from_num),
            Some(factor) => {
                let k = i64::from(from_num.repr.scale.exponent()) + i64::from(factor.ty().scale.exponent());
                let Some(scale) = scale_in_range(k) else {
                    let reported = self.error(scale_out_of_range(
                        format!(
                            "converting `{}` to `{}` gives a product at B{k}, out of range",
                            from_num.unit, to_num.unit
                        ),
                        span,
                    ));
                    return error_expr(reported, span);
                };
                let product = Num::new(arith::Ty::dp(scale), to_num.unit);
                self.lossy_conversion(&value, from_num, to_num, product, to, span);
                let constant = Expr {
                    kind: ExprKind::Num(factor),
                    ty: self.types.number(Num::new(factor.ty(), Unit::NONE)),
                    span,
                };
                let value = Expr {
                    kind: ExprKind::Mul {
                        lhs: Box::new(value),
                        rhs: Box::new(constant),
                    },
                    ty: self.lanes_ty(product, from_vec),
                    span,
                };
                (value, product)
            }
        };
        if value.ty == to {
            return Expr { span, ..value };
        }
        let convert = |operand: Expr, kind: Conversion, ty: TyId| Expr {
            kind: ExprKind::Convert {
                operand: Box::new(operand),
                kind,
            },
            ty,
            span,
        };
        // The units are checked: what's left is the representation and the range. A widening
        // that changes only the unit takes no code.
        let from_num = Num {
            unit: to_num.unit,
            ..from_num
        };
        if to_num.holds(from_num) {
            return convert(value, Conversion::Widen, to);
        }
        if to_num.range.is_none() {
            return convert(value, Conversion::Narrow(guard), to);
        }
        // Into a ranged type: into its base first, saturating, and then into its range, which
        // is where the check is. A value that doesn't fit the base isn't in the range either, so
        // it fails once.
        let base = to_num.base();
        let value = if from_num.base() == base {
            value
        } else {
            let kind = if base.holds(from_num) {
                Conversion::Widen
            } else {
                Conversion::Narrow(Guard::Saturate)
            };
            let ty = self.types.number(base);
            convert(value, kind, ty)
        };
        convert(value, Conversion::Narrow(guard), to)
    }

    /// A call: `resolve` has matched its arguments to parameters, each of which they must convert
    /// to.
    fn call(&mut self, callee: FnId, args: Vec<Arg>, span: Span) -> Expr {
        match self.args(callee, args) {
            Ok(args) => self.typed(ExprKind::Call { callee, args }, self.fns[callee].ret, span),
            Err(reported) => error_expr(reported, span),
        }
    }

    /// The arguments of a call to `callee` or a `goto` to it, each converted to its
    /// parameter's type.
    fn args(&mut self, callee: FnId, args: Vec<Arg>) -> Result<Vec<Arg>, ErrorReported> {
        let mut reported = None;
        let args = args
            .into_iter()
            .map(|arg| {
                let (name, ty) = self.params[callee][arg.param.index()];
                let value = self.value(arg.value, self.hint(ty));
                let value = self.coerce(value, ty, Place::Param { callee, name });
                if let ExprKind::Error(r) = value.kind {
                    reported = Some(r);
                }
                Arg { param: arg.param, value }
            })
            .collect();
        match reported {
            Some(reported) => Err(reported),
            None => Ok(args),
        }
    }

    /// The values of `exit exit(…)`, each converted to its declared type.
    fn exit_values(&mut self, exit: ExitIdx, args: Vec<Arg>) -> Result<Vec<Arg>, ErrorReported> {
        let mut reported = None;
        let def = &self.fns[self.fns[self.f].home(self.f)].exits[exit];
        let (exit_name, values): (Symbol, Vec<(Symbol, TyId)>) = (def.name, def.values.iter().map(|v| (v.name, v.ty)).collect());
        let args = args
            .into_iter()
            .map(|arg| {
                let (name, ty) = values[arg.param.index()];
                let value = self.value(arg.value, self.hint(ty));
                let value = self.coerce(value, ty, Place::ExitValue { exit: exit_name, name });
                if let ExprKind::Error(r) = value.kind {
                    reported = Some(r);
                }
                Arg { param: arg.param, value }
            })
            .collect();
        match reported {
            Some(reported) => Err(reported),
            None => Ok(args),
        }
    }

    /// `clamp(x, lo: a, hi: b)`: `x`'s type less its range, which `a` and `b` convert to, and in
    /// `a..b` when they are constants (semantics 2.5). Constant ends must be
    /// in order; ends known only as the program runs give `b` when they aren't.
    fn clamp(&mut self, value: Expr, lo: Expr, hi: Expr, span: Span, hint: Hint) -> Expr {
        let value = self.value(value, hint.base());
        let num = match self.operand_num(&value, || "`clamp` works on numbers".to_string()) {
            Ok(num) => num.base(),
            Err(reported) => {
                // The ends, for the errors in them.
                self.value(lo, Hint::None);
                self.value(hi, Hint::None);
                return error_expr(reported, span);
            }
        };
        let ty = self.types.number(num);
        let end = |cx: &mut Self, e: Expr, which: &'static str| {
            let e = cx.value(e, cx.hint(ty));
            cx.coerce(e, ty, Place::ClampEnd(which))
        };
        let lo = end(self, lo, "lo");
        let hi = end(self, hi, "hi");
        for e in [&lo, &hi] {
            if let ExprKind::Error(reported) = e.kind {
                return error_expr(reported, span);
            }
        }
        if let (ExprKind::Num(a), ExprKind::Num(b)) = (&lo.kind, &hi.kind)
            && Fixed::compare(*a, *b) == Ordering::Greater
        {
            let reported = self.error(
                Diagnostic::error(
                    Code::EmptyClamp,
                    "`clamp`'s `lo` is above its `hi`",
                    span,
                    "no value is between these",
                )
                .with_secondary(lo.span, "`lo`")
                .with_secondary(hi.span, "`hi`"),
            );
            return error_expr(reported, span);
        }
        // Constant ends are the result's range (semantics 2.5).
        let ty = match (&lo.kind, &hi.kind) {
            (ExprKind::Num(a), ExprKind::Num(b)) if a.ty() == num.repr && b.ty() == num.repr => {
                self.types.number(num.in_range(*a, *b))
            }
            _ => ty,
        };
        Expr {
            kind: ExprKind::Clamp {
                value: Box::new(value),
                lo: Box::new(lo),
                hi: Box::new(hi),
            },
            ty,
            span,
        }
    }

    /// `$tests::set_raw(slot: n, value: e)`: `e` must be a number whose words fit from `slot` on.
    fn set_raw(&mut self, slot: u8, value: Expr, span: Span) -> Expr {
        let value = self.value(value, Hint::None);
        let ty = match self.operand_num(&value, || "`set_raw` stores a number's words".to_string()) {
            Ok(ty) => ty,
            Err(reported) => return error_expr(reported, span),
        };
        let words = ty.words();
        if u32::from(slot) + words > u32::from(TEST_WORDS) {
            let reported = self.error(Diagnostic::error(
                Code::LiteralOutOfRange,
                format!("a `{}` at slot {slot} doesn't fit in the {TEST_WORDS} test words", ty.repr),
                value.span,
                format!("{words} words, and the last slot is {}", TEST_WORDS - 1),
            ));
            return error_expr(reported, span);
        }
        Expr {
            kind: ExprKind::SetRaw {
                slot,
                value: Box::new(value),
            },
            ty: TyId::UNIT,
            span,
        }
    }

    /// A number literal, rounded to the type `hint` gives it (semantics 2.3). A literal in the
    /// hint's unit, or in another of its dimension, takes the hint's type: `2s` where a `cs` is
    /// wanted is 200 cs. One in a different unit keeps its own, at the smallest scale that holds
    /// it, and whatever it goes into reports the mismatch.
    fn literal(&mut self, literal: Literal, span: Span, hint: Hint) -> Expr {
        let converts = |num: Num| literal.unit.is_none() == num.unit.is_none() && literal.unit.factor_to(num.unit).is_some();
        let smallest = |cx: &mut Self| match literal::smallest_sp(literal.value) {
            Some(repr) => Ok(Num::new(repr, literal.unit)),
            None => Err(cx.error(scale_out_of_range(format!("`{literal}` is beyond every scale"), span))),
        };
        let ty = match hint {
            Hint::Num(num) if converts(num) => num,
            Hint::Num(_) | Hint::Factor | Hint::Error => match smallest(self) {
                Ok(num) => num,
                Err(reported) => return error_expr(reported, span),
            },
            Hint::None | Hint::Option(_) if literal.value.is_whole() => Num::new(arith::Ty::INT, literal.unit),
            Hint::None | Hint::Option(_) => {
                let reported = self.error(
                    Diagnostic::error(
                        Code::UntypedLiteral,
                        format!("`{literal}` needs a type"),
                        span,
                        "a fraction could have any scale",
                    )
                    .with_help(format!("give it one, as in `let a: sp<B0> = {literal};`, or with `as`")),
                );
                return error_expr(reported, span);
            }
        };
        match literal::typed(literal, ty, span, self.diagnostics) {
            Ok(value) => Expr {
                kind: ExprKind::Num(value),
                ty: self.types.number(ty),
                span,
            },
            Err(reported) => error_expr(reported, span),
        }
    }

    /// `lhs` and `rhs` have units that `+`, `-` or a comparison needs to be the same.
    fn unit_mismatch(&mut self, message: String, lhs: &Expr, rhs: &Expr, span: Span) -> ErrorReported {
        let (a, b) = (self.types.get(lhs.ty), self.types.get(rhs.ty));
        let units = |ty: TyId| self.lanes(ty).map_or(Unit::NONE, |(n, _)| n.unit);
        let d = Diagnostic::error(Code::UnitMismatch, message, span, "different units")
            .with_secondary(lhs.span, format!("this is `{a}`"))
            .with_secondary(rhs.span, format!("this is `{b}`"));
        // The advice is about the side that's plain or a literal, if one is: that's the one to
        // change.
        let (from, to, other) = if units(rhs.ty).is_none() || matches!(rhs.kind, ExprKind::Num(_)) {
            (rhs, units(lhs.ty), lhs.ty)
        } else {
            (lhs, units(rhs.ty), rhs.ty)
        };
        let d = self.unit_advice(d, from, units(from.ty), to, other);
        self.error(d)
    }

    /// What would put `e`, in `from`, into `to`, the unit of `want`'s type.
    fn unit_advice(&self, d: Diagnostic, e: &Expr, from: Unit, to: Unit, want: TyId) -> Diagnostic {
        let want = self.types.display(want);
        if let ExprKind::Num(n) = e.kind
            && from.is_none()
        {
            let (units, exponent) = n.exact();
            return d.with_help(format!("write the unit on the literal: `{}{to}`", decimal(units, exponent)));
        }
        if from.is_none() {
            return d.with_help(format!("if it is in `{to}`, say so with `as {want}`"));
        }
        if to.is_none() {
            return d.with_help(format!("drop the unit with `as {want}`"));
        }
        let (fd, td) = (from.dims(), to.dims());
        if fd != td {
            return d.with_note(format!("`{from}` is {}, and `{to}` is {}", fd.describe(), td.describe()));
        }
        if from.factor_to(to).is_some_and(|f| f.is_one()) {
            return d.with_help(format!("they differ only by `rad`, which is 1: convert it with `as {want}`"));
        }
        d.with_note(format!("`{from}` and `{to}` both measure {}", strip_article(&fd.describe())))
            .with_help(match self.describe(e) {
                Some(text) => format!("convert one, as in `{text} as {want}`, which multiplies by the factor"),
                None => format!("convert one with `as {want}`, which multiplies by the factor"),
            })
    }

    /// What `as` multiplies by to change `from` to `to` (semantics 2.4): nothing to give a plain
    /// number a unit, take one away, or change between units whose factor is 1, and otherwise
    /// the factor as the finest `sp` that holds it, rounded to the nearest. A power of two is
    /// exact that way too, and isn't made a scale change alone: only contrived units differ by
    /// one (`cs*mct2*deg` and `ms3*rev` by 2^-18).
    fn cast_unit(&mut self, from: Unit, to: Unit, span: Span) -> Result<Option<Fixed>, ErrorReported> {
        if from == to || from.is_none() || to.is_none() {
            return Ok(None);
        }
        if from.dims() != to.dims() {
            return Err(self.error(
                Diagnostic::error(
                    Code::BadUnitConversion,
                    format!("can't convert `{from}` to `{to}`: they measure different things"),
                    span,
                    "different dimensions",
                )
                .with_note(format!(
                    "`{from}` is {}, and `{to}` is {}",
                    from.dims().describe(),
                    to.dims().describe()
                )),
            ));
        }
        let factor = from.factor_to(to);
        if factor.is_some_and(Factor::is_one) {
            return Ok(None);
        }
        let constant = factor
            .and_then(Factor::ratio)
            .and_then(|(num, den)| literal::nearest_sp(num, den));
        constant.map(Some).ok_or_else(|| {
            let d = Diagnostic::error(
                Code::ConversionFactorRange,
                format!("can't convert `{from}` to `{to}`: the factor is too large or too small"),
                span,
                "factor out of range",
            );
            let d = match factor {
                Some(factor) => d.with_note(format!("it would multiply by {factor}")),
                None => d,
            };
            self.error(d.with_help("keep the value in one unit"))
        })
    }

    /// `e` as the programmer might have written it, for messages: `h / v`. `None` for anything
    /// more than names, literals and arithmetic on them.
    fn describe(&self, e: &Expr) -> Option<String> {
        self.describe_at(e, 0)
    }

    fn describe_at(&self, e: &Expr, depth: u32) -> Option<String> {
        if depth > 3 {
            return None;
        }
        let side = |e: &Expr| {
            let text = self.describe_at(e, depth + 1)?;
            let compound = compound(e);
            Some(if compound { format!("({text})") } else { text })
        };
        Some(match &e.kind {
            ExprKind::Local(l) => self.name(self.locals[*l].name).to_string(),
            ExprKind::Num(n) => {
                let (units, exponent) = n.exact();
                let unit = self.types.get(e.ty).number().map_or(Unit::NONE, |n| n.unit);
                format!("{}{unit}", decimal(units, exponent))
            }
            ExprKind::Convert {
                operand,
                kind: Conversion::Widen,
            } => self.describe_at(operand, depth)?,
            ExprKind::Binary { op, mode, lhs, rhs } => {
                let text = format!("{} {} {}", side(lhs)?, op.symbol(), side(rhs)?);
                match mode {
                    ArithMode::Checked => text,
                    ArithMode::Saturate => format!("saturate({text})"),
                    ArithMode::Wrap => format!("wrap({text})"),
                }
            }
            ExprKind::Mul { lhs, rhs } => format!("{} * {}", side(lhs)?, side(rhs)?),
            ExprKind::VecProduct {
                op: VecProduct::Mxv,
                lhs,
                rhs,
            } => format!("{} * {}", side(lhs)?, side(rhs)?),
            ExprKind::VecProduct {
                op: VecProduct::Vxm,
                lhs,
                rhs,
            } => format!("transpose({}) * {}", self.describe_at(lhs, depth + 1)?, side(rhs)?),
            ExprKind::VecProduct { op, lhs, rhs } => format!(
                "{}({}, {})",
                op.name(),
                self.describe_at(lhs, depth + 1)?,
                self.describe_at(rhs, depth + 1)?
            ),
            ExprKind::Div { lhs, rhs, .. } => format!("{} / {}", side(lhs)?, side(rhs)?),
            ExprKind::Unary { op: UnOp::Neg, operand } => format!("-{}", side(operand)?),
            ExprKind::Call { callee, .. } => format!("{}(…)", self.name(self.fns[*callee].name)),
            _ => return None,
        })
    }
}

/// `` `a` ``, `` `a` and `b` `` or `` `a`, `b` and `c` ``, with `conjunction` for `and`.
pub(crate) fn list(items: &[String], conjunction: &str) -> String {
    let quoted: Vec<String> = items.iter().map(|i| format!("`{i}`")).collect();
    match quoted.split_last() {
        Some((last, [])) => last.clone(),
        Some((last, rest)) => format!("{} {conjunction} {last}", rest.join(", ")),
        None => String::new(),
    }
}

pub(crate) fn error_expr(reported: ErrorReported, span: Span) -> Expr {
    Expr {
        kind: ExprKind::Error(reported),
        ty: TyId::ERROR,
        span,
    }
}

/// `e` converted to the number type `ty`, which holds its range, if it isn't one already.
fn widen(e: Expr, ty: TyId) -> Expr {
    if e.ty == ty {
        return e;
    }
    let span = e.span;
    Expr {
        kind: ExprKind::Convert {
            operand: Box::new(e),
            kind: Conversion::Widen,
        },
        ty,
        span,
    }
}

/// The type that holds both `a` and `b` exactly, for comparing them: the larger scale, and enough
/// fraction bits for the finer resolution. `None` if that takes more than two words.
fn exact_common(a: arith::Ty, b: arith::Ty) -> Option<arith::Ty> {
    let finest = |t: arith::Ty| i32::from(t.scale.exponent()) - t.precision.fraction_bits() as i32;
    let scale = a.scale.max(b.scale);
    let bits = i32::from(scale.exponent()) - finest(a).min(finest(b));
    let precision = [Precision::Single, Precision::Double]
        .into_iter()
        .find(|p| bits <= p.fraction_bits() as i32)?;
    Some(arith::Ty { precision, scale })
}

/// A unit in a message: "`m/s`", or "a plain number".
fn unit_name(unit: Unit) -> String {
    if unit.is_none() {
        "a plain number".to_string()
    } else {
        format!("`{unit}`")
    }
}

/// "a length" without its article, for "both measure length".
fn strip_article(text: &str) -> &str {
    text.strip_prefix("an ").or_else(|| text.strip_prefix("a ")).unwrap_or(text)
}

/// Whether `e`, as [`Checker::describe`] writes it, needs parentheses as an operand.
fn compound(e: &Expr) -> bool {
    matches!(
        e.kind,
        ExprKind::Binary {
            mode: ArithMode::Checked,
            ..
        } | ExprKind::Mul { .. }
            | ExprKind::Div { .. }
    )
}

/// 2^a · x against y, for positive x and y, exactly.
fn compare_pow2(a: i32, x: u128, y: u128) -> Ordering {
    let shifted = |v: u128, by: u32| (by < v.leading_zeros()).then(|| v << by);
    if a >= 0 {
        shifted(x, a.unsigned_abs()).map_or(Ordering::Greater, |x| x.cmp(&y))
    } else {
        shifted(y, a.unsigned_abs()).map_or(Ordering::Less, |y| x.cmp(&y))
    }
}

fn unit_too_large(span: Span, a: Unit, op: &str, b: Unit) -> Diagnostic {
    Diagnostic::error(
        Code::UnknownUnit,
        format!("`{a}` {op} `{b}` has a unit with too large a power"),
        span,
        "too large a power",
    )
    .with_note(format!(
        "a unit has each named unit to a power of at most {MAX_POWER}, either way"
    ))
}

pub(crate) fn scale_out_of_range(message: String, span: Span) -> Diagnostic {
    Diagnostic::error(Code::ScaleOutOfRange, message, span, "out of range").with_note(format!(
        "scales are B-{} to B{}, far more than any quantity needs",
        types::MAX_SCALE,
        types::MAX_SCALE
    ))
}

/// The value of a condition made only of constants: `true`, `false`, comparisons of literals or
/// variants, and `not`, `and` and `or` of those. `None` if it reads anything else.
fn const_bool(e: &Expr) -> Option<bool> {
    match &e.kind {
        ExprKind::Bool(b) => Some(*b),
        ExprKind::Unary { op: UnOp::Not, operand } => const_bool(operand).map(|b| !b),
        ExprKind::Logic { op, lhs, rhs } => match (op, const_bool(lhs), const_bool(rhs)) {
            (LogicOp::And, Some(false), _) | (LogicOp::And, _, Some(false)) => Some(false),
            (LogicOp::Or, Some(true), _) | (LogicOp::Or, _, Some(true)) => Some(true),
            (_, Some(l), Some(r)) => Some(match op {
                LogicOp::And => l && r,
                LogicOp::Or => l || r,
            }),
            _ => None,
        },
        ExprKind::Compare { op, lhs, rhs } => {
            let order = match (&lhs.kind, &rhs.kind) {
                (ExprKind::Num(l), ExprKind::Num(r)) => Fixed::compare(*l, *r),
                (ExprKind::Variant { of: lo, variant: l }, ExprKind::Variant { of: ro, variant: r }) if lo == ro => {
                    l.index().cmp(&r.index())
                }
                _ => match (const_bool(lhs), const_bool(rhs)) {
                    (Some(l), Some(r)) => l.cmp(&r),
                    _ => return None,
                },
            };
            Some(match op {
                CmpOp::Lt => order == Ordering::Less,
                CmpOp::Le => order != Ordering::Greater,
                CmpOp::Gt => order == Ordering::Greater,
                CmpOp::Ge => order != Ordering::Less,
                CmpOp::Eq => order == Ordering::Equal,
                CmpOp::Ne => order != Ordering::Equal,
            })
        }
        _ => None,
    }
}

/// What `sin` and `cos` take: an angle in revolutions at B-1, `SPSIN`'s argument scaled at π.
fn angle() -> Num {
    Num::new(arith::Ty::sp(arith::Scale::new(-1)), Unit::base(crate::units::Base::Rev))
}
