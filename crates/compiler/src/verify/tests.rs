//! Each verifier invariant, broken on purpose. Every test compiles one small program, breaks one
//! thing in one layer, and checks the verifier says so.

use syntax::{
    Code, Diagnostic, Diagnostics, SourceMap,
    index::{Idx, IndexVec},
};

use super::{VerifyError, Where};
use crate::{
    Compilation, Options,
    alarm::AlarmCode,
    compile,
    hir::{
        self, AsmOperand, CmpOp, ExprKind, FnId, Hir, JobId, LocalId, LocalKind, ModuleId, ModuleName, RuntimeState, StmtKind,
    },
    lir::{self, CallHeader, ConstId, FrameSlot, InstanceId, Item, Label, Lir, Operand, Row, SlotRef},
    mir::{self, BodyId, Cond, Mir, Part, Place, Rvalue, SlotId, SlotKind, Stmt, Terminator},
    symbol::Symbol,
    types::{FieldIdx, TyId},
};

// fn0/body0/i0 is main, fn1/body1/i1 is twice, fn2/body2/i2 is $tests::exit_with.
const PROGRAM: &str = "
state main () {
    let a: int = 1;
    $tests::exit_with(value: twice(n: a + 2));
    done;
}

sub twice(n: int) -> int {
    return n + n;
}
";

fn compiled() -> Compilation {
    let mut sources = SourceMap::new();
    let entry = sources.add("main.moon", PROGRAM);
    let c = compile(sources, entry, Options::default());
    assert!(!c.has_errors(), "{}", c.render_diagnostics());
    c
}

#[track_caller]
fn assert_reports(errors: &[VerifyError], body: Where, what: &str) {
    assert!(
        errors.iter().any(|e| e.body == body && e.what.contains(what)),
        "expected {body:?}: {what}, got {errors:#?}"
    );
}

#[test]
fn the_program_verifies() {
    let c = compiled();
    assert_eq!(c.hir.as_ref().unwrap().verify(&c.types), []);
    assert_eq!(c.mir.as_ref().unwrap().verify(&c.types), []);
    assert_eq!(c.lir.as_ref().unwrap().verify(), []);
}

#[test]
fn display_names_the_layer_body_and_block() {
    let e = VerifyError::new(Where::Mir(Some(BodyId::new(1))), "a sub is done").in_block(mir::BlockId::new(2));
    assert_eq!(e.to_string(), "MIR body1 bb2: a sub is done");
    assert_eq!(VerifyError::new(Where::Lir(None), "x").to_string(), "LIR: x");
}

// HIR

fn hir_breaks(body: usize, what: &str, f: impl FnOnce(&mut Hir)) {
    let c = compiled();
    let mut hir = c.hir.unwrap();
    f(&mut hir);
    assert_reports(
        &hir.verify(&c.types),
        Where::Hir((body != usize::MAX).then(|| FnId::new(body))),
        what,
    );
}

const PROGRAM_WIDE: usize = usize::MAX;
const MAIN: usize = 0;
const TWICE: usize = 1;
const EXIT_WITH: usize = 2;

fn fun(hir: &mut Hir, f: usize) -> &mut hir::Function {
    &mut hir.fns[FnId::new(f)]
}

/// `exit_with(value: twice(…))` in main.
fn exit_call(hir: &mut Hir) -> &mut hir::Expr {
    match &mut fun(hir, MAIN).body.stmts[1].kind {
        StmtKind::Expr(e) => e,
        _ => unreachable!("main's second statement is the call"),
    }
}

/// `n + n` in twice.
fn twice_sum(hir: &mut Hir) -> &mut hir::Expr {
    match &mut fun(hir, TWICE).body.stmts[0].kind {
        StmtKind::Return(Some(e)) => e,
        _ => unreachable!("twice's statement is the return"),
    }
}

fn args(e: &mut hir::Expr) -> &mut Vec<hir::Arg> {
    match &mut e.kind {
        ExprKind::Call { args, .. } => args,
        _ => unreachable!("a call"),
    }
}

#[test]
fn hir_main_is_a_job() {
    hir_breaks(PROGRAM_WIDE, "MAIN, job9, isn't a job in the entry module", |h| {
        h.main = JobId::new(9)
    });
}

#[test]
fn hir_dsky_is_a_job_other_than_main() {
    hir_breaks(
        PROGRAM_WIDE,
        "DSKY, job9, isn't a job in the entry module other than MAIN",
        |h| h.dsky = JobId::new(9),
    );
    hir_breaks(PROGRAM_WIDE, "isn't a job in the entry module other than MAIN", |h| {
        h.dsky = h.main
    });
}

#[test]
fn hir_a_job_starts_in_a_state_of_its_own() {
    hir_breaks(
        PROGRAM_WIDE,
        "job0's start fn0 isn't a state of its own with no parameters",
        |h| {
            h.jobs[JobId::new(0)].start = FnId::new(MAIN);
        },
    );
}

#[test]
fn hir_a_job_header_is_folded() {
    hir_breaks(
        PROGRAM_WIDE,
        "job0's header has a value that isn't one of its field's type",
        |h| {
            h.jobs[JobId::new(0)].priority.value.kind = ExprKind::Bool(true);
        },
    );
}

#[test]
fn hir_an_owner_is_a_job() {
    hir_breaks(MAIN, "its owner isn't a job or task in its module", |h| {
        fun(h, MAIN).owner = Some(hir::Owner::Job(JobId::new(9)))
    });
}

#[test]
fn hir_the_entry_module_is_the_first() {
    hir_breaks(PROGRAM_WIDE, "mod1 is the entry module but not the first", |h| {
        h.modules[ModuleId::new(1)].name = ModuleName::Entry;
    });
}

#[test]
fn hir_a_function_is_in_a_module() {
    hir_breaks(TWICE, "its module mod70 doesn't exist", |h| {
        fun(h, TWICE).module = ModuleId::new(70)
    });
}

#[test]
fn hir_params_are_the_first_locals() {
    hir_breaks(TWICE, "parameters aren't the first locals", |h| {
        fun(h, TWICE).locals[LocalId::new(0)].kind = LocalKind::Let;
    });
}

#[test]
fn hir_a_let_names_a_let_or_var() {
    hir_breaks(MAIN, "l0 isn't a local of the right kind", |h| {
        fun(h, MAIN).locals[LocalId::new(0)].kind = LocalKind::For
    });
}

#[test]
fn hir_let_matches_its_local() {
    hir_breaks(MAIN, "bad let of l0", |h| {
        fun(h, MAIN).locals[LocalId::new(0)].ty = TyId::BOOL
    });
}

#[test]
fn hir_return_matches_the_return_type() {
    hir_breaks(TWICE, "return doesn't match the return type", |h| {
        fun(h, TWICE).ret = TyId::UNIT
    });
}

#[test]
fn hir_asm_names_a_local() {
    hir_breaks(EXIT_WITH, "@asm names unknown l9", |h| {
        let StmtKind::Asm { operand, .. } = &mut fun(h, EXIT_WITH).body.stmts[0].kind else {
            unreachable!()
        };
        *operand = AsmOperand::Local(LocalId::new(9));
    });
}

#[test]
fn hir_asm_writes_only_a_var() {
    hir_breaks(EXIT_WITH, "@asm writes l0, which isn't a var", |h| {
        let StmtKind::Asm { op, .. } = &mut fun(h, EXIT_WITH).body.stmts[0].kind else {
            unreachable!()
        };
        *op = agc::Op::Ts;
    });
}

#[test]
fn hir_a_local_use_has_its_type() {
    hir_breaks(TWICE, "bad use of l5", |h| {
        let ExprKind::Binary { lhs, .. } = &mut twice_sum(h).kind else {
            unreachable!()
        };
        lhs.kind = ExprKind::Local(LocalId::new(5));
    });
}

#[test]
fn hir_a_callee_exists() {
    hir_breaks(MAIN, "call to unknown fn99", |h| {
        let ExprKind::Call { callee, .. } = &mut exit_call(h).kind else {
            unreachable!()
        };
        *callee = FnId::new(99);
    });
}

#[test]
fn hir_a_call_has_its_callees_type() {
    hir_breaks(MAIN, "call to fn2 has the wrong type", |h| exit_call(h).ty = TyId::INT);
}

#[test]
fn hir_each_parameter_is_given_once() {
    hir_breaks(MAIN, "call to fn2: bad parameter p0", |h| {
        let call = exit_call(h);
        let value = hir::Expr {
            kind: ExprKind::Num(agc::arith::Fixed::zero(agc::arith::Ty::INT)),
            ty: TyId::INT,
            span: call.span,
        };
        args(call).push(hir::Arg {
            param: hir::ParamIdx::new(0),
            value,
        });
    });
}

#[test]
fn hir_an_argument_has_its_parameters_type() {
    hir_breaks(MAIN, "call to fn2: argument p0 has the wrong type", |h| {
        args(exit_call(h))[0].value.ty = TyId::UNIT;
    });
}

#[test]
fn hir_every_parameter_is_given() {
    hir_breaks(MAIN, "call to fn2 is missing an argument", |h| args(exit_call(h)).clear());
}

#[test]
fn hir_binary_operands_agree() {
    hir_breaks(TWICE, "`+` or `-` has mismatched types", |h| {
        let ExprKind::Binary { rhs, .. } = &mut twice_sum(h).kind else {
            unreachable!()
        };
        rhs.ty = TyId::UNIT;
    });
}

/// `n` in twice, an `int`, at `span`.
fn n_in_twice(span: syntax::Span) -> hir::Expr {
    hir::Expr {
        kind: ExprKind::Local(LocalId::new(0)),
        ty: TyId::INT,
        span,
    }
}

#[test]
fn hir_clamp_ends_have_its_type() {
    hir_breaks(TWICE, "`clamp` has mismatched types", |h| {
        let e = twice_sum(h);
        let span = e.span;
        let lo = hir::Expr {
            kind: ExprKind::Bool(true),
            ty: TyId::BOOL,
            span,
        };
        e.kind = ExprKind::Clamp {
            value: Box::new(n_in_twice(span)),
            lo: Box::new(lo),
            hi: Box::new(n_in_twice(span)),
        };
    });
}

#[test]
fn hir_check_tests_a_bool() {
    hir_breaks(MAIN, "`check` has the wrong types", |h| {
        let e = exit_call(h);
        let span = e.span;
        let code = crate::alarm::AlarmCode::new(0o4001).unwrap();
        e.kind = ExprKind::Check {
            cond: Box::new(hir::Expr {
                kind: ExprKind::Num(agc::arith::Fixed::zero(agc::arith::Ty::INT)),
                ty: TyId::INT,
                span,
            }),
            code,
        };
        e.ty = TyId::UNIT;
    });
}

#[test]
fn hir_has_no_error_expressions() {
    hir_breaks(MAIN, "error expression", |h| {
        let StmtKind::Let { init, .. } = &mut fun(h, MAIN).body.stmts[0].kind else {
            unreachable!()
        };
        let reported = Diagnostics::new().emit(Diagnostic::unlabelled(Code::Syntax, "x", init.span));
        init.kind = ExprKind::Error(reported);
    });
}

/// main's `done` made `goto f()`.
fn goto_in_main(h: &mut Hir, f: usize) {
    let stmt = fun(h, MAIN).body.stmts.last_mut().expect("main ends in done");
    stmt.kind = StmtKind::Goto {
        state: FnId::new(f),
        args: Vec::new(),
        else_: None,
        then: hir::Then::None,
    };
}

#[test]
fn hir_a_goto_goes_to_a_state() {
    hir_breaks(MAIN, "goto to fn1, which isn't a named state", |h| goto_in_main(h, TWICE));
}

#[test]
fn hir_a_goto_gives_only_the_states_parameters() {
    hir_breaks(MAIN, "goto to fn0: bad parameter p0", |h| {
        let value = hir::Expr {
            kind: ExprKind::Num(agc::arith::Fixed::zero(agc::arith::Ty::INT)),
            ty: TyId::INT,
            span: fun(h, MAIN).span,
        };
        let stmt = fun(h, MAIN).body.stmts.last_mut().expect("main ends in done");
        stmt.kind = StmtKind::Goto {
            state: FnId::new(MAIN),
            args: vec![hir::Arg {
                param: hir::ParamIdx::new(0),
                value,
            }],
            else_: None,
            then: hir::Then::None,
        };
    });
}

#[test]
fn hir_a_sub_has_no_goto() {
    hir_breaks(TWICE, "a sub has a goto", |h| {
        let span = fun(h, TWICE).body.stmts[0].span;
        fun(h, TWICE).body.stmts.insert(
            0,
            hir::Stmt {
                kind: StmtKind::Goto {
                    state: FnId::new(MAIN),
                    args: Vec::new(),
                    else_: None,
                    then: hir::Then::None,
                },
                span,
            },
        );
    });
}

#[test]
fn hir_a_sub_has_no_goto_abort() {
    hir_breaks(TWICE, "a sub has a goto", |h| {
        let span = fun(h, TWICE).body.stmts[0].span;
        fun(h, TWICE).body.stmts.insert(
            0,
            hir::Stmt {
                kind: StmtKind::GotoRuntime {
                    state: RuntimeState::Abort,
                    alarm: AlarmCode::new(0o4001).unwrap(),
                },
                span,
            },
        );
    });
}
#[test]
fn hir_a_wait_is_a_state_of_one_time() {
    hir_breaks(
        MAIN,
        "a wait isn't a named state of one `time`, with one exit and no values",
        |h| {
            fun(h, MAIN).wait = Some(hir::Wait::For);
        },
    );
}

#[test]
fn hir_reports_every_broken_function() {
    let c = compiled();
    let mut hir = c.hir.unwrap();
    fun(&mut hir, TWICE).ret = TyId::UNIT;
    args(exit_call(&mut hir)).clear();
    let errors = hir.verify(&c.types);
    assert_reports(
        &errors,
        Where::Hir(Some(FnId::new(TWICE))),
        "return doesn't match the return type",
    );
    assert_reports(&errors, Where::Hir(Some(FnId::new(MAIN))), "missing an argument");
}

// HIR: exits and arms. fn0 is main, fn1 is hold; the arm comes after the standard library.
const EXITS: &str = "
state main () {
    let a: int = 1;
    goto hold(n: a) then {
        elapsed(k) => {
            $tests::exit_with(value: k + a);
            done;
        },
    }
}

state hold (n: int) exits { elapsed(k: int), } {
    exit elapsed(k: n);
}
";
const WAIT: usize = 1;

fn exits_breaks(body: impl FnOnce(&Hir) -> usize, what: &str, f: impl FnOnce(&mut Hir)) {
    let mut sources = SourceMap::new();
    let entry = sources.add("main.moon", EXITS);
    let c = compile(sources, entry, Options::default());
    assert!(!c.has_errors(), "{}", c.render_diagnostics());
    let mut hir = c.hir.unwrap();
    assert_eq!(hir.verify(&c.types), []);
    let at = body(&hir);
    f(&mut hir);
    assert_reports(&hir.verify(&c.types), Where::Hir(Some(FnId::new(at))), what);
}

fn the_arm(hir: &Hir) -> usize {
    hir.fns.iter().position(|f| f.arm.is_some()).expect("main's goto has an arm")
}

/// main's `goto hold(…) then { … }`.
fn then_of(hir: &mut Hir) -> &mut hir::Then {
    match &mut fun(hir, MAIN).body.stmts[1].kind {
        StmtKind::Goto { then, .. } => then,
        _ => unreachable!("main's second statement is the goto"),
    }
}

/// hold's `exit elapsed(k: n)`.
fn exit_of(hir: &mut Hir) -> (&mut hir::ExitIdx, &mut Vec<hir::Arg>) {
    match &mut fun(hir, WAIT).body.stmts[0].kind {
        StmtKind::Exit { exit, args } => (exit, args),
        _ => unreachable!("hold's statement is the exit"),
    }
}

#[test]
fn hir_a_goto_to_a_state_with_exits_has_a_then() {
    exits_breaks(
        |_| MAIN,
        "goto fn1, which has exits, has no then",
        |h| *then_of(h) = hir::Then::None,
    );
}

#[test]
fn hir_only_the_pending_return_is_passed() {
    exits_breaks(
        |_| MAIN,
        "passes on exits that aren't pending here",
        |h| *then_of(h) = hir::Then::Pass,
    );
}

#[test]
fn hir_an_arm_is_the_arm_of_its_goto() {
    exits_breaks(
        |_| MAIN,
        "isn't the arm of fn1 site1 for exit0",
        |h| {
            let hir::Then::Arms { site, .. } = then_of(h) else {
                unreachable!("main's goto has arms")
            };
            *site = hir::SiteIdx::new(1);
        },
    );
}

#[test]
fn hir_an_exit_is_declared() {
    exits_breaks(
        |_| WAIT,
        "exit exit3, which it doesn't declare",
        |h| *exit_of(h).0 = hir::ExitIdx::new(3),
    );
}

#[test]
fn hir_an_exit_gives_each_value() {
    exits_breaks(|_| WAIT, "exit exit0 is missing an argument", |h| exit_of(h).1.clear());
}

#[test]
fn hir_only_a_named_state_has_exits() {
    exits_breaks(the_arm, "only a named state has exits", |h| {
        let exits = std::mem::take(&mut fun(h, WAIT).exits);
        let arm = the_arm(h);
        fun(h, arm).exits = exits;
    });
}

#[test]
fn hir_an_arms_captures_are_its_captured_locals() {
    exits_breaks(the_arm, "its captured locals aren't its captures", |h| {
        let arm = the_arm(h);
        fun(h, arm).arm.as_mut().expect("an arm").captures.clear();
    });
}

// MIR

fn mir_breaks(body: Option<usize>, what: &str, f: impl FnOnce(&mut Mir)) {
    let c = compiled();
    let mut mir = c.mir.unwrap();
    f(&mut mir);
    assert_reports(&mir.verify(&c.types), Where::Mir(body.map(BodyId::new)), what);
}

fn body(mir: &mut Mir, b: usize) -> &mut mir::Body {
    &mut mir.bodies[BodyId::new(b)]
}

/// Statement `s` of `b`'s entry block.
fn stmt(mir: &mut Mir, b: usize, s: usize) -> &mut Stmt {
    &mut body(mir, b).blocks[mir::BlockId::new(0)].stmts[s]
}

fn term(mir: &mut Mir, b: usize) -> &mut Terminator {
    &mut body(mir, b).blocks[mir::BlockId::new(0)].term
}

fn slot(mir: &mut Mir, b: usize, s: usize) -> &mut mir::SlotDecl {
    &mut body(mir, b).slots[SlotId::new(s)]
}

// body0: s0 = 1; s2 = add s0, 2; s1 = call body1(s2); call body2(s1); done.
// body1: s1 = add s0, s0; return s1. body2: three @asm; return. main has no parameters.

#[test]
fn mir_main_is_a_job() {
    mir_breaks(None, "MAIN, job9, isn't a job", |m| m.main = hir::JobId::new(9));
}

#[test]
fn mir_dsky_is_a_job_other_than_main() {
    mir_breaks(None, "DSKY, job9, isn't a job other than MAIN", |m| {
        m.dsky = hir::JobId::new(9)
    });
    mir_breaks(None, "isn't a job other than MAIN", |m| m.dsky = m.main);
}

#[test]
fn mir_a_job_starts_at_a_state_without_parameters() {
    mir_breaks(None, "job start body1 isn't a state without parameters", |m| {
        m.jobs[m.main].start = BodyId::new(TWICE);
    });
    mir_breaks(None, "job start body9 isn't a state without parameters", |m| {
        m.jobs[m.main].start = BodyId::new(9);
    });
}

#[test]
fn mir_a_job_s_priority_is_1_to_31() {
    mir_breaks(None, "job priority 0 isn't 1 to 31", |m| m.jobs[m.main].priority = 0);
    mir_breaks(None, "job priority 32 isn't 1 to 31", |m| m.jobs[m.main].priority = 32);
}

#[test]
fn mir_a_body_is_its_functions() {
    mir_breaks(Some(MAIN), "isn't the body of its function fn0", |m| {
        m.body_of[FnId::new(0)] = BodyId::new(1);
    });
}

#[test]
fn mir_params_are_the_first_slots() {
    mir_breaks(Some(TWICE), "parameters aren't the first slots", |m| {
        slot(m, TWICE, 0).kind = SlotKind::Temp;
    });
}

#[test]
fn mir_a_body_has_an_entry_block() {
    mir_breaks(Some(EXIT_WITH), "no entry block", |m| {
        body(m, EXIT_WITH).blocks = IndexVec::new()
    });
}

/// Adds a `var` of type `ty` to the program, after the stdlib's, and returns it.
fn add_global(m: &mut Mir, ty: TyId) -> hir::GlobalId {
    let span = m.bodies[BodyId::new(MAIN)].span;
    m.globals.push(mir::Global {
        name: Symbol::new(0),
        ty,
        init: Vec::new(),
        span,
        pad: false,
        stdlib: false,
    })
}

#[test]
fn mir_a_var_first_value_is_of_its_parts() {
    let first = |init: Vec<(u32, mir::Const)>| {
        move |m: &mut Mir| {
            let g = add_global(m, TyId::INT);
            m.globals[g].init = init;
        }
    };
    let what = "first value has";
    mir_breaks(None, what, first(vec![(0, mir::Const::Bool(true))]));
    mir_breaks(
        None,
        what,
        first(vec![(1, mir::Const::Num(agc::arith::Fixed::zero(agc::arith::Ty::INT)))]),
    );
    mir_breaks(
        None,
        what,
        first(vec![
            (0, mir::Const::Num(agc::arith::Fixed::zero(agc::arith::Ty::INT))),
            (0, mir::Const::Num(agc::arith::Fixed::zero(agc::arith::Ty::INT))),
        ]),
    );
}

#[test]
fn mir_a_store_to_a_var_has_its_type() {
    mir_breaks(Some(MAIN), "has the wrong type", |m| {
        let g = add_global(m, TyId::INT);
        let span = m.bodies[BodyId::new(MAIN)].span;
        let value = mir::Operand::Const(mir::Const::Bool(true));
        body(m, MAIN).blocks[mir::BlockId::new(0)]
            .stmts
            .insert(0, Stmt::StoreGlobal { global: g, value, span });
    });
}

#[test]
fn mir_a_read_of_a_var_has_its_type() {
    mir_breaks(Some(MAIN), "assignment to s0 has the wrong type", |m| {
        let g = add_global(m, TyId::BOOL);
        let Stmt::Assign { rv, .. } = stmt(m, MAIN, 0) else {
            unreachable!()
        };
        *rv = Rvalue::Global(g);
    });
    mir_breaks(Some(MAIN), "no global", |m| {
        let none = hir::GlobalId::new(m.globals.len());
        let Stmt::Assign { rv, .. } = stmt(m, MAIN, 0) else {
            unreachable!()
        };
        *rv = Rvalue::Global(none);
    });
}

#[test]
fn mir_slots_exist() {
    mir_breaks(Some(MAIN), "unknown slot s9", |m| {
        let Stmt::Assign { dst, .. } = stmt(m, MAIN, 0) else {
            unreachable!()
        };
        *dst = Place::Slot(SlotId::new(9));
    });
}

#[test]
fn mir_a_part_is_inside_its_slot() {
    mir_breaks(Some(MAIN), "s0[1] isn't a part of s0", |m| {
        let Stmt::Assign { dst, .. } = stmt(m, MAIN, 0) else {
            unreachable!()
        };
        *dst = Place::Part(Part {
            slot: SlotId::new(0),
            word: 1,
            ty: TyId::INT,
        });
    });
}

#[test]
fn mir_parameters_are_never_assigned() {
    mir_breaks(Some(TWICE), "writes parameter s0", |m| {
        let Stmt::Assign { dst, .. } = stmt(m, TWICE, 0) else {
            unreachable!()
        };
        *dst = Place::Slot(SlotId::new(0));
    });
}

#[test]
fn mir_an_assignment_has_its_slots_type() {
    mir_breaks(Some(MAIN), "assignment to s0 has the wrong type", |m| {
        slot(m, MAIN, 0).ty = TyId::UNIT
    });
}

#[test]
fn mir_a_callee_exists() {
    mir_breaks(Some(MAIN), "call to unknown body99", |m| {
        let Stmt::Call { callee, .. } = stmt(m, MAIN, 2) else {
            unreachable!()
        };
        *callee = BodyId::new(99);
    });
}

#[test]
fn mir_a_call_gives_every_parameter() {
    mir_breaks(Some(MAIN), "call to body1 has the wrong number of arguments", |m| {
        let Stmt::Call { args, .. } = stmt(m, MAIN, 2) else {
            unreachable!()
        };
        args.clear();
    });
}

#[test]
fn mir_a_result_slot_matches_the_return_type() {
    mir_breaks(Some(MAIN), "call to body2: result slot doesn't match its return type", |m| {
        let Stmt::Call { dst, .. } = stmt(m, MAIN, 3) else {
            unreachable!()
        };
        *dst = Some(SlotId::new(2));
    });
}

#[test]
fn mir_a_result_slot_has_the_return_type() {
    mir_breaks(Some(MAIN), "call to body1: result slot has the wrong type", |m| {
        slot(m, MAIN, 1).ty = TyId::ERROR;
    });
}

#[test]
fn mir_an_argument_has_its_parameters_type() {
    mir_breaks(Some(MAIN), "call to body2: an argument has the wrong type", |m| {
        slot(m, EXIT_WITH, 0).ty = TyId::ERROR;
    });
}

#[test]
fn mir_asm_names_a_slot() {
    mir_breaks(Some(EXIT_WITH), "unknown slot s9", |m| {
        let Stmt::Asm { operand, .. } = stmt(m, EXIT_WITH, 0) else {
            unreachable!()
        };
        *operand = mir::AsmOperand::Slot(SlotId::new(9));
    });
}

#[test]
fn mir_a_state_never_returns() {
    mir_breaks(Some(MAIN), "a state returns", |m| {
        let Terminator::Done { span } = *term(m, MAIN) else {
            unreachable!()
        };
        *term(m, MAIN) = Terminator::Return { value: None, span };
    });
}

#[test]
fn mir_a_sub_is_never_done() {
    mir_breaks(Some(EXIT_WITH), "a sub is done", |m| {
        let Terminator::Return { span, .. } = *term(m, EXIT_WITH) else {
            unreachable!()
        };
        *term(m, EXIT_WITH) = Terminator::Done { span };
    });
}

fn goto_state(m: &mut Mir, b: usize, to: usize, args: Vec<mir::Operand>) {
    let span = term(m, b).span();
    *term(m, b) = Terminator::GotoState {
        state: BodyId::new(to),
        args,
        span,
    };
}

#[test]
fn mir_a_goto_goes_to_a_state() {
    mir_breaks(Some(MAIN), "goto to body1, which isn't a state", |m| {
        goto_state(m, MAIN, TWICE, Vec::new())
    });
}

#[test]
fn mir_a_sub_has_no_goto() {
    mir_breaks(Some(EXIT_WITH), "a sub has a goto", |m| {
        goto_state(m, EXIT_WITH, MAIN, Vec::new())
    });
}

#[test]
fn mir_a_sub_has_no_goto_restart() {
    mir_breaks(Some(EXIT_WITH), "a sub has a goto", |m| {
        let span = term(m, EXIT_WITH).span();
        *term(m, EXIT_WITH) = Terminator::GotoRuntime {
            state: RuntimeState::Restart,
            alarm: AlarmCode::new(0o4001).unwrap(),
            span,
        };
    });
}
#[test]
fn mir_a_goto_gives_the_states_parameters() {
    mir_breaks(Some(MAIN), "goto to body0 has the wrong number of arguments", |m| {
        goto_state(m, MAIN, MAIN, vec![mir::Operand::Slot(SlotId::new(0))]);
    });
}

/// main's first `n` slots made its parameters.
fn main_params(m: &mut Mir, n: usize) {
    body(m, MAIN).param_count = u32::try_from(n).unwrap();
    for i in 0..n {
        slot(m, MAIN, i).kind = SlotKind::Param(Symbol::new(0));
    }
}

#[test]
fn mir_a_goto_argument_has_its_parameters_type() {
    mir_breaks(Some(MAIN), "goto to body0: an argument has the wrong type", |m| {
        main_params(m, 1);
        goto_state(m, MAIN, MAIN, vec![mir::Operand::Const(mir::Const::Bool(true))]);
    });
}

#[test]
fn mir_a_goto_to_itself_reads_no_other_parameter() {
    mir_breaks(Some(MAIN), "goto to body0: argument 0 reads another of its parameters", |m| {
        main_params(m, 2);
        let args = vec![mir::Operand::Slot(SlotId::new(1)), mir::Operand::Slot(SlotId::new(0))];
        goto_state(m, MAIN, MAIN, args);
    });
}

#[test]
fn mir_only_a_state_reads_in_place() {
    mir_breaks(Some(TWICE), "reads in place what aren't a state's parameters", |m| {
        let at = mir::InPlace {
            body: BodyId::new(MAIN),
            slot: SlotId::new(0),
        };
        body(m, TWICE).in_place = vec![at];
    });
}

#[test]
fn mir_a_parameter_is_read_in_place_from_another_body() {
    mir_breaks(
        Some(MAIN),
        "s0 is read in place from body0's s0, which isn't kept there",
        |m| {
            main_params(m, 1);
            let at = mir::InPlace {
                body: BodyId::new(MAIN),
                slot: SlotId::new(0),
            };
            body(m, MAIN).in_place = vec![at];
        },
    );
}

#[test]
fn mir_a_parameter_read_in_place_has_its_type() {
    mir_breaks(Some(MAIN), "s0 is read in place from a slot of another type", |m| {
        main_params(m, 1);
        slot(m, TWICE, 0).ty = TyId::ERROR;
        let at = mir::InPlace {
            body: BodyId::new(TWICE),
            slot: SlotId::new(0),
        };
        body(m, MAIN).in_place = vec![at];
    });
}

#[test]
fn mir_a_return_matches_the_return_type() {
    mir_breaks(Some(TWICE), "return doesn't match the return type", |m| {
        let Terminator::Return { value, .. } = term(m, TWICE) else {
            unreachable!()
        };
        *value = None;
    });
}

#[test]
fn mir_a_return_value_has_the_return_type() {
    mir_breaks(Some(TWICE), "return value has the wrong type", |m| {
        slot(m, TWICE, 1).ty = TyId::ERROR
    });
}

#[test]
fn mir_only_numbers_are_negated() {
    mir_breaks(Some(MAIN), "true isn't a number", |m| {
        let Stmt::Assign { rv, .. } = stmt(m, MAIN, 0) else {
            unreachable!()
        };
        *rv = Rvalue::Neg(mir::Operand::Const(mir::Const::Bool(true)));
    });
}

#[test]
fn mir_errors_name_their_block() {
    let c = compiled();
    let mut mir = c.mir.unwrap();
    let Terminator::Return { span, .. } = *term(&mut mir, EXIT_WITH) else {
        unreachable!()
    };
    *term(&mut mir, EXIT_WITH) = Terminator::Done { span };
    let errors = mir.verify(&c.types);
    assert_eq!(errors.len(), 1, "{errors:#?}");
    assert_eq!(errors[0].block, Some(mir::BlockId::new(0)));
}

#[test]
fn mir_a_call_never_writes_a_parameter() {
    mir_breaks(Some(TWICE), "writes parameter s0", |m| {
        let span = term(m, TWICE).span();
        *stmt(m, TWICE, 0) = Stmt::Call {
            dst: Some(SlotId::new(0)),
            callee: BodyId::new(TWICE),
            args: vec![mir::Operand::Slot(SlotId::new(0))],
            span,
        };
    });
}

#[test]
fn mir_asm_never_writes_a_parameter() {
    mir_breaks(Some(TWICE), "writes parameter s0", |m| {
        let span = term(m, TWICE).span();
        *stmt(m, TWICE, 0) = Stmt::Asm {
            op: agc::isa::Op::Ts,
            operand: mir::AsmOperand::Slot(SlotId::new(0)),
            effect: crate::effect::Effect::Once,
            span,
        };
    });
}

#[test]
fn mir_no_reachable_block_ends_in_unreachable() {
    mir_breaks(Some(MAIN), "a reachable block ends in unreachable", |m| {
        let span = term(m, MAIN).span();
        *term(m, MAIN) = Terminator::Unreachable { span };
    });
}

#[test]
fn mir_a_target_exists() {
    mir_breaks(Some(MAIN), "goes to unknown bb9", |m| {
        let span = term(m, MAIN).span();
        *term(m, MAIN) = Terminator::Goto {
            target: mir::BlockId::new(9),
            span,
        };
    });
}

fn branch_on(m: &mut Mir, b: usize, cond: Cond) {
    let span = term(m, b).span();
    let entry = mir::BlockId::new(0);
    *term(m, b) = Terminator::Branch {
        cond,
        then: entry,
        else_: entry,
        span,
    };
}

#[test]
fn mir_a_branch_tests_a_bool() {
    mir_breaks(Some(MAIN), "a branch tests something that isn't a bool", |m| {
        branch_on(m, MAIN, Cond::Test(mir::Operand::Slot(SlotId::new(0))));
    });
}

#[test]
fn mir_compared_operands_agree() {
    mir_breaks(Some(MAIN), "a comparison's operands have different types", |m| {
        slot(m, MAIN, 1).ty = TyId::BOOL;
        let (l, r) = (mir::Operand::Slot(SlotId::new(0)), mir::Operand::Slot(SlotId::new(1)));
        branch_on(m, MAIN, Cond::Compare { op: CmpOp::Eq, l, r });
    });
}

#[test]
fn mir_bools_have_no_order() {
    mir_breaks(Some(MAIN), "`<` can't compare its operands' type", |m| {
        slot(m, MAIN, 0).ty = TyId::BOOL;
        let l = mir::Operand::Slot(SlotId::new(0));
        branch_on(
            m,
            MAIN,
            Cond::Compare {
                op: CmpOp::Lt,
                l,
                r: mir::Operand::Const(mir::Const::Bool(true)),
            },
        );
    });
}

/// Breaks `EXITS`'s MIR: `f` gets hold and the block that ends in its `exit`.
fn exit_breaks(what: &str, f: impl FnOnce(&mut mir::Body, mir::BlockId)) {
    let mut sources = SourceMap::new();
    let entry = sources.add("main.moon", EXITS);
    let c = compile(sources, entry, Options::default());
    assert!(!c.has_errors(), "{}", c.render_diagnostics());
    let mut mir = c.mir.unwrap();
    assert_eq!(mir.verify(&c.types), []);
    let hold = body(&mut mir, WAIT);
    let at = hold
        .blocks
        .iter_enumerated()
        .find_map(|(i, b)| matches!(b.term, Terminator::Exit { .. }).then_some(i))
        .expect("hold ends in its exit");
    f(hold, at);
    assert_reports(&mir.verify(&c.types), Where::Mir(Some(BodyId::new(WAIT))), what);
}

/// The site and blocks of the `exit` that ends `at`.
fn exit_at(hold: &mut mir::Body, at: mir::BlockId) -> (&mut mir::Operand, &mut Vec<mir::BlockId>) {
    match &mut hold.blocks[at].term {
        Terminator::Exit { site, blocks, .. } => (site, blocks),
        _ => unreachable!("`at` ends in the exit"),
    }
}

#[test]
fn mir_an_exit_dispatches_on_an_int() {
    exit_breaks("an exit dispatches on something that isn't an int", |hold, at| {
        *exit_at(hold, at).0 = mir::Operand::Const(mir::Const::Bool(true));
    });
}

#[test]
fn mir_an_exit_goes_only_to_its_arms_gotos() {
    exit_breaks("which has statements", |hold, at| {
        let first = exit_at(hold, at).1[0];
        let span = hold.span;
        let value = mir::Operand::Const(mir::Const::Bool(true));
        hold.blocks[first].stmts.push(Stmt::SetRaw { slot: 0, value, span });
    });
    exit_breaks("whose goto isn't into another arm", |hold, at| {
        let blocks = exit_at(hold, at).1;
        blocks.push(blocks[0]);
    });
}
// MIR and LIR: the loops' bounds, on a `for` round a `while`.
const LOOPS: &str = "
state main () {
    var total: int = 0;
    for i in 0..3 {
        var n: int = 0;
        while n < i bound 4 {
            n = n + 1;
        }
        total = total + n;
    }
    $tests::exit_with(value: total);
    done;
}
";

fn loops_compiled() -> Compilation {
    let mut sources = SourceMap::new();
    let entry = sources.add("main.moon", LOOPS);
    let c = compile(sources, entry, Options::default());
    assert!(!c.has_errors(), "{}", c.render_diagnostics());
    c
}

/// Breaks `main`'s MIR: `f` gets the body and its loops' indices, the `while` then the `for`.
fn loop_breaks(what: &str, f: impl FnOnce(&mut mir::Body)) {
    let c = loops_compiled();
    let mut mir = c.mir.unwrap();
    assert_eq!(mir.verify(&c.types), []);
    let main = body(&mut mir, 0);
    assert!(matches!(
        main.loops[..],
        [
            mir::LoopBound {
                kind: mir::LoopKind::While { .. },
                ..
            },
            mir::LoopBound {
                kind: mir::LoopKind::For { .. },
                ..
            }
        ]
    ));
    f(main);
    assert_reports(&mir.verify(&c.types), Where::Mir(Some(BodyId::new(0))), what);
}

#[test]
fn mir_a_loop_has_the_back_edges_its_shape_allows() {
    loop_breaks("4 back edges, where its shape allows 3", |main| main.loops[1].back_edges += 1);
    loop_breaks("5 back edges, where its shape allows 4", |main| main.loops[0].back_edges += 1);
}

#[test]
fn mir_a_for_counts_up_to_its_end() {
    loop_breaks("its range 3..0 is empty", |main| {
        main.loops[1].kind = mir::LoopKind::For {
            counter: SlotId::new(1),
            lo: 3,
            hi: 0,
        };
    });
    loop_breaks("isn't started at 1 and stepped by 1", |main| {
        main.loops[1].kind = mir::LoopKind::For {
            counter: SlotId::new(1),
            lo: 1,
            hi: 4,
        };
        main.loops[1].back_edges = 3;
    });
}

#[test]
fn mir_a_while_counts_down_from_at_least_1() {
    // Counting down from −4, the counter wraps before it reaches 0: the body runs some 32000
    // times, not 4.
    loop_breaks("its bound -4 is under 1", |main| {
        let mir::LoopKind::While { left, .. } = main.loops[0].kind else {
            unreachable!()
        };
        main.loops[0].kind = mir::LoopKind::While { left, bound: -4 };
        let start = main
            .blocks
            .iter_mut()
            .flat_map(|b| b.stmts.iter_mut())
            .find(|s| matches!(s, Stmt::Assign { dst: Place::Slot(d), rv: Rvalue::Use(k), .. } if *d == left && *k == mir::Operand::int(4)))
            .expect("the `while`'s start");
        let Stmt::Assign { rv, .. } = start else { unreachable!() };
        *rv = Rvalue::Use(mir::Operand::int(-4));
    });
}

#[test]
fn mir_a_loops_back_edge_goes_to_its_head() {
    loop_breaks("doesn't go to the head", |main| main.loops[0].back = main.loops[1].back);
}

#[test]
fn mir_a_loops_counter_is_written_only_by_its_start_and_step() {
    loop_breaks("has 3 writes, not 2", |main| {
        let back = main.loops[0].back;
        let span = main.blocks[back].stmts[0].span();
        main.blocks[back].stmts.push(Stmt::Assign {
            dst: Place::Slot(SlotId::new(3)),
            rv: Rvalue::Use(mir::Operand::int(4)),
            span,
        });
    });
}

#[test]
fn mir_a_loops_step_is_only_after_its_test() {
    // The `while`'s test leaves when the counter is 0; testing for 1 lets it go round once more.
    loop_breaks("doesn't leave the loop when s3 is 0", |main| {
        let test = main
            .blocks
            .iter_mut()
            .find(|b| matches!(b.term, Terminator::Branch { cond: Cond::Compare { r, .. }, .. } if r == mir::Operand::int(0)))
            .expect("the `while`'s test");
        let Terminator::Branch {
            cond: Cond::Compare { r, .. },
            ..
        } = &mut test.term
        else {
            unreachable!()
        };
        *r = mir::Operand::int(1);
    });
}

#[test]
fn lir_a_loops_head_is_one_of_its_labels() {
    let mut lir = loops_compiled().lir.unwrap();
    assert_eq!(lir.verify(), []);
    let main = &mut lir.instances[InstanceId::new(0)];
    main.loops[0].head = Label::Block(InstanceId::new(0), mir::BlockId::new(6));
    assert_reports(
        &lir.verify(),
        Where::Lir(Some(InstanceId::new(0))),
        "a loop's head isn't one of its block labels",
    );
}

// LIR

fn lir_breaks(instance: Option<usize>, what: &str, f: impl FnOnce(&mut Lir)) {
    let mut lir = compiled().lir.unwrap();
    f(&mut lir);
    assert_reports(&lir.verify(), Where::Lir(instance.map(InstanceId::new)), what);
}

/// The first instruction in `items` that `pick` says yes to.
fn insn(items: &mut [Item], pick: impl Fn(&Operand) -> bool) -> &mut Operand {
    items
        .iter_mut()
        .find_map(|item| match item {
            Item::Insn { operand, .. } if pick(operand) => Some(operand),
            _ => None,
        })
        .expect("an instruction like that")
}

fn items(lir: &mut Lir, i: usize) -> &mut Vec<Item> {
    &mut lir.instances[InstanceId::new(i)].items
}

#[test]
fn lir_main_is_the_first_row() {
    lir_breaks(None, "the first job isn't MAIN's row", |l| l.jobs[0].row = Row::of(1));
    lir_breaks(None, "row 2 is in the job table's row 1", |l| l.jobs[0].row = Row::of(1));
}

#[test]
fn lir_dsky_is_the_second_row() {
    lir_breaks(None, "the second job isn't DSKY's row", |l| l.jobs[1].row = Row::of(2));
}

#[test]
fn lir_labels_exist() {
    lir_breaks(Some(MAIN), "`TC i999` is malformed", |l| {
        let op = insn(items(l, MAIN), |o| matches!(o, Operand::Label(Label::Entry(_))));
        *op = Operand::Label(Label::Entry(InstanceId::new(999)));
    });
}

/// Puts `op operand` first in main's code, after its label.
fn insert(l: &mut Lir, op: agc::Op, operand: Operand) {
    let span = l.instances[InstanceId::new(MAIN)].span;
    items(l, MAIN).insert(1, Item::Insn { op, operand, span });
}

#[test]
fn lir_only_a_save_routine_writes_a_resume_word() {
    let what = "`TS JWORD(1)`, but only a save routine's `TS` touches a resume word";
    lir_breaks(Some(MAIN), what, |l| insert(l, agc::Op::Ts, Operand::ResumeWord(Row::MAIN)));
}

/// Adds a one-word `var` to the program, after the stdlib's, written by `writer`; returns it.
fn add_lir_global(l: &mut Lir, writer: Option<lir::Writer>) -> hir::GlobalId {
    l.globals.push(lir::Global {
        name: Symbol::new(0),
        words: 1,
        init: vec![ConstId::new(0)],
        copy: writer.is_some(),
        writers: writer.into_iter().collect(),
        pad: None,
    })
}

#[test]
fn lir_only_the_writer_uses_a_working_copy() {
    let what = "+0`, another context's working copy";
    lir_breaks(Some(MAIN), what, |l| {
        // MAIN writes it, and its code is moved to the interrupt context.
        let g = add_lir_global(l, Some(lir::Writer::Job(Row::MAIN)));
        l.instances[InstanceId::new(MAIN)].context = lir::Context::Interrupt;
        insert(l, agc::Op::Ca, Operand::WorkingCopy { global: g, word: 0 });
    });
}

#[test]
fn lir_interrupt_code_never_yields() {
    let what = "interrupt code yields";
    use agc::runtime::Symbol;
    for symbol in [
        Symbol::Newjob,
        Symbol::Chang1,
        Symbol::Sleepjob,
        Symbol::Jobsleep,
        Symbol::Endofjob,
    ] {
        lir_breaks(Some(MAIN), what, |l| {
            l.instances[InstanceId::new(MAIN)].context = lir::Context::Interrupt;
            insert(l, agc::Op::Tc, Operand::Runtime(symbol));
        });
    }
}

#[test]
fn lir_only_a_sub_has_a_shared_copy() {
    lir_breaks(Some(MAIN), "only a sub has a shared copy", |l| {
        l.instances[InstanceId::new(MAIN)].context = lir::Context::Shared;
    });
}

#[test]
fn lir_a_shared_sub_names_only_shared_words() {
    lir_breaks(Some(TWICE), "a shared sub names i0.s0, a context's own word", |l| {
        l.instances[InstanceId::new(TWICE)].context = lir::Context::Shared;
        let span = l.instances[InstanceId::new(TWICE)].span;
        let main_s0 = Operand::Slot(lir::SlotRef {
            instance: InstanceId::new(MAIN),
            slot: lir::FrameSlot::Mir(mir::SlotId::new(0)),
            word: 0,
        });
        items(l, TWICE).insert(
            1,
            Item::Insn {
                op: agc::Op::Ca,
                operand: main_s0,
                span,
            },
        );
    });
}

/// Makes TWICE, which MAIN calls, a shared sub that reads the working copy of a `var` `writer`
/// stores to.
fn shared_reads_copy(l: &mut Lir, writer: lir::Writer) {
    let g = add_lir_global(l, Some(writer));
    l.instances[InstanceId::new(TWICE)].context = lir::Context::Shared;
    let span = l.instances[InstanceId::new(TWICE)].span;
    let op = agc::Op::Ca;
    let operand = Operand::WorkingCopy { global: g, word: 0 };
    items(l, TWICE).insert(1, Item::Insn { op, operand, span });
}

#[test]
fn lir_a_shared_sub_uses_a_working_copy_only_if_each_caller_writes_it() {
    // Every job that calls it writes the var: their copy is its own (10e8's p66 valves()).
    let mut lir = compiled().lir.unwrap();
    shared_reads_copy(&mut lir, lir::Writer::Job(Row::MAIN));
    // (The fixture's TWICE names MAIN's own words, which a shared sub can't: only the copy matters.)
    assert!(!lir.verify().iter().any(|e| e.what.contains("working copy")));
    // MAIN calls it, and only DSKY writes the var.
    lir_breaks(Some(TWICE), "+0`, another context's working copy", |l| {
        shared_reads_copy(l, lir::Writer::Job(Row::DSKY));
    });
}

#[test]
fn lir_a_shared_sub_never_yields() {
    lir_breaks(Some(TWICE), "a shared sub yields", |l| {
        l.instances[InstanceId::new(TWICE)].context = lir::Context::Shared;
        let span = l.instances[InstanceId::new(TWICE)].span;
        let chang1 = Operand::Runtime(agc::runtime::Symbol::Chang1);
        items(l, TWICE).insert(
            1,
            Item::Insn {
                op: agc::Op::Tc,
                operand: chang1,
                span,
            },
        );
    });
}

#[test]
fn lir_a_shared_sub_may_end_its_job() {
    // A trap's end under --verify-analyses: the job never comes back to the sub's words.
    let mut lir = compiled().lir.unwrap();
    lir.instances[InstanceId::new(TWICE)].context = lir::Context::Shared;
    let span = lir.instances[InstanceId::new(TWICE)].span;
    let end = Operand::Runtime(agc::runtime::Symbol::Endofjob);
    items(&mut lir, TWICE).insert(
        1,
        Item::Insn {
            op: agc::Op::Tcf,
            operand: end,
            span,
        },
    );
    assert!(!lir.verify().iter().any(|e| e.what.contains("yields")));
}

#[test]
fn lir_a_task_s_var_is_at_most_two_words() {
    lir_breaks(None, "is a task's, and 3 words", |l| {
        let g = add_lir_global(l, Some(lir::Writer::Task(lir::TaskRow::of(0))));
        let global = &mut l.globals[g];
        global.words = 3;
        global.init = vec![ConstId::new(0); 3];
    });
}

#[test]
fn lir_a_pad_var_has_no_first_value() {
    lir_breaks(None, "is a pad var with a first value", |l| {
        let g = add_lir_global(l, None);
        l.globals[g].pad = Some(Vec::new());
    });
}

#[test]
fn lir_a_var_s_writers_are_all_jobs_or_all_tasks() {
    lir_breaks(None, "is written by both jobs and tasks", |l| {
        let g = add_lir_global(l, Some(lir::Writer::Job(Row::MAIN)));
        l.globals[g].writers.push(lir::Writer::Task(lir::TaskRow::of(0)));
    });
}

#[test]
fn lir_only_a_save_routine_writes_a_var() {
    let what = "+0`, but only its writer's save routines write a `var`";
    lir_breaks(Some(MAIN), what, |l| {
        let g = add_lir_global(l, Some(lir::Writer::Job(Row::MAIN)));
        insert(l, agc::Op::Ts, Operand::Global { global: g, word: 0 });
    });
}

#[test]
fn lir_a_resume_word_is_a_job_s() {
    lir_breaks(Some(MAIN), "`CA JWORD(3)` is malformed", |l| {
        insert(l, agc::Op::Ca, Operand::ResumeWord(Row::of(2)));
    });
}

#[test]
fn lir_save_takes_a_save_routine() {
    lir_breaks(Some(MAIN), "the CADR of i1, which isn't a save routine", |l| {
        insert(l, agc::Op::Caf, Operand::Cadr(Label::Entry(InstanceId::new(TWICE))));
    });
}

#[test]
fn lir_a_point_resumes_at_a_state() {
    lir_breaks(None, "row 1's point 1 resumes at i1, which isn't a state", |l| {
        l.jobs[0].resume.labels_mut()[0] = Label::Entry(InstanceId::new(TWICE));
    });
}

#[test]
fn lir_a_point_resumes_only_at_an_entry() {
    lir_breaks(
        None,
        "row 1's point 1 resumes at i0.bb0.checkpoint, which isn't a state",
        |l| {
            l.jobs[0].resume.labels_mut()[0] = Label::Checkpoint(InstanceId::new(MAIN), mir::BlockId::new(0));
        },
    );
}

#[test]
fn lir_only_subs_have_a_call_header() {
    lir_breaks(Some(MAIN), "only a sub's frame has a call header", |l| {
        l.instances[InstanceId::new(MAIN)].frame.header = Some(CallHeader {
            ret_words: 0,
            far: false,
        });
    });
}

#[test]
fn lir_a_body_starts_with_its_entry_label() {
    lir_breaks(Some(TWICE), "doesn't start with its entry label", |l| {
        items(l, TWICE).remove(0);
    });
}

#[test]
fn lir_a_slot_is_in_its_frame() {
    lir_breaks(Some(MAIN), "`XCH i0.ra` is malformed", |l| {
        let op = insn(items(l, MAIN), |o| matches!(o, Operand::Slot(_)));
        *op = Operand::Slot(SlotRef {
            instance: InstanceId::new(MAIN),
            slot: FrameSlot::ReturnAddress,
            word: 0,
        });
    });
}

#[test]
fn lir_constants_exist() {
    lir_breaks(Some(MAIN), "`CAF k0` is malformed", |l| l.consts = IndexVec::new());
}

#[test]
fn lir_an_operand_is_the_kind_its_op_takes() {
    lir_breaks(Some(MAIN), "`TC k0` is malformed", |l| {
        let op = insn(items(l, MAIN), |o| matches!(o, Operand::Label(Label::Entry(_))));
        *op = Operand::Const(ConstId::new(0));
    });
}

#[test]
fn lir_a_label_is_defined_once() {
    lir_breaks(Some(MAIN), "i0 is defined twice", |l| {
        items(l, MAIN).push(Item::Label(Label::Entry(InstanceId::new(MAIN))));
    });
}

#[test]
fn lir_a_body_defines_only_its_own_labels() {
    lir_breaks(Some(MAIN), "defines i1.bb7, which isn't its own", |l| {
        items(l, MAIN).insert(1, Item::Label(Label::Block(InstanceId::new(TWICE), mir::BlockId::new(7))));
    });
}

#[test]
fn lir_data_follows_a_check_failure() {
    lir_breaks(Some(MAIN), "data that doesn't follow a call that reads it", |l| {
        items(l, MAIN).insert(1, Item::Data(agc::Word::from_bits(0o3001)));
    });
}

#[test]
fn lir_only_a_state_has_checkpoints() {
    lir_breaks(Some(TWICE), "only a state and a task's `run` have checkpoints", |l| {
        let at = InstanceId::new(TWICE);
        l.instances[at]
            .items
            .insert(1, Item::Label(Label::Checkpoint(at, mir::BlockId::new(0))));
    });
}

#[test]
fn lir_a_body_never_runs_off_its_end() {
    lir_breaks(Some(TWICE), "can run off its end", |l| {
        items(l, TWICE).pop();
    });
}

// LIR: an exit with two sites, which dispatches through a table.
const TWO_SITES: &str = "
state main () {
    goto hold(n: 1) then {
        elapsed(k) => {
            goto again(k: k);
        },
    }
}

state again (k: int) {
    goto hold(n: k) then {
        elapsed(j) => {
            $tests::exit_with(value: j);
            done;
        },
    }
}

state hold (n: int) exits { elapsed(k: int), } {
    exit elapsed(k: n);
}
";

/// Breaks `TWO_SITES`'s LIR: `f` gets the items of hold, the instance with the table.
fn table_breaks(what: &str, f: impl FnOnce(&mut Vec<Item>)) {
    let mut sources = SourceMap::new();
    let entry = sources.add("main.moon", TWO_SITES);
    let c = compile(sources, entry, Options::default());
    assert!(!c.has_errors(), "{}", c.render_diagnostics());
    let mut lir = c.lir.unwrap();
    assert_eq!(lir.verify(), []);
    let hold = lir
        .instances
        .iter_enumerated()
        .find_map(|(id, i)| i.items.iter().any(|item| matches!(item, Item::Cadr(_))).then_some(id))
        .expect("hold has a table");
    f(&mut lir.instances[hold].items);
    assert_reports(&lir.verify(), Where::Lir(Some(hold)), what);
}

#[test]
fn lir_a_table_holds_save_routines() {
    table_breaks("which isn't one of its save routines", |items| {
        let Some(Item::Cadr(label)) = items.iter_mut().find(|item| matches!(item, Item::Cadr(_))) else {
            unreachable!()
        };
        *label = Label::Entry(InstanceId::new(0));
    });
    table_breaks("a table word that isn't in a table", |items| {
        let at = items.iter().position(|item| matches!(item, Item::Cadr(_))).unwrap();
        items.insert(at, Item::Fits);
    });
}

#[test]
fn lir_an_exit_dispatches_through_index_caf_save() {
    let what = "outside an exit's dispatch: `INDEX`, `CAF` of its table, `TC SAVE`";
    let index = |items: &[Item]| {
        items
            .iter()
            .position(|item| matches!(item, Item::Insn { op: agc::Op::Index, .. }))
            .unwrap()
    };
    // The CAF of the table, with no INDEX before it.
    table_breaks(what, |items| {
        items.remove(index(items));
    });
    // An INDEX before something else.
    table_breaks(what, |items| {
        let at = index(items);
        items.swap(at, at + 1);
    });
}

fn two_sites() -> Compilation {
    let mut sources = SourceMap::new();
    let entry = sources.add("main.moon", TWO_SITES);
    let c = compile(sources, entry, Options::default());
    assert!(!c.has_errors(), "{}", c.render_diagnostics());
    c
}

#[test]
fn mir_an_exits_blocks_are_its_sites_in_order() {
    let c = two_sites();
    let mut mir = c.mir.unwrap();
    assert_eq!(mir.verify(&c.types), []);
    let (hold, at) = mir
        .bodies
        .iter_enumerated()
        .find_map(|(id, b)| {
            b.blocks
                .iter_enumerated()
                .find_map(|(i, b)| matches!(b.term, Terminator::Exit { .. }).then_some((id, i)))
        })
        .expect("hold ends in its exit");
    exit_at(&mut mir.bodies[hold], at).1.swap(0, 1);
    assert_reports(
        &mir.verify(&c.types),
        Where::Mir(Some(hold)),
        "goes into the arm of another site",
    );
}

/// Breaks `TWO_SITES`'s LIR for [`crate::lower::verify_exits`], which must then report `what`:
/// `f` gets the LIR, hold (the instance with the table), the indices of its table's rows in its
/// items, and each `CAF` of a site's number before the store into hold's `$site` (its instance
/// and index).
fn exits_break(what: &str, f: impl FnOnce(&mut Lir, InstanceId, &[usize], &[(InstanceId, usize)])) {
    let mut c = two_sites();
    let mut lir = c.lir.take().unwrap();
    let mir = c.mir.as_ref().unwrap();
    assert_eq!(crate::lower::verify_exits(&lir, mir, c.facts.as_ref().unwrap()), []);
    let hold = lir
        .instances
        .iter_enumerated()
        .find_map(|(id, i)| i.items.iter().any(|item| matches!(item, Item::Cadr(_))).then_some(id))
        .expect("hold has a table");
    let rows: Vec<usize> = lir.instances[hold]
        .items
        .iter()
        .enumerate()
        .filter_map(|(i, item)| matches!(item, Item::Cadr(_)).then_some(i))
        .collect();
    assert_eq!(rows.len(), 2, "a row a site");
    let site = mir.bodies[lir.instances[hold].body]
        .saved_params()
        .last()
        .expect("hold has $site");
    let into = Operand::Slot(SlotRef {
        instance: hold,
        slot: FrameSlot::Mir(site),
        word: 0,
    });
    let into = &into;
    let writes: Vec<(InstanceId, usize)> = lir
        .instances
        .iter_enumerated()
        .flat_map(|(id, body)| {
            body.items.windows(2).enumerate().filter_map(move |(i, pair)| match pair {
                [
                    Item::Insn {
                        op: agc::Op::Caf,
                        operand: Operand::Const(_),
                        ..
                    },
                    Item::Insn { operand, .. },
                ] if operand == into => Some((id, i)),
                _ => None,
            })
        })
        .collect();
    assert_eq!(writes.len(), 2, "a number a site");
    f(&mut lir, hold, &rows, &writes);
    let errors = crate::lower::verify_exits(&lir, mir, c.facts.as_ref().unwrap());
    assert!(
        errors.iter().any(|e| e.what.contains(what)),
        "expected {what}, got {errors:#?}"
    );
}

#[test]
fn lir_an_exits_rows_are_its_numbered_sites() {
    exits_break("row 0 of the exit", |lir, hold, rows, _| {
        lir.instances[hold].items.swap(rows[0], rows[1])
    });
    // What a dead `goto … then` did: a row for a site nothing numbers.
    exits_break("has 3 rows, but 2 sites", |lir, hold, rows, _| {
        let items = &mut lir.instances[hold].items;
        let row = items[rows[1]].clone();
        items.insert(rows[1], row);
    });
    // An exit of 2 sites that doesn't dispatch on them.
    exits_break("has no table, but 2 sites", |lir, hold, _, _| {
        let items = &mut lir.instances[hold].items;
        let at = items
            .iter()
            .position(|item| matches!(item, Item::Insn { op: agc::Op::Index, .. }))
            .unwrap();
        items.remove(at);
    });
}

#[test]
fn lir_an_exit_indexes_its_table_by_site() {
    // The table indexed by another of hold's words: its first parameter.
    exits_break("indexes its table by", |lir, hold, _, _| {
        let items = &mut lir.instances[hold].items;
        let Some(Item::Insn {
            op: agc::Op::Index,
            operand: Operand::Slot(SlotRef { slot, .. }),
            ..
        }) = items
            .iter_mut()
            .find(|item| matches!(item, Item::Insn { op: agc::Op::Index, .. }))
        else {
            panic!("hold's exit indexes a slot")
        };
        *slot = FrameSlot::Mir(mir::SlotId::new(0));
    });
}

#[test]
fn lir_a_live_exit_is_lowered() {
    // Hold's exit dropped: neither its block's label nor its checkpoint is in the code.
    exits_break("but it isn't lowered", |lir, hold, _, _| {
        let items = &mut lir.instances[hold].items;
        let at = items
            .iter()
            .position(|item| matches!(item, Item::Insn { op: agc::Op::Index, .. }))
            .unwrap();
        let Item::Label(Label::Checkpoint(_, exit)) = items[at - 4] else {
            panic!("hold's exit dispatches from its checkpoint")
        };
        items.retain(|item| !matches!(item, Item::Label(Label::Block(_, b) | Label::Checkpoint(_, b)) if *b == exit));
    });
}

#[test]
fn lir_each_site_has_its_own_number() {
    // Both sites saved as the first's number.
    exits_break("not 0 up, one each", |lir, _, _, writes| {
        let [(a, i), (b, j)] = writes[..] else { unreachable!() };
        lir.instances[b].items[j] = lir.instances[a].items[i].clone();
    });
    // A site's save that doesn't write its number.
    exits_break("writes no number into", |lir, _, _, writes| {
        let (id, i) = writes[0];
        lir.instances[id].items.remove(i + 1);
    });
}

/// `verify_exits` must find nothing wrong with `source`'s LIR, then report `what` once `f` has
/// broken it. `f` gets the LIR and the MIR.
fn exits_report(source: &str, what: &str, f: impl FnOnce(&mut Lir, &Mir)) {
    let mut sources = SourceMap::new();
    let entry = sources.add("main.moon", source);
    let mut c = compile(sources, entry, Options::default());
    assert!(!c.has_untimed_errors(), "{}", c.render_diagnostics());
    let mut lir = c.lir.take().unwrap();
    let (mir, facts) = (c.mir.as_ref().unwrap(), c.facts.as_ref().unwrap());
    assert_eq!(crate::lower::verify_exits(&lir, mir, facts), []);
    f(&mut lir, mir);
    let errors = crate::lower::verify_exits(&lir, mir, facts);
    assert!(
        errors.iter().any(|e| e.what.contains(what)),
        "expected {what}, got {errors:#?}"
    );
}

/// The instances that dispatch an exit through a table.
fn with_tables(lir: &Lir) -> Vec<InstanceId> {
    lir.instances
        .iter_enumerated()
        .filter_map(|(id, i)| i.items.iter().any(|item| matches!(item, Item::Cadr(_))).then_some(id))
        .collect()
}

/// What `instance`'s exit `INDEX`es its table by.
fn index_operand(lir: &mut Lir, instance: InstanceId) -> &mut SlotRef {
    match lir.instances[instance]
        .items
        .iter_mut()
        .find(|item| matches!(item, Item::Insn { op: agc::Op::Index, .. }))
    {
        Some(Item::Insn {
            operand: Operand::Slot(slot),
            ..
        }) => slot,
        _ => panic!("{instance}'s exit indexes a slot"),
    }
}

#[test]
fn lir_an_exit_indexes_its_own_instances_site() {
    // The right slot of the wrong instance: again's first word, not hold's.
    exits_break("indexes its table by", |lir, hold, _, writes| {
        let other = writes.iter().map(|&(id, _)| id).find(|&id| id != hold).unwrap();
        index_operand(lir, hold).instance = other;
    });
}

// `hold` in two contexts, MAIN's and SECOND's, each with two sites and a table.
const TWO_CONTEXTS: &str = "
job SECOND (priority: 10) {
    state start () {
        goto hold(n: 3) then {
            elapsed(k) => { goto twice(k: k); },
        }
    }

    state twice (k: int) {
        goto hold(n: k) then {
            elapsed(j) => { done; },
        }
    }
}

state main () {
    $core::start(SECOND);
    goto hold(n: 1) then {
        elapsed(k) => { goto again(k: k); },
    }
}

state again (k: int) {
    goto hold(n: k) then {
        elapsed(j) => {
            $tests::exit_with(value: j);
            done;
        },
    }
}

state hold (n: int) exits { elapsed(k: int), } {
    exit elapsed(k: n);
}
";

#[test]
fn lir_an_exit_indexes_its_own_contexts_site() {
    // Hold's $site, but the other context's.
    exits_report(TWO_CONTEXTS, "indexes its table by", |lir, _| {
        let [a, b] = with_tables(lir)[..] else {
            panic!("hold has a table in each context")
        };
        assert_eq!(lir.instances[a].body, lir.instances[b].body);
        assert_ne!(lir.instances[a].context, lir.instances[b].context);
        index_operand(lir, a).instance = b;
    });
}

// `hold`'s exit is in the arm of its wait: the arm's table is indexed by hold's $site, read in
// place.
const EXIT_IN_ARM: &str = "
state main () {
    goto hold(n: 1) then {
        back(k) => { goto again(k: k); },
    }
}

state again (k: int) {
    goto hold(n: k) then {
        back(j) => {
            $tests::exit_with(value: j);
            done;
        },
    }
}

state hold (n: int) exits { back(k: int), } {
    goto wait(for: 1cs) then {
        elapsed => { exit back(k: n); },
    }
}
";

#[test]
fn lir_an_exit_in_an_arm_indexes_its_homes_site() {
    // The arm's own word of that number, not its home's $site.
    exits_report(EXIT_IN_ARM, "indexes its table by", |lir, mir| {
        let [arm] = with_tables(lir)[..] else {
            panic!("only the arm has a table")
        };
        assert!(mir.bodies[lir.instances[arm].body].arm_of.is_some(), "the table is the arm's");
        let index = index_operand(lir, arm);
        assert_ne!(index.instance, arm, "the arm reads its home's $site");
        index.instance = arm;
    });
}

// `hold`'s exit is in a branch range analysis finds dead, though both its sites are numbered
// (`main` saves each, as `count` may be anything): it isn't lowered, and needn't be.
const DEAD_EXIT: &str = "
var count: int = 0;

state main () {
    if count > 0 {
        goto hold(n: 1) then {
            elapsed(k) => { done; },
        }
    }
    goto hold(n: 2) then {
        elapsed(j) => { done; },
    }
}

state hold (n: int) exits { elapsed(k: int), } {
    let j: int = 3;
    if j > 100 {
        exit elapsed(k: n);
    }
    $tests::exit_with(value: 5);
    done;
}
";

#[test]
fn lir_a_dead_exit_is_not_lowered() {
    // Both of hold's sites are numbered, but its exit is dead: no label and no table, and that
    // is right.
    let mut sources = SourceMap::new();
    let entry = sources.add("main.moon", DEAD_EXIT);
    let c = compile(sources, entry, Options::default());
    assert!(!c.has_errors(), "{}", c.render_diagnostics());
    let (lir, mir, facts) = (c.lir.as_ref().unwrap(), c.mir.as_ref().unwrap(), c.facts.as_ref().unwrap());
    let (hold, exit) = lir
        .instances
        .iter_enumerated()
        .find_map(|(id, i)| {
            mir.bodies[i.body]
                .blocks
                .iter_enumerated()
                .find_map(|(b, block)| matches!(block.term, Terminator::Exit { .. }).then_some((id, b)))
        })
        .expect("hold has an exit");
    assert!(!facts.live(lir.instances[hold].body, exit));
    assert!(with_tables(lir).is_empty(), "the dead exit has no table");
    assert!(
        !lir.instances[hold]
            .items
            .iter()
            .any(|item| matches!(item, Item::Label(Label::Block(_, b) | Label::Checkpoint(_, b)) if *b == exit))
    );
    let state = lir.instances[hold].body;
    let saves = lir
        .instances
        .iter()
        .flat_map(|i| i.items.iter().map(move |item| (i, item)))
        .filter(|&(i, item)| match item {
            Item::Label(Label::Save(_, b)) => {
                matches!(mir.bodies[i.body].blocks[*b].term, Terminator::GotoState { state: s, .. } if s == state)
            }
            _ => false,
        })
        .count();
    assert_eq!(saves, 2, "both gotos into hold are lowered");
    assert_eq!(crate::lower::verify_exits(lir, mir, facts), []);
}

#[test]
fn lir_a_live_exit_of_one_site_is_lowered() {
    // The one live site's goto dropped, so the exit goes nowhere.
    let source = std::fs::read_to_string(concat!(
        env!("CARGO_MANIFEST_DIR"),
        "/../../tests/programs/exits_one_live_site.moon"
    ))
    .unwrap();
    exits_report(&source, "but that site's goto isn't lowered", |lir, mir| {
        let (w, sites) = lir
            .instances
            .iter_enumerated()
            .find_map(|(id, i)| {
                mir.bodies[i.body].blocks.iter().find_map(|block| match &block.term {
                    Terminator::Exit { blocks, .. } => Some((id, blocks.clone())),
                    _ => None,
                })
            })
            .expect("w has an exit");
        let items = &mut lir.instances[w].items;
        let before = items.len();
        items.retain(|item| !matches!(item, Item::Label(Label::Save(i, b)) if *i == w && sites.contains(b)));
        assert_eq!(items.len(), before - 1, "only the live site's goto is lowered");
    });
}

#[test]
fn mir_a_narrowing_conversion_is_guarded() {
    mir_breaks(Some(MAIN), "an unguarded conversion from dp<B14> to sp<B14>", |m| {
        let Stmt::Assign { rv, .. } = stmt(m, MAIN, 0) else {
            unreachable!()
        };
        let dp = agc::arith::Ty::dp(agc::arith::Scale::INT);
        *rv = Rvalue::Convert {
            value: mir::Operand::Const(mir::Const::Num(agc::arith::Fixed::zero(dp))),
            guard: None,
        };
    });
}

// Enums and `match`, on a program of their own. fn0/body0 is main.

const ENUM_PROGRAM: &str = "
enum Phase { Braking, Approach }

state main () {
    let p = Phase::Approach;
    match p {
        Phase::Braking => alarm(0o1),
        _ => { }
    }
    $tests::exit_with(value: match p { Phase::Braking => 1, Phase::Approach => 2 });
    done;
}
";

fn enum_compiled() -> Compilation {
    let mut sources = SourceMap::new();
    let entry = sources.add("main.moon", ENUM_PROGRAM);
    let c = compile(sources, entry, Options::default());
    assert!(!c.has_errors(), "{}", c.render_diagnostics());
    c
}

fn enum_hir_breaks(what: &str, f: impl FnOnce(&mut Hir)) {
    let c = enum_compiled();
    let mut hir = c.hir.unwrap();
    f(&mut hir);
    assert_reports(&hir.verify(&c.types), Where::Hir(Some(FnId::new(MAIN))), what);
}

/// The value `match` given to `exit_with`.
fn value_match(hir: &mut Hir) -> &mut hir::Expr {
    let StmtKind::Expr(call) = &mut fun(hir, MAIN).body.stmts[2].kind else {
        unreachable!("main's third statement is the call")
    };
    &mut args(call)[0].value
}

#[test]
fn enum_program_verifies() {
    let c = enum_compiled();
    assert_eq!(c.hir.as_ref().unwrap().verify(&c.types), []);
    assert_eq!(c.mir.as_ref().unwrap().verify(&c.types), []);
    assert_eq!(c.lir.as_ref().unwrap().verify(), []);
}

#[test]
fn hir_a_variant_has_its_enums_type() {
    enum_hir_breaks("bad variant", |h| {
        let StmtKind::Let { init, local } = &mut fun(h, MAIN).body.stmts[0].kind else {
            unreachable!()
        };
        init.ty = TyId::INT;
        let local = *local;
        fun(h, MAIN).locals[local].ty = TyId::INT;
    });
}

#[test]
fn hir_a_pattern_fits_its_scrutinee() {
    enum_hir_breaks("a pattern can't match", |h| {
        let StmtKind::Match { arms, .. } = &mut fun(h, MAIN).body.stmts[1].kind else {
            unreachable!()
        };
        arms[0].pattern.kind = hir::PatternKind::Bool(true);
    });
}

#[test]
fn hir_match_arms_have_its_type() {
    enum_hir_breaks("a match arm has the wrong type", |h| {
        let ExprKind::Match { arms, .. } = &mut value_match(h).kind else {
            unreachable!()
        };
        arms[1].body.ty = TyId::BOOL;
    });
}

#[test]
fn hir_a_match_has_arms() {
    enum_hir_breaks("a match has no arms", |h| {
        let ExprKind::Match { arms, .. } = &mut value_match(h).kind else {
            unreachable!()
        };
        arms.clear();
    });
}

/// The first comparison with an enum constant in main, which the statement `match` makes.
fn enum_compare(mir: &mut Mir) -> (&mut CmpOp, &mut mir::Operand) {
    body(mir, MAIN)
        .blocks
        .iter_mut()
        .find_map(|b| match &mut b.term {
            Terminator::Branch {
                cond: Cond::Compare { op, r, .. },
                ..
            } if matches!(r, mir::Operand::Const(mir::Const::Enum(..))) => Some((op, r)),
            _ => None,
        })
        .expect("the match compares with a variant")
}

#[test]
fn mir_an_enum_constant_is_one_of_its_variants() {
    let c = enum_compiled();
    let mut mir = c.mir.unwrap();
    let (_, r) = enum_compare(&mut mir);
    let mir::Operand::Const(mir::Const::Enum(e, _)) = *r else {
        unreachable!()
    };
    *r = mir::Operand::Const(mir::Const::Enum(e, crate::types::VariantIdx::new(9)));
    assert_reports(
        &mir.verify(&c.types),
        Where::Mir(Some(BodyId::new(MAIN))),
        "has no variant v9",
    );
}

#[test]
fn mir_enums_are_not_ordered() {
    let c = enum_compiled();
    let mut mir = c.mir.unwrap();
    *enum_compare(&mut mir).0 = CmpOp::Lt;
    assert_reports(
        &mir.verify(&c.types),
        Where::Mir(Some(BodyId::new(MAIN))),
        "`<` can't compare",
    );
}

#[test]
fn hir_a_const_is_a_value_of_its_type() {
    let mut sources = SourceMap::new();
    let entry = sources.add(
        "main.moon",
        "const A: int = 3;\nconst B: bool = true;\nstate main () { done; }\n",
    );
    let c = compile(sources, entry, Options::default());
    assert!(!c.has_errors(), "{}", c.render_diagnostics());
    let mut hir = c.hir.unwrap();
    assert!(hir.verify(&c.types).is_empty());
    hir.consts[hir::ConstDefId::new(0)].ty = TyId::BOOL;
    assert_reports(&hir.verify(&c.types), Where::Hir(None), "isn't one of its type");
}

const RECORD_PROGRAM: &str = "
type V = { x: int, y: int };

state main () {
    var v = V { x: 1, y: 2 };
    v.y = v.x;
    done;
}
";

fn record_compiled() -> Compilation {
    let mut sources = SourceMap::new();
    let entry = sources.add("main.moon", RECORD_PROGRAM);
    let c = compile(sources, entry, Options::default());
    assert!(!c.has_errors(), "{}", c.render_diagnostics());
    c
}

fn record_hir_breaks(what: &str, f: impl FnOnce(&mut Hir)) {
    let c = record_compiled();
    let mut hir = c.hir.unwrap();
    f(&mut hir);
    assert_reports(&hir.verify(&c.types), Where::Hir(Some(FnId::new(MAIN))), what);
}

#[test]
fn record_program_verifies() {
    let c = record_compiled();
    assert_eq!(c.hir.as_ref().unwrap().verify(&c.types), []);
    assert_eq!(c.mir.as_ref().unwrap().verify(&c.types), []);
    assert_eq!(c.lir.as_ref().unwrap().verify(), []);
}

#[test]
fn hir_a_record_literal_gives_each_field_once() {
    record_hir_breaks("a record literal of record0: bad field f0", |h| {
        let StmtKind::Let { init, .. } = &mut fun(h, MAIN).body.stmts[0].kind else {
            unreachable!()
        };
        let ExprKind::Record { fields, .. } = &mut init.kind else {
            unreachable!()
        };
        fields[1].field = FieldIdx::new(0);
    });
}

#[test]
fn hir_a_field_is_one_its_record_has() {
    record_hir_breaks("bad field f5 of record0", |h| {
        let StmtKind::Assign { value, .. } = &mut fun(h, MAIN).body.stmts[1].kind else {
            unreachable!()
        };
        let ExprKind::Field { field, .. } = &mut value.kind else {
            unreachable!()
        };
        *field = FieldIdx::new(5);
    });
}

#[test]
fn hir_only_a_var_or_its_field_is_assigned() {
    record_hir_breaks("isn't a variable or a part of one", |h| {
        let StmtKind::Assign { target, .. } = &mut fun(h, MAIN).body.stmts[1].kind else {
            unreachable!()
        };
        let ExprKind::Field { base, .. } = &mut target.kind else {
            unreachable!()
        };
        **base = hir::Expr {
            kind: ExprKind::Bool(true),
            ty: TyId::BOOL,
            span: base.span,
        };
    });
}

const OPTION_PROGRAM: &str = "
state main () {
    var o: Option<int> = Some(1);
    match o {
        Some(n) => { o = None; }
        None => { o = Some(2); }
    }
    let p: Option<bool> = None;
    done;
}
";

fn option_compiled() -> Compilation {
    let mut sources = SourceMap::new();
    let entry = sources.add("main.moon", OPTION_PROGRAM);
    let c = compile(sources, entry, Options::default());
    assert!(!c.has_errors(), "{}", c.render_diagnostics());
    c
}

fn option_hir_breaks(what: &str, f: impl FnOnce(&mut Hir)) {
    let c = option_compiled();
    let mut hir = c.hir.unwrap();
    f(&mut hir);
    assert_reports(&hir.verify(&c.types), Where::Hir(Some(FnId::new(MAIN))), what);
}

#[test]
fn option_program_verifies() {
    let c = option_compiled();
    assert_eq!(c.hir.as_ref().unwrap().verify(&c.types), []);
    assert_eq!(c.mir.as_ref().unwrap().verify(&c.types), []);
    assert_eq!(c.lir.as_ref().unwrap().verify(), []);
}

#[test]
fn hir_some_binds_a_pattern_local_of_the_payload() {
    // l0 is `o`, l1 the `n` that `Some(n)` binds.
    option_hir_breaks("a pattern can't match a `Option<int>`", |h| {
        fun(h, MAIN).locals[LocalId::new(1)].kind = LocalKind::Var;
    });
}

#[test]
fn hir_some_holds_its_payload() {
    option_hir_breaks("a `Some` has the wrong type", |h| {
        let StmtKind::Let { init, .. } = &mut fun(h, MAIN).body.stmts[0].kind else {
            unreachable!()
        };
        let ExprKind::Some(value) = &mut init.kind else {
            unreachable!()
        };
        value.ty = TyId::BOOL;
    });
}

#[test]
fn mir_none_is_a_constant_only_with_a_niche() {
    let c = option_compiled();
    let mut mir = c.mir.unwrap();
    let none = body(&mut mir, MAIN)
        .blocks
        .iter_mut()
        .flat_map(|b| &mut b.stmts)
        .find_map(|s| match s {
            Stmt::Assign {
                rv: Rvalue::Use(mir::Operand::Const(c @ mir::Const::None(_))),
                ..
            } => Some(c),
            _ => None,
        })
        .expect("`p = None` is a constant");
    *none = mir::Const::None(TyId::INT);
    assert_reports(
        &mir.verify(&c.types),
        Where::Mir(Some(BodyId::new(MAIN))),
        "has no None constant",
    );
}

const VEC_PROGRAM: &str = "\
state main () {
    var v: vec<sp<B3>> = [1.0, 2.0, 3.0];
    let k: sp<B2> = 1.5;
    v[1] = v[0];
    let p = v * k;
    done;
}
";

fn vec_compiled() -> Compilation {
    let mut sources = SourceMap::new();
    let entry = sources.add("main.moon", VEC_PROGRAM);
    let c = compile(sources, entry, Options::default());
    assert!(!c.has_errors(), "{}", c.render_diagnostics());
    c
}

fn vec_hir_breaks(what: &str, f: impl FnOnce(&mut Hir)) {
    let c = vec_compiled();
    let mut hir = c.hir.unwrap();
    f(&mut hir);
    assert_reports(&hir.verify(&c.types), Where::Hir(Some(FnId::new(MAIN))), what);
}

#[test]
fn vec_program_verifies() {
    let c = vec_compiled();
    assert_eq!(c.hir.as_ref().unwrap().verify(&c.types), []);
    assert_eq!(c.mir.as_ref().unwrap().verify(&c.types), []);
    assert_eq!(c.lir.as_ref().unwrap().verify(), []);
}

#[test]
fn hir_a_vec_literal_has_its_components_type() {
    vec_hir_breaks("a vec literal has the wrong type", |h| {
        let StmtKind::Let { init, .. } = &mut fun(h, MAIN).body.stmts[0].kind else {
            unreachable!()
        };
        let ExprKind::Vector(components) = &mut init.kind else {
            unreachable!()
        };
        components[2].ty = TyId::INT;
    });
}

#[test]
fn hir_a_component_is_of_a_vec() {
    vec_hir_breaks("a component of something that isn't a vec", |h| {
        let StmtKind::Assign { value, .. } = &mut fun(h, MAIN).body.stmts[2].kind else {
            unreachable!()
        };
        let ExprKind::Component { base, .. } = &mut value.kind else {
            unreachable!()
        };
        base.ty = TyId::INT;
    });
}

#[test]
fn hir_an_index_is_checked_by_typeck() {
    vec_hir_breaks("an expression typeck didn't check", |h| {
        let StmtKind::Assign { value, .. } = &mut fun(h, MAIN).body.stmts[2].kind else {
            unreachable!()
        };
        let ExprKind::Component { base, .. } = std::mem::replace(&mut value.kind, ExprKind::Bool(true)) else {
            unreachable!()
        };
        let index = Box::new(hir::Expr {
            kind: ExprKind::Num(agc::arith::Fixed::zero(agc::arith::Ty::INT)),
            ty: TyId::INT,
            span: base.span,
        });
        value.kind = ExprKind::Index { base, index };
    });
}

#[test]
fn mir_arithmetic_is_on_a_vecs_components() {
    let c = vec_compiled();
    let mut mir = c.mir.unwrap();
    let l = body(&mut mir, MAIN)
        .blocks
        .iter_mut()
        .flat_map(|b| &mut b.stmts)
        .find_map(|s| match s {
            Stmt::Assign {
                rv: Rvalue::Mul {
                    l: l @ mir::Operand::Part(_),
                    ..
                },
                ..
            } => Some(l),
            _ => None,
        })
        .expect("`v * k` multiplies each component");
    let mir::Operand::Part(part) = *l else { unreachable!() };
    *l = mir::Operand::Slot(part.slot);
    assert_reports(&mir.verify(&c.types), Where::Mir(Some(BodyId::new(MAIN))), "isn't a number");
}
