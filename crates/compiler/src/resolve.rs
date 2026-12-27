//! Name resolution and type checking: AST → HIR.
//!
//! Two passes over the modules. The first declares every function, so bodies can call functions
//! defined after them; the second resolves the bodies. Every error is collected, and an
//! expression that fails becomes `ExprKind::Error` so one mistake doesn't cause others.

use std::collections::HashMap;

use agc::{
    Op, OperandKind,
    runtime::{self, SymbolKind},
};
use syntax::{
    Code, Diagnostic, Diagnostics, ErrorReported, FileId, Span, ast,
    index::{Idx, IndexVec, to_u32},
};

use crate::{
    hir::{
        self, Arg, ArithOp, AsmOperand, CmpOp, Expr, ExprKind, FnId, FnKind, Function, Hir, LocalId, LocalKind, LogicOp,
        ParamIdx, Stmt, StmtKind, UnOp,
    },
    symbol::{Interner, Symbol},
    types::{Ty, TyId, Types},
};

/// One parsed file and the module it defines: `None` for the entry file, `$tests` for the
/// standard library's.
pub struct ParsedModule<'a> {
    pub module: Option<&'a str>,
    pub file: FileId,
    pub ast: &'a ast::Module,
}

pub fn resolve(
    modules: &[ParsedModule],
    interner: &mut Interner,
    types: &mut Types,
    diagnostics: &mut Diagnostics,
) -> Option<Hir> {
    let mut cx = Resolver {
        interner,
        types,
        diagnostics,
        fns: IndexVec::new(),
        by_name: HashMap::new(),
        modules: HashMap::new(),
    };

    let mut bodies = Vec::new();
    for module in modules {
        let symbol = module.module.map(|m| cx.interner.intern(m));
        cx.modules.insert(symbol, module.file);
        for item in &module.ast.items {
            let id = cx.declare(symbol, item);
            bodies.push((id, item));
        }
    }

    for (id, item) in bodies {
        cx.resolve_body(id, item);
    }

    let main_symbol = cx.interner.intern("main");
    let main = cx.by_name.get(&(None, main_symbol)).copied();
    if let Some(main) = main {
        cx.check_main(main);
    } else {
        let entry = modules.first().map(|m| m.file).expect("there is an entry file");
        cx.diagnostics.emit(
            Diagnostic::unlabelled(Code::NoMain, "the program has no `main`", Span::new(entry, 0, 0))
                .with_help("add `state main () [] { … }`, where the program starts"),
        );
    }

    Some(Hir {
        fns: cx.fns,
        main: main?,
    })
}

struct Resolver<'a> {
    interner: &'a mut Interner,
    types: &'a mut Types,
    diagnostics: &'a mut Diagnostics,
    fns: IndexVec<FnId, Function>,
    by_name: HashMap<(Option<Symbol>, Symbol), FnId>,
    modules: HashMap<Option<Symbol>, FileId>,
}

/// The locals in scope while resolving a body: later entries shadow earlier ones.
struct Scope {
    module: Option<Symbol>,
    f: FnId,
    names: Vec<(Symbol, LocalId)>,
}

impl Resolver<'_> {
    fn error(&mut self, diagnostic: Diagnostic) -> ErrorReported {
        self.diagnostics.emit(diagnostic)
    }

    /// The program starts in `main` with nothing to give it, so it must be a state with no
    /// parameters.
    fn check_main(&mut self, main: FnId) {
        let f = &self.fns[main];
        let problem = match (f.kind, f.param_count) {
            (FnKind::State, 0) => return,
            (FnKind::Sub, _) => "`main` is a sub, but the program starts in a state",
            (FnKind::State, _) => "`main` has parameters, but nothing gives them values",
        };
        let span = f.span;
        self.error(
            Diagnostic::error(Code::BadMain, problem, span, "the program starts here")
                .with_help("declare it `state main () [] { … }`"),
        );
    }

    fn declare(&mut self, module: Option<Symbol>, item: &ast::Item) -> FnId {
        let (kind, name, params, ret) = match &item.kind {
            ast::ItemKind::State {
                name, params, values, ..
            } => {
                if let Some(first) = values.first() {
                    let span = first.span.to(values.last().unwrap().span);
                    self.error(Diagnostic::error(
                        Code::Unsupported,
                        "state values aren't supported yet",
                        span,
                        "not supported yet",
                    ));
                }
                (FnKind::State, name, params, None)
            }
            ast::ItemKind::Sub { name, params, ret, .. } => (FnKind::Sub, name, params, ret.as_ref()),
        };

        let mut locals = IndexVec::new();
        for param in params {
            let symbol = self.interner.intern(&param.name.name);
            if let Some(earlier) = locals.iter().find(|l: &&hir::Local| l.name == symbol) {
                let earlier = earlier.span;
                self.error(
                    Diagnostic::error(
                        Code::DuplicateParameter,
                        format!("parameter `{}` is declared twice", param.name.name),
                        param.name.span,
                        "declared again here",
                    )
                    .with_secondary(earlier, "first declared here"),
                );
            }
            let ty = self.resolve_type(&param.ty);
            locals.push(hir::Local {
                name: symbol,
                ty,
                kind: LocalKind::Param,
                span: param.name.span,
            });
        }
        let ret = ret.map_or(TyId::UNIT, |t| self.resolve_type(t));

        let symbol = self.interner.intern(&name.name);
        let id = self.fns.push(Function {
            kind,
            module,
            name: symbol,
            param_count: to_u32(locals.len()),
            ret,
            locals,
            body: hir::Block {
                stmts: Vec::new(),
                end: name.span,
            },
            span: name.span,
        });
        if let Some(&earlier) = self.by_name.get(&(module, symbol)) {
            let earlier = self.fns[earlier].span;
            self.error(
                Diagnostic::error(
                    Code::DuplicateDefinition,
                    format!("`{}` is defined more than once", name.name),
                    name.span,
                    "defined again here",
                )
                .with_secondary(earlier, "first defined here"),
            );
        } else {
            self.by_name.insert((module, symbol), id);
        }
        id
    }

    /// An unknown type is reported and becomes `Error`, so the code that uses it is still checked
    /// without more errors about it.
    fn resolve_type(&mut self, ty: &ast::TypeRef) -> TyId {
        if let Some(known) = Ty::from_source_name(&ty.name.name) {
            return self.types.intern(known);
        }
        self.error(
            Diagnostic::error(
                Code::UnknownType,
                format!("unknown type `{}`", ty.name.name),
                ty.name.span,
                "not a type",
            )
            .with_help(format!("the types so far are `{}` and `{}`", Ty::Int, Ty::Bool)),
        );
        TyId::ERROR
    }

    fn resolve_body(&mut self, id: FnId, item: &ast::Item) {
        let body = match &item.kind {
            ast::ItemKind::State { body, .. } | ast::ItemKind::Sub { body, .. } => body,
        };
        let f = &self.fns[id];
        let mut scope = Scope {
            module: f.module,
            f: id,
            names: f.params().map(|p| (f.locals[p].name, p)).collect(),
        };
        self.fns[id].body = self.resolve_block(&mut scope, body);
    }

    /// The names a block declares go out of scope at its end.
    fn resolve_block(&mut self, scope: &mut Scope, block: &ast::Block) -> hir::Block {
        let outer = scope.names.len();
        let stmts = block
            .stmts
            .iter()
            .filter_map(|stmt| {
                let kind = self.resolve_stmt(scope, stmt)?;
                Some(Stmt { kind, span: stmt.span })
            })
            .collect();
        scope.names.truncate(outer);
        let end = Span::new(block.span.file, block.span.hi.saturating_sub(1), block.span.hi);
        hir::Block { stmts, end }
    }

    fn new_local(&mut self, scope: &mut Scope, name: &ast::Ident, ty: TyId, kind: LocalKind) -> LocalId {
        let symbol = self.interner.intern(&name.name);
        let local = self.fns[scope.f].locals.push(hir::Local {
            name: symbol,
            ty,
            kind,
            span: name.span,
        });
        scope.names.push((symbol, local));
        local
    }

    fn fn_name(&self, f: FnId) -> String {
        self.interner.get(self.fns[f].name).to_string()
    }

    fn resolve_stmt(&mut self, scope: &mut Scope, stmt: &ast::Stmt) -> Option<StmtKind> {
        Some(match &stmt.kind {
            ast::StmtKind::Let { binding, name, ty, init } => {
                // The initialiser is resolved before the name is bound, so `let x = x + 1`
                // reads the outer `x`.
                let init = self.resolve_value(scope, init);
                let (ty, init) = match ty {
                    Some(ty) => {
                        let ty = self.resolve_type(ty);
                        let label = format!("`{}` is declared `{}`", name.name, self.types.display(ty));
                        (ty, self.expect(init, ty, label))
                    }
                    None => (init.ty, init),
                };
                let kind = match binding {
                    ast::Binding::Let => LocalKind::Let,
                    ast::Binding::Var => LocalKind::Var,
                };
                let local = self.new_local(scope, name, ty, kind);
                StmtKind::Let { local, init }
            }
            ast::StmtKind::Assign { target, value } => {
                let value = self.resolve_value(scope, value);
                let local = self.lookup_local(scope, target).ok()?;
                self.assignable(scope, local, target, "assigned here")?;
                let ty = self.fns[scope.f].locals[local].ty;
                let label = format!("`{}` is a `{}`", target.name, self.types.display(ty));
                let value = self.expect(value, ty, label);
                StmtKind::Assign { local, value }
            }
            ast::StmtKind::Expr(e) => StmtKind::Expr(self.resolve_expr(scope, e)),
            ast::StmtKind::If { cond, then, else_ } => {
                let cond = self.condition(scope, cond);
                let then = self.resolve_block(scope, then);
                let else_ = else_.as_ref().map(|b| self.resolve_block(scope, b));
                StmtKind::If { cond, then, else_ }
            }
            ast::StmtKind::For { var, lo, hi, body } => {
                let ends = (self.constant(lo, "a `for` range"), self.constant(hi, "a `for` range"));
                let outer = scope.names.len();
                let local = self.new_local(scope, var, TyId::INT, LocalKind::For);
                let body = self.resolve_block(scope, body);
                scope.names.truncate(outer);
                let (Ok(lo_value), Ok(hi_value)) = ends else { return None };
                if lo_value > hi_value {
                    self.error(
                        Diagnostic::error(
                            Code::EmptyRange,
                            format!("the range {lo_value}..{hi_value} is empty"),
                            lo.span.to(hi.span),
                            "the loop would never run",
                        )
                        .with_note("a range includes both ends, and goes up: `0..2` is 0, 1 and 2"),
                    );
                    return None;
                }
                StmtKind::For {
                    local,
                    lo: lo_value,
                    hi: hi_value,
                    body,
                }
            }
            ast::StmtKind::While {
                cond,
                bound,
                body,
                else_,
            } => {
                let cond = self.condition(scope, cond);
                let bound_value = self.constant(bound, "a `while` bound");
                let body = self.resolve_block(scope, body);
                let else_ = else_.as_ref().map(|b| self.resolve_block(scope, b));
                let bound_value = match bound_value.ok()? {
                    n @ 1.. => n.unsigned_abs(),
                    n => {
                        self.error(
                            Diagnostic::error(
                                Code::BadBound,
                                format!("a `while` bound must be at least 1, but this is {n}"),
                                bound.span,
                                "the body could never run",
                            )
                            .with_note("the bound is the most times the body runs"),
                        );
                        return None;
                    }
                };
                StmtKind::While {
                    cond,
                    bound: bound_value,
                    body,
                    else_,
                }
            }
            ast::StmtKind::Return(value) => {
                let f = scope.f;
                let (name, kind, ret) = (self.fn_name(f), self.fns[f].kind, self.fns[f].ret);
                let value = value.as_ref().map(|v| self.resolve_value(scope, v));
                if kind == FnKind::State {
                    self.error(
                        Diagnostic::error(
                            Code::ReturnInState,
                            format!("`{name}` is a state, and a state can't `return`"),
                            stmt.span,
                            "returns here",
                        )
                        .with_help("a state ends with `done;`"),
                    );
                    return None;
                }
                let value = match (value, ret == TyId::UNIT) {
                    (Some(v), true) => {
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
                        return None;
                    }
                    (None, false) => {
                        self.error(Diagnostic::error(
                            Code::MissingReturnValue,
                            format!("`{name}` must return a value"),
                            stmt.span,
                            "returns nothing",
                        ));
                        return None;
                    }
                    (Some(v), false) => {
                        let label = format!("`{name}` returns `{}`", self.types.display(ret));
                        Some(self.expect(v, ret, label))
                    }
                    (None, true) => None,
                };
                StmtKind::Return(value)
            }
            ast::StmtKind::Done => {
                if self.fns[scope.f].kind == FnKind::Sub {
                    let name = self.fn_name(scope.f);
                    self.error(
                        Diagnostic::error(
                            Code::DoneInSub,
                            format!("`{name}` is a sub, and only a state can be `done`"),
                            stmt.span,
                            "done here",
                        )
                        .with_help("a sub ends with `return`"),
                    );
                    return None;
                }
                StmtKind::Done
            }
            ast::StmtKind::Asm(asm) => self.resolve_asm(scope, asm)?,
            ast::StmtKind::Error => return None,
        })
    }

    /// A condition, which must be a `bool`.
    fn condition(&mut self, scope: &Scope, e: &ast::Expr) -> Expr {
        let cond = self.resolve_value(scope, e);
        self.expect(cond, TyId::BOOL, "a condition must be a `bool`".to_string())
    }

    /// A constant `int`: a literal, or a negated one. `what` says what needs it, for the error.
    fn constant(&mut self, e: &ast::Expr, what: &str) -> Result<i16, ErrorReported> {
        match &e.kind {
            ast::ExprKind::Number(n) => self.literal(n),
            ast::ExprKind::Unary {
                op: ast::UnOp::Neg,
                operand,
            } if matches!(operand.kind, ast::ExprKind::Number(_)) => self.constant(operand, what).map(|n| -n),
            _ => Err(self.error(
                Diagnostic::error(
                    Code::NotConstant,
                    format!("{what} must be a constant"),
                    e.span,
                    "not a constant",
                )
                .with_note("every loop's count is known when the program is compiled"),
            )),
        }
    }

    /// `e`, if it has type `want`. Otherwise reports the mismatch, with `label` saying why `want`
    /// was expected, and gives an error expression. An expression that already failed is passed
    /// through, so one mistake isn't reported twice.
    fn expect(&mut self, e: Expr, want: TyId, label: String) -> Expr {
        if e.ty == want || e.ty == TyId::ERROR || want == TyId::ERROR {
            return e;
        }
        let (want_name, got_name) = (self.types.display(want), self.types.display(e.ty));
        let reported = self.error(
            Diagnostic::error(
                Code::TypeMismatch,
                format!("expected `{want_name}`, found `{got_name}`"),
                e.span,
                format!("this is `{got_name}`"),
            )
            .with_note(label),
        );
        Expr {
            kind: ExprKind::Error(reported),
            ty: TyId::ERROR,
            span: e.span,
        }
    }

    fn resolve_asm(&mut self, scope: &Scope, asm: &ast::Asm) -> Option<StmtKind> {
        let Some(op) = Op::from_mnemonic(&asm.op.name) else {
            let known: Vec<&str> = Op::ALL.iter().map(|op| op.mnemonic()).collect();
            self.error(
                Diagnostic::error(
                    Code::UnknownInstruction,
                    format!("unknown instruction `{}`", asm.op.name),
                    asm.op.span,
                    "not an instruction @asm knows",
                )
                .with_help(format!("@asm knows {}", known.join(", "))),
            );
            return None;
        };

        let operand = match (&asm.operand, op.operand()) {
            (None, OperandKind::None) => AsmOperand::None,
            (Some(operand), OperandKind::None) => {
                let span = match operand {
                    ast::AsmOperand::Label(i) | ast::AsmOperand::Local(i) => i.span,
                };
                self.error(Diagnostic::error(
                    Code::AsmOperand,
                    format!("`{op}` takes no operand"),
                    span,
                    "remove this",
                ));
                return None;
            }
            (None, _) => {
                self.error(Diagnostic::error(
                    Code::AsmOperand,
                    format!("`{op}` needs an operand"),
                    asm.op.span,
                    "no operand",
                ));
                return None;
            }
            (Some(ast::AsmOperand::Label(label)), kind) => {
                let Some(symbol) = runtime::Symbol::from_name(&label.name) else {
                    let known: Vec<&str> = runtime::Symbol::ALL.iter().map(|s| s.name()).collect();
                    self.error(
                        Diagnostic::error(
                            Code::UnknownRuntimeSymbol,
                            format!("the runtime defines no `{}`", label.name),
                            label.span,
                            "not a runtime symbol",
                        )
                        .with_help(format!("@asm can name {}", known.join(", "))),
                    );
                    return None;
                };
                let fits = match kind {
                    OperandKind::Code => symbol.kind() == SymbolKind::Code,
                    OperandKind::Erasable | OperandKind::Memory => symbol.kind() == SymbolKind::Erasable,
                    OperandKind::Fixed | OperandKind::None => false,
                };
                if !fits {
                    let (wants, is) = match kind {
                        OperandKind::Code => ("jumps to code", "an erasable word"),
                        OperandKind::Fixed => ("reads fixed memory", "not a constant"),
                        _ => ("works on erasable memory", "code"),
                    };
                    self.error(Diagnostic::error(
                        Code::AsmOperand,
                        format!("`{op}` {wants}, but `{symbol}` is {is}"),
                        label.span,
                        is,
                    ));
                    return None;
                }
                AsmOperand::Runtime(symbol)
            }
            (Some(ast::AsmOperand::Local(name)), kind) => {
                let local = self.lookup_local(scope, name).ok()?;
                if !matches!(kind, OperandKind::Erasable | OperandKind::Memory) {
                    let what = if kind == OperandKind::Fixed {
                        "reads fixed memory"
                    } else {
                        "jumps to code"
                    };
                    self.error(Diagnostic::error(
                        Code::AsmOperand,
                        format!("`{op}` {what}, but `{}` is a variable in erasable memory", name.name),
                        name.span,
                        "a variable",
                    ));
                    return None;
                }
                if op.writes_operand() {
                    self.assignable(scope, local, name, "written here")?;
                }
                AsmOperand::Local(local)
            }
        };
        Some(StmtKind::Asm { op, operand })
    }

    /// Reports an error unless `local` is a `var`, which is all that can be written.
    fn assignable(&mut self, scope: &Scope, local: LocalId, name: &ast::Ident, label: &str) -> Option<()> {
        let l = &self.fns[scope.f].locals[local];
        let (kind, declared) = (l.kind, l.span);
        let what = match kind {
            LocalKind::Var => return Some(()),
            LocalKind::Let => "a `let`",
            LocalKind::Param => "a parameter",
            LocalKind::For => "a `for` counter",
        };
        let mut d = Diagnostic::error(
            Code::AssignToImmutable,
            format!("`{}` can't be assigned: it's {what}", name.name),
            name.span,
            label,
        )
        .with_secondary(declared, "declared here");
        if kind == LocalKind::Let {
            d = d.with_help(format!("declare it `var {}` to change it", name.name));
        }
        self.error(d);
        None
    }

    fn lookup_local(&mut self, scope: &Scope, name: &ast::Ident) -> Result<LocalId, ErrorReported> {
        let symbol = self.interner.intern(&name.name);
        match scope.names.iter().rev().find(|(n, _)| *n == symbol) {
            Some(&(_, local)) => Ok(local),
            None => Err(self.error(Diagnostic::error(
                Code::UnknownName,
                format!("unknown name `{}`", name.name),
                name.span,
                "not a parameter or a `let` in scope",
            ))),
        }
    }

    /// Resolves an expression whose value is used: a call to a sub that returns nothing is an
    /// error here.
    /// Resolves an expression whose value is used: a call to a sub that returns nothing is an
    /// error here.
    fn resolve_value(&mut self, scope: &Scope, e: &ast::Expr) -> Expr {
        let mut value = self.resolve_expr(scope, e);
        if let (TyId::UNIT, ExprKind::Call { callee, .. }) = (value.ty, &value.kind) {
            let callee = &self.fns[*callee];
            let name = self.interner.get(callee.name).to_string();
            let defined = callee.span;
            let reported = self.error(
                Diagnostic::error(
                    Code::NoValue,
                    format!("`{name}` doesn't return a value, but its result is used"),
                    value.span,
                    "used as a value here",
                )
                .with_secondary(defined, "declared with no return type here"),
            );
            value.kind = ExprKind::Error(reported);
            value.ty = TyId::ERROR;
        }
        value
    }

    fn resolve_expr(&mut self, scope: &Scope, e: &ast::Expr) -> Expr {
        let span = e.span;
        let error = |reported| Expr {
            kind: ExprKind::Error(reported),
            ty: TyId::ERROR,
            span,
        };
        let (kind, ty) = match &e.kind {
            ast::ExprKind::Number(n) => match self.literal(n) {
                Ok(n) => (ExprKind::Int(n), TyId::INT),
                Err(reported) => return error(reported),
            },
            ast::ExprKind::Bool(b) => (ExprKind::Bool(*b), TyId::BOOL),
            ast::ExprKind::Name(path) => {
                if let Some(module) = &path.module {
                    let reported = self.error(Diagnostic::error(
                        Code::Unsupported,
                        "names from other modules aren't supported yet",
                        module.span.to(path.name.span),
                        "only calls can name a module",
                    ));
                    return error(reported);
                }
                match self.lookup_local(scope, &path.name) {
                    Ok(l) => (ExprKind::Local(l), self.fns[scope.f].locals[l].ty),
                    Err(reported) => return error(reported),
                }
            }
            ast::ExprKind::Call { callee, args } => return self.resolve_call(scope, callee, args, span),
            ast::ExprKind::Unary { op, operand } => {
                let operand = self.resolve_value(scope, operand);
                let (op, ty) = match op {
                    ast::UnOp::Neg => (UnOp::Neg, TyId::INT),
                    ast::UnOp::Not => (UnOp::Not, TyId::BOOL),
                };
                let label = format!("`{}` works on `{}`", op.symbol().trim(), self.types.display(ty));
                let operand = self.expect(operand, ty, label);
                if operand.ty == TyId::ERROR {
                    return Expr {
                        ty: TyId::ERROR,
                        ..operand
                    };
                }
                match (op, &operand.kind) {
                    // A negative literal is a constant, not an operation.
                    (UnOp::Neg, ExprKind::Int(n)) => (ExprKind::Int(-n), ty),
                    _ => (
                        ExprKind::Unary {
                            op,
                            operand: Box::new(operand),
                        },
                        ty,
                    ),
                }
            }
            ast::ExprKind::Binary { op, lhs, rhs } => {
                let lhs = self.resolve_value(scope, lhs);
                let rhs = self.resolve_value(scope, rhs);
                return self.binary(*op, lhs, rhs, span);
            }
            ast::ExprKind::Cast { .. } => {
                return error(
                    self.error(
                        Diagnostic::error(Code::Unsupported, "`as` isn't supported yet", span, "not supported yet")
                            .with_note("conversions arrive with fixed point"),
                    ),
                );
            }
        };
        Expr { kind, ty, span }
    }

    fn binary(&mut self, op: ast::BinOp, lhs: Expr, rhs: Expr, span: Span) -> Expr {
        let symbol = op.as_str();
        let (lhs, rhs) = (Box::new(lhs), Box::new(rhs));
        let (kind, ty) = match op {
            ast::BinOp::Add | ast::BinOp::Sub => {
                let label = || format!("`{symbol}` works on `{}`", Ty::Int);
                let lhs = Box::new(self.expect(*lhs, TyId::INT, label()));
                let rhs = Box::new(self.expect(*rhs, TyId::INT, label()));
                let op = if op == ast::BinOp::Add { ArithOp::Add } else { ArithOp::Sub };
                (ExprKind::Binary { op, lhs, rhs }, TyId::INT)
            }
            ast::BinOp::And | ast::BinOp::Or => {
                let label = || format!("`{symbol}` works on `{}`", Ty::Bool);
                let lhs = Box::new(self.expect(*lhs, TyId::BOOL, label()));
                let rhs = Box::new(self.expect(*rhs, TyId::BOOL, label()));
                let op = if op == ast::BinOp::And { LogicOp::And } else { LogicOp::Or };
                (ExprKind::Logic { op, lhs, rhs }, TyId::BOOL)
            }
            ast::BinOp::Lt | ast::BinOp::Le | ast::BinOp::Gt | ast::BinOp::Ge | ast::BinOp::Eq | ast::BinOp::Ne => {
                let op = match op {
                    ast::BinOp::Lt => CmpOp::Lt,
                    ast::BinOp::Le => CmpOp::Le,
                    ast::BinOp::Gt => CmpOp::Gt,
                    ast::BinOp::Ge => CmpOp::Ge,
                    ast::BinOp::Eq => CmpOp::Eq,
                    _ => CmpOp::Ne,
                };
                // Order is for numbers; `==` and `!=` compare any two values of one type. The
                // left side says what the right must be.
                let lhs = if op.is_ordering() {
                    let label = format!("`{symbol}` compares numbers");
                    Box::new(self.expect(*lhs, TyId::INT, label))
                } else {
                    lhs
                };
                let label = format!("`{symbol}` compares two values of one type");
                let rhs = Box::new(self.expect(*rhs, lhs.ty, label));
                (ExprKind::Compare { op, lhs, rhs }, TyId::BOOL)
            }
            ast::BinOp::Mul | ast::BinOp::Div => {
                let reported = self.error(
                    Diagnostic::error(
                        Code::Unsupported,
                        format!("`{symbol}` isn't supported yet"),
                        span,
                        "not supported yet",
                    )
                    .with_note("multiplication and division arrive with fixed point"),
                );
                return Expr {
                    kind: ExprKind::Error(reported),
                    ty: TyId::ERROR,
                    span,
                };
            }
        };
        let failed = match &kind {
            ExprKind::Binary { lhs, rhs, .. } | ExprKind::Logic { lhs, rhs, .. } | ExprKind::Compare { lhs, rhs, .. } => {
                lhs.ty == TyId::ERROR || rhs.ty == TyId::ERROR
            }
            _ => false,
        };
        Expr {
            kind,
            ty: if failed { TyId::ERROR } else { ty },
            span,
        }
    }

    fn resolve_call(&mut self, scope: &Scope, path: &ast::Path, args: &[ast::Arg], span: Span) -> Expr {
        let error = |reported| Expr {
            kind: ExprKind::Error(reported),
            ty: TyId::ERROR,
            span,
        };

        let module = match &path.module {
            None => scope.module,
            Some(m) => {
                let symbol = self.interner.intern(&m.name);
                if !self.modules.contains_key(&Some(symbol)) {
                    let mut d = Diagnostic::error(
                        Code::UnknownModule,
                        format!("unknown module `{}`", m.name),
                        m.span,
                        "no module by this name",
                    );
                    if !m.name.starts_with('$') {
                        d = d.with_note("including other files isn't supported yet");
                    }
                    return error(self.error(d));
                }
                Some(symbol)
            }
        };

        let symbol = self.interner.intern(&path.name.name);
        let Some(&callee) = self.by_name.get(&(module, symbol)) else {
            let reported = self.error(Diagnostic::error(
                Code::UnknownSub,
                format!("unknown sub `{}`", path.name.name),
                path.name.span,
                "nothing by this name to call",
            ));
            // Resolve the arguments anyway, for the errors in them.
            for arg in args {
                self.resolve_expr(scope, &arg.value);
            }
            return error(reported);
        };

        let callee_name = self.interner.get(self.fns[callee].name).to_string();
        let defined = self.fns[callee].span;
        if self.fns[callee].kind == FnKind::State {
            let reported = self.error(
                Diagnostic::error(
                    Code::CallToState,
                    format!("`{callee_name}` is a state, not a sub"),
                    path.name.span,
                    "a state can't be called",
                )
                .with_secondary(defined, "the state is defined here")
                .with_note("a state is entered with `goto`, which arrives in phase 3"),
            );
            for arg in args {
                self.resolve_expr(scope, &arg.value);
            }
            return error(reported);
        }
        let mut resolved: Vec<Arg> = Vec::new();
        let mut given: Vec<Option<Span>> = vec![None; self.fns[callee].params().len()];
        // The last error in the call, if there was one.
        let mut reported = None;
        for arg in args {
            let value = self.resolve_value(scope, &arg.value);
            let Some(arg_name) = &arg.name else {
                reported = Some(self.error(Diagnostic::error(
                    Code::Unsupported,
                    "unnamed arguments aren't supported yet",
                    arg.span,
                    "not supported yet",
                )));
                continue;
            };
            let symbol = self.interner.intern(&arg_name.name);
            let f = &self.fns[callee];
            let Some(param) = f.params().position(|p| f.locals[p].name == symbol).map(ParamIdx::new) else {
                reported = Some(
                    self.error(
                        Diagnostic::error(
                            Code::UnknownArgument,
                            format!("`{callee_name}` has no parameter `{}`", arg_name.name),
                            arg_name.span,
                            "no such parameter",
                        )
                        .with_secondary(defined, format!("`{callee_name}` is defined here")),
                    ),
                );
                continue;
            };
            if let Some(first) = given[param.index()] {
                reported = Some(
                    self.error(
                        Diagnostic::error(
                            Code::DuplicateArgument,
                            format!("parameter `{}` of `{callee_name}` is given more than once", arg_name.name),
                            arg.span,
                            "given again here",
                        )
                        .with_secondary(first, "first given here"),
                    ),
                );
                continue;
            }
            given[param.index()] = Some(arg.span);
            let param_ty = f.locals[f.param(param)].ty;
            let label = format!(
                "parameter `{}` of `{callee_name}` is `{}`",
                arg_name.name,
                self.types.display(param_ty)
            );
            let value = self.expect(value, param_ty, label);
            if let ExprKind::Error(r) = value.kind {
                reported = Some(r);
            }
            resolved.push(Arg { param, value });
        }

        let f = &self.fns[callee];
        let missing: Vec<String> = given
            .iter()
            .enumerate()
            .filter(|(_, g)| g.is_none())
            .map(|(i, _)| format!("`{}`", self.interner.get(f.locals[f.param(ParamIdx::new(i))].name)))
            .collect();
        if !missing.is_empty() {
            let (s, list) = if missing.len() == 1 {
                ("", missing[0].clone())
            } else {
                ("s", missing.join(", "))
            };
            reported = Some(
                self.error(
                    Diagnostic::error(
                        Code::MissingArgument,
                        format!("call to `{callee_name}` is missing parameter{s} {list}"),
                        span,
                        format!("missing {list}"),
                    )
                    .with_secondary(defined, format!("`{callee_name}` is defined here")),
                ),
            );
        }

        if let Some(reported) = reported {
            return error(reported);
        }
        Expr {
            kind: ExprKind::Call { callee, args: resolved },
            ty: self.fns[callee].ret,
            span,
        }
    }

    /// A number literal as a word. Only plain whole numbers mean anything so far.
    fn literal(&mut self, n: &ast::Number) -> Result<i16, ErrorReported> {
        if !n.value.is_whole() || n.unit.is_some() {
            return Err(self.error(
                Diagnostic::error(
                    Code::UnsupportedLiteral,
                    format!("`{n}`: only whole numbers are supported so far"),
                    n.span,
                    "fractions and units aren't supported yet",
                )
                .with_note("fixed-point numbers with units arrive in phase 1"),
            ));
        }
        match i16::try_from(n.value.digits) {
            Ok(word) if word <= agc::Word::MAX_MAGNITUDE => Ok(word),
            _ => Err(self.error(
                Diagnostic::error(
                    Code::LiteralOutOfRange,
                    format!("integer literal {n} doesn't fit in a word"),
                    n.span,
                    "too large",
                )
                .with_note(format!(
                    "a {} is 15-bit ones' complement: −{1} to {1}",
                    Ty::Int,
                    agc::Word::MAX_MAGNITUDE
                )),
            )),
        }
    }
}
