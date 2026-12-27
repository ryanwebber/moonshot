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
        self, Arg, AsmOperand, BinOp, Expr, ExprKind, FnId, FnKind, Function, Hir, LocalId, LocalKind, ParamIdx, Stmt, StmtKind,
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
        let body = match &item.kind {
            ast::ItemKind::State { body, .. } | ast::ItemKind::Sub { body, .. } => body,
        };
        let end = Span::new(body.span.file, body.span.hi.saturating_sub(1), body.span.hi);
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
            body: Vec::new(),
            span: name.span,
            end,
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
            .with_help(format!("the only type so far is `{}`", Ty::Int)),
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

        let mut stmts = Vec::new();
        for stmt in &body.stmts {
            if let Some(kind) = self.resolve_stmt(&mut scope, stmt) {
                stmts.push(Stmt { kind, span: stmt.span });
            }
        }

        let f = &self.fns[id];
        let ret = f.ret;
        if ret != TyId::UNIT && !stmts.iter().any(|s| matches!(s.kind, StmtKind::Return(_))) {
            let name = self.interner.get(f.name).to_string();
            let span = f.span;
            self.error(
                Diagnostic::error(
                    Code::MissingReturn,
                    format!("`{name}` never returns a value"),
                    span,
                    format!("declared to return {}", self.types.display(ret)),
                )
                .with_help("end it with `return <value>;`"),
            );
        }
        self.fns[id].body = stmts;
    }

    fn resolve_stmt(&mut self, scope: &mut Scope, stmt: &ast::Stmt) -> Option<StmtKind> {
        Some(match &stmt.kind {
            ast::StmtKind::Let {
                binding: ast::Binding::Let,
                name,
                ty: Some(ty),
                init,
            } => {
                // The initialiser is resolved before the name is bound, so `let x = x + 1`
                // reads the outer `x`.
                let init = self.resolve_value(scope, init);
                let ty = self.resolve_type(ty);
                let symbol = self.interner.intern(&name.name);
                let local = self.fns[scope.f].locals.push(hir::Local {
                    name: symbol,
                    ty,
                    kind: LocalKind::Let,
                    span: name.span,
                });
                scope.names.push((symbol, local));
                StmtKind::Let { local, init }
            }
            ast::StmtKind::Expr(e) => StmtKind::Expr(self.resolve_expr(scope, e)),
            ast::StmtKind::Return(value) => {
                let f = &self.fns[scope.f];
                let (name, ret) = (self.interner.get(f.name).to_string(), f.ret);
                let value = value.as_ref().map(|v| self.resolve_value(scope, v));
                match (&value, ret == TyId::UNIT) {
                    (Some(v), true) => {
                        _ = self.error(
                            Diagnostic::error(
                                Code::UnexpectedReturnValue,
                                format!("`{name}` doesn't return a value"),
                                v.span,
                                "this value has nowhere to go",
                            )
                            .with_help(format!("declare the return type: `sub {name}(…) -> {}`", Ty::Int)),
                        )
                    }
                    (None, false) => {
                        _ = self.error(Diagnostic::error(
                            Code::MissingReturnValue,
                            format!("`{name}` must return a value"),
                            stmt.span,
                            "returns nothing",
                        ))
                    }
                    _ => {}
                }
                StmtKind::Return(value)
            }
            ast::StmtKind::Asm(asm) => self.resolve_asm(scope, asm)?,
            ast::StmtKind::Error => return None,
            ast::StmtKind::Let { .. }
            | ast::StmtKind::Assign { .. }
            | ast::StmtKind::Done
            | ast::StmtKind::If { .. }
            | ast::StmtKind::For { .. }
            | ast::StmtKind::While { .. } => {
                self.error(Diagnostic::error(
                    Code::Unsupported,
                    "this statement isn't supported yet",
                    stmt.span,
                    "not supported yet",
                ));
                return None;
            }
        })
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
                AsmOperand::Local(local)
            }
        };
        Some(StmtKind::Asm { op, operand })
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
        let (kind, ty) = match &e.kind {
            ast::ExprKind::Number(n) => match self.literal(n) {
                Ok(n) => (ExprKind::Int(n), TyId::INT),
                Err(reported) => (ExprKind::Error(reported), TyId::ERROR),
            },
            ast::ExprKind::Name(path) => {
                if let Some(module) = &path.module {
                    let reported = self.error(Diagnostic::error(
                        Code::Unsupported,
                        "names from other modules aren't supported yet",
                        module.span.to(path.name.span),
                        "only calls can name a module",
                    ));
                    (ExprKind::Error(reported), TyId::ERROR)
                } else {
                    match self.lookup_local(scope, &path.name) {
                        Ok(l) => (ExprKind::Local(l), self.fns[scope.f].locals[l].ty),
                        Err(reported) => (ExprKind::Error(reported), TyId::ERROR),
                    }
                }
            }
            ast::ExprKind::Call { callee, args } => return self.resolve_call(scope, callee, args, span),
            ast::ExprKind::Binary { op, lhs, rhs } => {
                let lhs = self.resolve_value(scope, lhs);
                let rhs = self.resolve_value(scope, rhs);
                let op = match op {
                    ast::BinOp::Add => BinOp::Add,
                    _ => {
                        let reported = self.error(Diagnostic::error(
                            Code::Unsupported,
                            format!("`{}` isn't supported yet", op.as_str()),
                            span,
                            "not supported yet",
                        ));
                        return Expr {
                            kind: ExprKind::Error(reported),
                            ty: TyId::ERROR,
                            span,
                        };
                    }
                };
                let ty = if lhs.ty == TyId::ERROR || rhs.ty == TyId::ERROR {
                    TyId::ERROR
                } else {
                    TyId::INT
                };
                (
                    ExprKind::Binary {
                        op,
                        lhs: Box::new(lhs),
                        rhs: Box::new(rhs),
                    },
                    ty,
                )
            }
            ast::ExprKind::Bool(_) | ast::ExprKind::Unary { .. } | ast::ExprKind::Cast { .. } => {
                let reported = self.error(Diagnostic::error(
                    Code::Unsupported,
                    "this expression isn't supported yet",
                    span,
                    "not supported yet",
                ));
                (ExprKind::Error(reported), TyId::ERROR)
            }
        };
        Expr { kind, ty, span }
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
