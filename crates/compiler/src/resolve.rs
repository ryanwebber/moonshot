//! Name resolution and type checking: AST → HIR.
//!
//! Two passes over the modules. The first declares every function, so bodies can call functions
//! defined after them; the second resolves the bodies. Every error is collected, and an
//! expression that fails becomes `ExprKind::Error` so one mistake doesn't cause others.

use std::collections::HashMap;

use agc::{
    Op, OperandKind,
    arith::{self, Precision, fixed::decimal},
    runtime::{self, SymbolKind},
};
use syntax::{
    Code, Diagnostic, Diagnostics, ErrorReported, FileId, Span, ast,
    index::{Idx, IndexVec, to_u32},
};

use crate::{
    TEST_WORDS,
    hir::{
        self, Arg, ArithOp, AsmOperand, CmpOp, Conversion, Expr, ExprKind, FnId, FnKind, Function, Hir, LocalId, LocalKind,
        LogicOp, ParamIdx, Stmt, StmtKind, UnOp,
    },
    literal,
    symbol::{Interner, Symbol},
    types::{self, MAX_SCALE, TyId, Types, scale_in_range},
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
        reported: None,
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
    /// An error reported so far, if there is one: what stands behind a type that failed to resolve.
    reported: Option<ErrorReported>,
}

/// The locals in scope while resolving a body: later entries shadow earlier ones.
struct Scope {
    module: Option<Symbol>,
    f: FnId,
    names: Vec<(Symbol, LocalId)>,
}

impl Resolver<'_> {
    fn error(&mut self, diagnostic: Diagnostic) -> ErrorReported {
        let reported = self.diagnostics.emit(diagnostic);
        self.reported = Some(reported);
        reported
    }

    /// Proof of an error reported earlier, for an expression whose type is `Error` because of it.
    fn reported(&self) -> ErrorReported {
        self.reported.expect("a type that failed to resolve was reported")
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

    /// A type the programmer wrote: `int`, `bool`, `sp<Bk>` or `dp<Bk>`. A wrong one is reported
    /// and becomes `Error`, so the code that uses it is still checked without more errors about it.
    fn resolve_type(&mut self, ty: &ast::TypeRef) -> TyId {
        let name = ty.name.name.as_str();
        let precision = match name {
            "sp" => Precision::Single,
            "dp" => Precision::Double,
            "int" | "bool" => {
                if let Some(arg) = ty.args.first() {
                    self.error(Diagnostic::error(
                        Code::BadTypeArgument,
                        format!("`{name}` takes no scale"),
                        arg.span(),
                        "remove this",
                    ));
                    return TyId::ERROR;
                }
                return if name == "int" { TyId::INT } else { TyId::BOOL };
            }
            _ => {
                self.error(
                    Diagnostic::error(
                        Code::UnknownType,
                        format!("unknown type `{name}`"),
                        ty.name.span,
                        "not a type",
                    )
                    .with_help("the types so far are `int`, `bool`, `sp<Bk>` and `dp<Bk>`"),
                );
                return TyId::ERROR;
            }
        };
        let bad_argument = |span| {
            Diagnostic::error(
                Code::BadTypeArgument,
                format!("`{name}` takes a scale, such as `{name}<B3>`"),
                span,
                "expected one scale, `Bk`",
            )
            .with_note("`Bk` stores a value as value / 2^k: an `sp<B3>` holds values between -8 and 8")
        };
        let arg = match ty.args.as_slice() {
            [arg] => arg,
            [] => {
                self.error(bad_argument(ty.name.span));
                return TyId::ERROR;
            }
            [_, extra, ..] => {
                self.error(bad_argument(extra.span()));
                return TyId::ERROR;
            }
        };
        // `B3` is one name; `B-6` is the name `B`, a minus and a number.
        let k = match arg {
            ast::TypeArg::Name(ident) => ident
                .name
                .strip_prefix('B')
                .filter(|digits| !digits.is_empty() && digits.bytes().all(|b| b.is_ascii_digit()))
                .map(|digits| digits.parse::<i64>().unwrap_or(i64::MAX)),
            ast::TypeArg::Minus { name, number } if name.name == "B" && number.unit.is_none() && number.value.is_whole() => {
                Some(i64::try_from(number.value.digits).map_or(i64::MIN, |k| -k))
            }
            ast::TypeArg::Minus { .. } => None,
        };
        let Some(k) = k else {
            self.error(bad_argument(arg.span()));
            return TyId::ERROR;
        };
        let Some(scale) = scale_in_range(k) else {
            self.error(scale_out_of_range(format!("scale {k} is out of range"), arg.span()));
            return TyId::ERROR;
        };
        self.types.num(arith::Ty { precision, scale })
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
                let (ty, init) = match ty {
                    Some(ty) => {
                        let ty = self.resolve_type(ty);
                        let init = self.resolve_value(scope, init, self.hint(ty));
                        let label = format!("`{}` is declared `{}`", name.name, self.types.display(ty));
                        (ty, self.coerce(init, ty, label))
                    }
                    None => {
                        let init = self.resolve_value(scope, init, Hint::None);
                        (init.ty, init)
                    }
                };
                let kind = match binding {
                    ast::Binding::Let => LocalKind::Let,
                    ast::Binding::Var => LocalKind::Var,
                };
                let local = self.new_local(scope, name, ty, kind);
                StmtKind::Let { local, init }
            }
            ast::StmtKind::Assign { target, value } => {
                let Ok(local) = self.lookup_local(scope, target) else {
                    self.resolve_value(scope, value, Hint::None);
                    return None;
                };
                let ty = self.fns[scope.f].locals[local].ty;
                let value = self.resolve_value(scope, value, self.hint(ty));
                self.assignable(scope, local, target, "assigned here")?;
                let label = format!("`{}` is a `{}`", target.name, self.types.display(ty));
                let value = self.coerce(value, ty, label);
                StmtKind::Assign { local, value }
            }
            ast::StmtKind::Expr(e) => StmtKind::Expr(self.resolve_expr(scope, e, Hint::None)),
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
                let hint = self.hint(ret);
                let value = value.as_ref().map(|v| self.resolve_value(scope, v, hint));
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
                        Some(self.coerce(v, ret, label))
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
        let cond = self.resolve_value(scope, e, Hint::None);
        self.expect(cond, TyId::BOOL, "a condition must be a `bool`".to_string())
    }

    /// A constant `int`: a literal, or a negated one. `what` says what needs it, for the error.
    fn constant(&mut self, e: &ast::Expr, what: &str) -> Result<i16, ErrorReported> {
        let Some((n, negative)) = literal_of(e) else {
            return Err(self.error(
                Diagnostic::error(
                    Code::NotConstant,
                    format!("{what} must be a constant"),
                    e.span,
                    "not a constant",
                )
                .with_note("every loop's count is known when the program is compiled"),
            ));
        };
        let value = self.literal(n, negative, e.span, Hint::Num(arith::Ty::INT));
        match value.kind {
            ExprKind::Num(n) => Ok(i16::try_from(n.units()).expect("an `int` is a word")),
            ExprKind::Error(reported) => Err(reported),
            _ => unreachable!("a literal is a number or an error"),
        }
    }

    /// What a literal or a quotient in an expression whose place has type `ty` takes its type
    /// from.
    fn hint(&self, ty: TyId) -> Hint {
        self.types.get(ty).num().map_or(Hint::None, Hint::Num)
    }

    /// `e`, converted to `want` if that's implicit (semantics 2.4): a number widens to a type that
    /// holds its range. Otherwise the error says how to convert it, or that it's the wrong type.
    fn coerce(&mut self, e: Expr, want: TyId, label: String) -> Expr {
        let (Some(from), Some(to)) = (self.types.get(e.ty).num(), self.types.get(want).num()) else {
            return self.expect(e, want, label);
        };
        if from == to {
            return e;
        }
        if to.holds(from) {
            return widen(e, want);
        }
        let (want_name, got_name) = (self.types.display(want), self.types.display(e.ty));
        let reported = self.error(
            Diagnostic::error(
                Code::NoImplicitConversion,
                format!("`{got_name}` doesn't implicitly convert to `{want_name}`"),
                e.span,
                format!("this is `{got_name}`"),
            )
            .with_note(label)
            .with_note(format!("`{want_name}` doesn't hold every value of `{got_name}`"))
            .with_help(format!("convert it with `as {want_name}`, which checks that the value fits")),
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

    /// Resolves an expression whose value is used: one with no value, such as a call to a sub
    /// that returns nothing, is an error here.
    fn resolve_value(&mut self, scope: &Scope, e: &ast::Expr, hint: Hint) -> Expr {
        let value = self.resolve_expr(scope, e, hint);
        if value.ty != TyId::UNIT {
            return value;
        }
        let d = match &value.kind {
            ExprKind::Call { callee, .. } => {
                let callee = &self.fns[*callee];
                let name = self.interner.get(callee.name).to_string();
                Diagnostic::error(
                    Code::NoValue,
                    format!("`{name}` doesn't return a value, but its result is used"),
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

    fn resolve_expr(&mut self, scope: &Scope, e: &ast::Expr, hint: Hint) -> Expr {
        let span = e.span;
        if let Some((n, negative)) = literal_of(e) {
            return self.literal(n, negative, span, hint);
        }
        let (kind, ty) = match &e.kind {
            ast::ExprKind::Number(_) => unreachable!("a literal is resolved above"),
            ast::ExprKind::Bool(b) => (ExprKind::Bool(*b), TyId::BOOL),
            ast::ExprKind::Name(path) => {
                if let Some(module) = &path.module {
                    let reported = self.error(Diagnostic::error(
                        Code::Unsupported,
                        "names from other modules aren't supported yet",
                        module.span.to(path.name.span),
                        "only calls can name a module",
                    ));
                    return error_expr(reported, span);
                }
                match self.lookup_local(scope, &path.name) {
                    Ok(l) => (ExprKind::Local(l), self.fns[scope.f].locals[l].ty),
                    Err(reported) => return error_expr(reported, span),
                }
            }
            ast::ExprKind::Call { callee, args } => return self.resolve_call(scope, callee, args, span, hint),
            ast::ExprKind::Unary {
                op: ast::UnOp::Neg,
                operand,
            } => {
                let operand = self.resolve_value(scope, operand, hint);
                return self.number_op(UnOp::Neg, operand, span);
            }
            ast::ExprKind::Unary {
                op: ast::UnOp::Not,
                operand,
            } => {
                let operand = self.resolve_value(scope, operand, Hint::None);
                let operand = self.expect(operand, TyId::BOOL, "`not` works on `bool`".to_string());
                if let ExprKind::Error(reported) = operand.kind {
                    return error_expr(reported, span);
                }
                let operand = Box::new(operand);
                (ExprKind::Unary { op: UnOp::Not, operand }, TyId::BOOL)
            }
            ast::ExprKind::Binary { op, lhs, rhs } => return self.binary(scope, *op, lhs, rhs, span, hint),
            ast::ExprKind::Cast { expr, ty } => return self.cast(scope, expr, ty, span),
        };
        self.typed(kind, ty, span)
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
    fn operand_num(&mut self, e: &Expr, label: impl FnOnce() -> String) -> Result<arith::Ty, ErrorReported> {
        if let ExprKind::Error(reported) = e.kind {
            return Err(reported);
        }
        match self.types.get(e.ty).num() {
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

    /// `-x` or `abs(x)`: a number of the same type.
    fn number_op(&mut self, op: UnOp, operand: Expr, span: Span) -> Expr {
        let ty = operand.ty;
        if let Err(reported) = self.operand_num(&operand, || format!("`{}` works on numbers", op.symbol())) {
            return error_expr(reported, span);
        }
        let operand = Box::new(operand);
        Expr {
            kind: ExprKind::Unary { op, operand },
            ty,
            span,
        }
    }

    /// The two operands of `+`, `-` or a comparison. A literal takes its type from the other
    /// operand (semantics 2.3), so that one is resolved first.
    fn operands(&mut self, scope: &Scope, lhs: &ast::Expr, rhs: &ast::Expr, hint: Hint) -> (Expr, Expr) {
        let from = |cx: &Self, e: &Expr| cx.types.get(e.ty).num().map_or(hint, Hint::Num);
        match (literal_of(lhs).is_some(), literal_of(rhs).is_some()) {
            (false, true) => {
                let lhs = self.resolve_value(scope, lhs, hint);
                let rhs = self.resolve_value(scope, rhs, from(self, &lhs));
                (lhs, rhs)
            }
            (true, false) => {
                let rhs = self.resolve_value(scope, rhs, hint);
                let lhs = self.resolve_value(scope, lhs, from(self, &rhs));
                (lhs, rhs)
            }
            _ => (self.resolve_value(scope, lhs, hint), self.resolve_value(scope, rhs, hint)),
        }
    }

    fn binary(&mut self, scope: &Scope, op: ast::BinOp, lhs: &ast::Expr, rhs: &ast::Expr, span: Span, hint: Hint) -> Expr {
        let symbol = op.as_str();
        let works_on_numbers = || format!("`{symbol}` works on numbers");
        let (kind, ty) = match op {
            ast::BinOp::Add | ast::BinOp::Sub => {
                let (lhs, rhs) = self.operands(scope, lhs, rhs, hint);
                let (a, b) = match (
                    self.operand_num(&lhs, works_on_numbers),
                    self.operand_num(&rhs, works_on_numbers),
                ) {
                    (Ok(a), Ok(b)) => (a, b),
                    (Err(reported), _) | (_, Err(reported)) => return error_expr(reported, span),
                };
                // The larger scale, and `dp` if either is (semantics 3.1).
                let ty = self.types.num(arith::Ty::common(a, b));
                let op = if op == ast::BinOp::Add { ArithOp::Add } else { ArithOp::Sub };
                let (lhs, rhs) = (Box::new(widen(lhs, ty)), Box::new(widen(rhs, ty)));
                (ExprKind::Binary { op, lhs, rhs }, ty)
            }
            ast::BinOp::Mul => {
                let lhs = self.resolve_value(scope, lhs, Hint::Factor);
                let rhs = self.resolve_value(scope, rhs, Hint::Factor);
                let (a, b) = match (
                    self.operand_num(&lhs, works_on_numbers),
                    self.operand_num(&rhs, works_on_numbers),
                ) {
                    (Ok(a), Ok(b)) => (a, b),
                    (Err(reported), _) | (_, Err(reported)) => return error_expr(reported, span),
                };
                if a.precision == Precision::Double && b.precision == Precision::Double {
                    let reported = self.error(
                        Diagnostic::error(
                            Code::Unsupported,
                            "`dp` times `dp` isn't supported yet",
                            span,
                            "not supported yet",
                        )
                        .with_note("it's the interpreter's `DMP` (semantics 3.4)")
                        .with_help("convert one side to an `sp` with `as`"),
                    );
                    return error_expr(reported, span);
                }
                let k = i64::from(a.scale.exponent()) + i64::from(b.scale.exponent());
                let Some(scale) = scale_in_range(k) else {
                    let reported = self.error(scale_out_of_range(
                        format!("the product's scale, B{k}, is out of range"),
                        span,
                    ));
                    return error_expr(reported, span);
                };
                let (lhs, rhs) = (Box::new(lhs), Box::new(rhs));
                (ExprKind::Mul { lhs, rhs }, self.types.num(arith::Ty::dp(scale)))
            }
            ast::BinOp::Div => {
                let lhs = self.resolve_value(scope, lhs, Hint::Factor);
                let rhs = self.resolve_value(scope, rhs, Hint::Factor);
                let (a, b) = match (
                    self.operand_num(&lhs, works_on_numbers),
                    self.operand_num(&rhs, works_on_numbers),
                ) {
                    (Ok(a), Ok(b)) => (a, b),
                    (Err(reported), _) | (_, Err(reported)) => return error_expr(reported, span),
                };
                if b.precision == Precision::Double {
                    let reported = self.error(
                        Diagnostic::error(
                            Code::Unsupported,
                            "dividing by a `dp` isn't supported yet",
                            span,
                            "not supported yet",
                        )
                        .with_note("it's the interpreter's `DDV` (semantics 3.4)")
                        .with_help("convert the divisor to an `sp` with `as`"),
                    );
                    return error_expr(reported, span);
                }
                // The scale of what the quotient goes into, or B(a−b) (semantics 3.1).
                let scale = match hint {
                    Hint::Num(ty) => ty.scale,
                    Hint::None | Hint::Factor => {
                        let k = i64::from(a.scale.exponent()) - i64::from(b.scale.exponent());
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
                let (lhs, rhs) = (Box::new(lhs), Box::new(rhs));
                (ExprKind::Div { lhs, rhs }, self.types.num(arith::Ty::sp(scale)))
            }
            ast::BinOp::And | ast::BinOp::Or => {
                let label = || format!("`{symbol}` works on `bool`");
                let lhs = self.resolve_value(scope, lhs, Hint::None);
                let rhs = self.resolve_value(scope, rhs, Hint::None);
                let lhs = self.expect(lhs, TyId::BOOL, label());
                let rhs = self.expect(rhs, TyId::BOOL, label());
                for side in [&lhs, &rhs] {
                    if let ExprKind::Error(reported) = side.kind {
                        return error_expr(reported, span);
                    }
                }
                let op = if op == ast::BinOp::And { LogicOp::And } else { LogicOp::Or };
                (
                    ExprKind::Logic {
                        op,
                        lhs: Box::new(lhs),
                        rhs: Box::new(rhs),
                    },
                    TyId::BOOL,
                )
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
                let (lhs, rhs) = self.operands(scope, lhs, rhs, Hint::None);
                return self.compare(op, lhs, rhs, span);
            }
        };
        Expr { kind, ty, span }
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
        let (lhs, rhs) = match (self.types.get(lhs.ty).num(), self.types.get(rhs.ty).num()) {
            (Some(a), Some(b)) => {
                let Some(exact) = exact_common(a, b) else {
                    let reported = self.error(
                        Diagnostic::error(
                            Code::Unsupported,
                            format!("comparing an `{a}` with a `{b}` exactly needs more than two words"),
                            span,
                            "not supported",
                        )
                        .with_help("convert one side with `as` first"),
                    );
                    return error_expr(reported, span);
                };
                let ty = self.types.num(exact);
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

    /// `value as ty`: a conversion between numbers, checked when it can lose range (semantics
    /// 2.4).
    fn cast(&mut self, scope: &Scope, value: &ast::Expr, ty: &ast::TypeRef, span: Span) -> Expr {
        let to = self.resolve_type(ty);
        let value = self.resolve_value(scope, value, self.hint(to));
        if let ExprKind::Error(reported) = value.kind {
            return error_expr(reported, span);
        }
        if to == TyId::ERROR {
            return error_expr(self.reported(), span);
        }
        let (Some(from_num), Some(to_num)) = (self.types.get(value.ty).num(), self.types.get(to).num()) else {
            let (from, to) = (self.types.display(value.ty), self.types.display(to));
            let reported = self.error(
                Diagnostic::error(
                    Code::BadCast,
                    format!("`as` can't convert `{from}` to `{to}`"),
                    span,
                    "`as` converts a number to a number",
                )
                .with_help("use an `if` to choose a number for each value"),
            );
            return error_expr(reported, span);
        };
        if from_num == to_num {
            return Expr { span, ..value };
        }
        let kind = if to_num.holds(from_num) {
            Conversion::Widen
        } else {
            Conversion::Narrow
        };
        Expr {
            kind: ExprKind::Convert {
                operand: Box::new(value),
                kind,
            },
            ty: to,
            span,
        }
    }

    fn resolve_call(&mut self, scope: &Scope, path: &ast::Path, args: &[ast::Arg], span: Span, hint: Hint) -> Expr {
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
                    return error_expr(self.error(d), span);
                }
                Some(symbol)
            }
        };

        let symbol = self.interner.intern(&path.name.name);
        let Some(&callee) = self.by_name.get(&(module, symbol)) else {
            let intrinsic = match (path.module.as_ref().map(|m| m.name.as_str()), path.name.name.as_str()) {
                (None, "abs") => Some(Intrinsic::Abs),
                (Some("$tests"), "set_raw") => Some(Intrinsic::SetRaw),
                _ => None,
            };
            if let Some(intrinsic) = intrinsic {
                return self.intrinsic(scope, intrinsic, args, span, hint);
            }
            let reported = self.error(Diagnostic::error(
                Code::UnknownSub,
                format!("unknown sub `{}`", path.name.name),
                path.name.span,
                "nothing by this name to call",
            ));
            self.resolve_args_for_errors(scope, args);
            return error_expr(reported, span);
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
            self.resolve_args_for_errors(scope, args);
            return error_expr(reported, span);
        }
        let names: Vec<Symbol> = {
            let f = &self.fns[callee];
            f.params().map(|p| f.locals[p].name).collect()
        };
        let (matched, mut reported) = self.match_args(scope, &callee_name, defined, &names, args, span);
        // In the order they're written, which is the order they're evaluated in.
        let mut resolved: Vec<Arg> = Vec::new();
        for (param, arg) in matched {
            let f = &self.fns[callee];
            let param = ParamIdx::new(param);
            let param_ty = f.locals[f.param(param)].ty;
            let label = format!(
                "parameter `{}` of `{callee_name}` is `{}`",
                self.interner.get(names[param.index()]),
                self.types.display(param_ty)
            );
            let value = self.resolve_value(scope, &arg.value, self.hint(param_ty));
            let value = self.coerce(value, param_ty, label);
            if let ExprKind::Error(r) = value.kind {
                reported = Some(r);
            }
            resolved.push(Arg { param, value });
        }

        if let Some(reported) = reported {
            return error_expr(reported, span);
        }
        let ret = self.fns[callee].ret;
        self.typed(ExprKind::Call { callee, args: resolved }, ret, span)
    }

    /// The arguments of a call that failed before them, resolved only for the errors in them.
    fn resolve_args_for_errors(&mut self, scope: &Scope, args: &[ast::Arg]) {
        for arg in args {
            self.resolve_expr(scope, &arg.value, Hint::None);
        }
    }

    /// Matches named arguments to the parameters `params` of `callee`: each argument that matches
    /// one, in the order they're written, with its parameter's index, and the last error found.
    /// An argument that matches nothing is resolved here, for the errors in it.
    fn match_args<'e>(
        &mut self,
        scope: &Scope,
        callee: &str,
        defined: Span,
        params: &[Symbol],
        args: &'e [ast::Arg],
        span: Span,
    ) -> (Vec<(usize, &'e ast::Arg)>, Option<ErrorReported>) {
        let mut given: Vec<Option<Span>> = vec![None; params.len()];
        let mut matched = Vec::new();
        let mut reported = None;
        for arg in args {
            let Some(arg_name) = &arg.name else {
                self.resolve_expr(scope, &arg.value, Hint::None);
                reported = Some(self.error(Diagnostic::error(
                    Code::Unsupported,
                    "unnamed arguments aren't supported yet",
                    arg.span,
                    "not supported yet",
                )));
                continue;
            };
            let symbol = self.interner.intern(&arg_name.name);
            let Some(param) = params.iter().position(|&p| p == symbol) else {
                self.resolve_expr(scope, &arg.value, Hint::None);
                reported = Some(
                    self.error(
                        Diagnostic::error(
                            Code::UnknownArgument,
                            format!("`{callee}` has no parameter `{}`", arg_name.name),
                            arg_name.span,
                            "no such parameter",
                        )
                        .with_secondary(defined, format!("`{callee}` is defined here")),
                    ),
                );
                continue;
            };
            if let Some(first) = given[param] {
                self.resolve_expr(scope, &arg.value, Hint::None);
                reported = Some(
                    self.error(
                        Diagnostic::error(
                            Code::DuplicateArgument,
                            format!("parameter `{}` of `{callee}` is given more than once", arg_name.name),
                            arg.span,
                            "given again here",
                        )
                        .with_secondary(first, "first given here"),
                    ),
                );
                continue;
            }
            given[param] = Some(arg.span);
            matched.push((param, arg));
        }

        let missing: Vec<String> = given
            .iter()
            .zip(params)
            .filter(|(given, _)| given.is_none())
            .map(|(_, &p)| format!("`{}`", self.interner.get(p)))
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
                        format!("call to `{callee}` is missing parameter{s} {list}"),
                        span,
                        format!("missing {list}"),
                    )
                    .with_secondary(defined, format!("`{callee}` is defined here")),
                ),
            );
        }
        (matched, reported)
    }

    /// A call to something the compiler provides rather than a sub.
    fn intrinsic(&mut self, scope: &Scope, intrinsic: Intrinsic, args: &[ast::Arg], span: Span, hint: Hint) -> Expr {
        match intrinsic {
            Intrinsic::Abs => {
                let [arg] = args else {
                    self.resolve_args_for_errors(scope, args);
                    let reported = self.error(Diagnostic::error(
                        Code::MissingArgument,
                        format!("`abs` takes one argument, but this gives it {}", args.len()),
                        span,
                        "expected `abs(x)`",
                    ));
                    return error_expr(reported, span);
                };
                if let Some(name) = &arg.name {
                    self.resolve_args_for_errors(scope, args);
                    let reported = self.error(Diagnostic::error(
                        Code::UnknownArgument,
                        format!("`abs` has no parameter `{}`", name.name),
                        name.span,
                        "write `abs(x)`, with no name",
                    ));
                    return error_expr(reported, span);
                }
                let operand = self.resolve_value(scope, &arg.value, hint);
                self.number_op(UnOp::Abs, operand, span)
            }
            Intrinsic::SetRaw => {
                let params = [self.interner.intern("slot"), self.interner.intern("value")];
                let (matched, reported) = self.match_args(scope, "set_raw", span, &params, args, span);
                let arg = |i: usize| matched.iter().find(|(p, _)| *p == i).map(|&(_, a)| a);
                let (slot_arg, value_arg) = (arg(0), arg(1));
                let slot = slot_arg.map(|a| self.constant(&a.value, "a test word's slot"));
                let value = value_arg.map(|a| self.resolve_value(scope, &a.value, Hint::None));
                if let Some(reported) = reported {
                    return error_expr(reported, span);
                }
                let (Some(slot), Some(value)) = (slot, value) else {
                    unreachable!("an argument that's missing is reported")
                };
                let slot = match slot {
                    Ok(slot) => slot,
                    Err(reported) => return error_expr(reported, span),
                };
                let ty = match self.operand_num(&value, || "`set_raw` stores a number's words".to_string()) {
                    Ok(ty) => ty,
                    Err(reported) => return error_expr(reported, span),
                };
                let words = types::Ty::Num(ty).words();
                let slot = match u8::try_from(slot) {
                    Ok(slot) if u32::from(slot) + words <= u32::from(TEST_WORDS) => slot,
                    _ => {
                        let reported = self.error(Diagnostic::error(
                            Code::LiteralOutOfRange,
                            format!("a `{ty}` at slot {slot} doesn't fit in the {TEST_WORDS} test words"),
                            slot_arg.map_or(span, |a| a.value.span),
                            format!("the test words are 0 to {}", TEST_WORDS - 1),
                        ));
                        return error_expr(reported, span);
                    }
                };
                Expr {
                    kind: ExprKind::SetRaw {
                        slot,
                        value: Box::new(value),
                    },
                    ty: TyId::UNIT,
                    span,
                }
            }
        }
    }

    /// A number literal, negated if `negative`, rounded to the type `hint` gives it (semantics
    /// 2.3). `span` covers the minus.
    fn literal(&mut self, n: &ast::Number, negative: bool, span: Span, hint: Hint) -> Expr {
        let text = if negative { format!("-{n}") } else { n.to_string() };
        if n.unit.is_some() {
            let reported = self.error(
                Diagnostic::error(
                    Code::UnsupportedLiteral,
                    format!("`{text}`: units aren't supported yet"),
                    span,
                    "a unit",
                )
                .with_note("units arrive in phase 1b"),
            );
            return error_expr(reported, span);
        }
        let ty = match hint {
            Hint::Num(ty) => ty,
            Hint::Factor => match literal::smallest_sp(n.value) {
                Some(ty) => ty,
                None => {
                    let reported = self.error(scale_out_of_range(format!("`{text}` is beyond every scale"), span));
                    return error_expr(reported, span);
                }
            },
            Hint::None if n.value.is_whole() => arith::Ty::INT,
            Hint::None => {
                let reported = self.error(
                    Diagnostic::error(
                        Code::UntypedLiteral,
                        format!("`{text}` needs a type"),
                        span,
                        "a fraction could have any scale",
                    )
                    .with_help(format!("give it one, as in `let a: sp<B0> = {text};`, or with `as`")),
                );
                return error_expr(reported, span);
            }
        };
        let shown = types::Ty::Num(ty);
        let Some(value) = literal::round(n.value, negative, ty) else {
            let range = if ty == arith::Ty::INT {
                format!("`int` holds {} to {}", -agc::Word::MAX_MAGNITUDE, agc::Word::MAX_MAGNITUDE)
            } else {
                let limit = decimal(1, i32::from(ty.scale.exponent()));
                format!("`{shown}` holds values strictly between -{limit} and {limit}")
            };
            let reported = self.error(
                Diagnostic::error(
                    Code::LiteralOutOfRange,
                    format!("`{text}` doesn't fit in `{shown}`"),
                    span,
                    if negative { "too negative" } else { "too large" },
                )
                .with_note(range),
            );
            return error_expr(reported, span);
        };
        let error = literal::relative_error(n.value, value);
        if error > 0.001 {
            let (units, exponent) = value.exact();
            self.diagnostics.warn(
                Diagnostic::warning(
                    Code::LiteralRounded,
                    format!("`{text}` is {} as an `{shown}`", decimal(units, exponent)),
                    span,
                    format!("rounded by {:.1}%", error * 100.0),
                )
                .with_help("a smaller scale has finer steps"),
            );
        }
        Expr {
            kind: ExprKind::Num(value),
            ty: self.types.num(ty),
            span,
        }
    }
}

/// What a literal takes its type from (semantics 2.3), and a quotient its scale (3.1).
#[derive(Debug, Clone, Copy)]
enum Hint {
    /// Nothing: a whole literal is an `int`, and a fraction is an error.
    None,
    /// The type of the place it goes, or of the other operand.
    Num(arith::Ty),
    /// An operand of `*` or `/`: a literal gets the smallest `sp` that holds it.
    Factor,
}

#[derive(Debug, Clone, Copy)]
enum Intrinsic {
    /// `abs(x)`.
    Abs,
    /// `$tests::set_raw(slot: n, value: e)`.
    SetRaw,
}

/// The literal `e` is, with whether it's negated: `3` or `-3`.
fn literal_of(e: &ast::Expr) -> Option<(&ast::Number, bool)> {
    match &e.kind {
        ast::ExprKind::Number(n) => Some((n, false)),
        ast::ExprKind::Unary {
            op: ast::UnOp::Neg,
            operand,
        } => match &operand.kind {
            ast::ExprKind::Number(n) => Some((n, true)),
            _ => None,
        },
        _ => None,
    }
}

fn error_expr(reported: ErrorReported, span: Span) -> Expr {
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

fn scale_out_of_range(message: String, span: Span) -> Diagnostic {
    Diagnostic::error(Code::ScaleOutOfRange, message, span, "out of range").with_note(format!(
        "scales are B-{MAX_SCALE} to B{MAX_SCALE}, far more than any quantity needs"
    ))
}
