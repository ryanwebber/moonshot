//! Name resolution: AST → HIR.
//!
//! Declarations come first, so a body can call a function defined after it and a type can name
//! one declared after it: every name in every module, then every `type` item, then each
//! function's signature, then the bodies. Names become ids, written types become
//! `TyId`s and named arguments are matched to parameters; the rest is `typeck`'s, so every
//! expression's type is left `UNKNOWN`. Every error is collected, and an expression that fails
//! becomes `ExprKind::Error` so one mistake doesn't cause others.

use std::collections::HashMap;

use agc::{
    Op, OperandKind,
    arith::{self, Fixed, Precision},
    runtime::{self, SymbolKind},
};
use syntax::{
    Code, Diagnostic, Diagnostics, ErrorReported, FileId, Span, ast, define_id,
    index::{Idx, IndexVec, to_u32},
};

use crate::{
    TEST_WORDS,
    alarm::{AlarmCode, BadAlarmCode},
    effect::Effect,
    hir::{
        self, Arg, ArithMode, ArithOp, AsmOperand, CmpOp, ConstDef, ConstDefId, Expr, ExprKind, FieldValue, FnId, FnKind,
        Function, Guard, Hir, LocalId, LocalKind, LogicOp, Module, ModuleId, ModuleName, ParamIdx, Stmt, StmtKind, UnOp,
    },
    literal::{self, Literal},
    symbol::{Interner, Symbol},
    typeck::scale_out_of_range,
    types::{EnumDef, EnumId, FieldIdx, Num, Ty, TyId, Types, VariantIdx, exact, scale_in_range},
    units::{MAX_POWER, Unit, UnitError},
};

/// One parsed file.
#[derive(Clone, Copy)]
pub struct ParsedFile<'a> {
    pub file: FileId,
    pub ast: &'a ast::Module,
}

/// Resolves the entry file and the standard library's modules, each with its name (`$tests`).
pub fn resolve<'ast>(
    entry: ParsedFile<'ast>,
    stdlib: &[(&str, ParsedFile<'ast>)],
    interner: &mut Interner,
    types: &mut Types,
    diagnostics: &mut Diagnostics,
) -> Option<Hir> {
    let mut cx = Resolver {
        interner,
        types,
        diagnostics,
        modules: IndexVec::new(),
        fns: IndexVec::new(),
        type_defs: IndexVec::new(),
        const_decls: IndexVec::new(),
        consts: IndexVec::new(),
        defs: HashMap::new(),
        named: HashMap::new(),
        reported: None,
    };

    let entry_module = cx.add_module(ModuleName::Entry, entry);
    debug_assert_eq!(entry_module, ModuleId::ENTRY);
    let mut files = vec![(entry_module, entry)];
    for &(name, file) in stdlib {
        let name = ModuleName::Named(cx.interner.intern(name));
        files.push((cx.add_module(name, file), file));
    }

    // Declarations are order-independent (semantics 2.1.1): every name is declared before any
    // type is resolved, and every type before any signature uses it.
    let mut fns = Vec::new();
    for (module, file) in files {
        for item in &file.ast.items {
            match &item.kind {
                ast::ItemKind::Type { name, def } => cx.declare_type(module, name, def),
                ast::ItemKind::Const { name, ty, value } => cx.declare_const(module, name, ty, value),
                ast::ItemKind::State { .. } | ast::ItemKind::Sub { .. } => fns.push((cx.declare(module, item), item)),
            }
        }
    }
    for id in cx.type_defs.ids() {
        cx.type_of(id, None);
    }
    for id in cx.const_decls.ids() {
        // An error is reported, and each use becomes `ExprKind::Error`.
        let _ = cx.const_of(id, None);
    }
    for &(id, item) in &fns {
        cx.resolve_signature(id, item);
    }
    for (id, item) in fns {
        cx.resolve_body(id, item);
    }

    let main_symbol = cx.interner.intern("main");
    let main = match cx.defs.get(&(ModuleId::ENTRY, main_symbol)) {
        Some(&Def::Fn(f)) => Some(f),
        Some(Def::Type(_) | Def::Const(_)) | None => None,
    };
    if let Some(main) = main {
        cx.check_main(main);
    } else {
        cx.diagnostics.emit(
            Diagnostic::unlabelled(Code::NoMain, "the program has no `main`", Span::new(entry.file, 0, 0))
                .with_help("add `state main () [] { … }`, where the program starts"),
        );
    }

    Some(Hir {
        modules: cx.modules,
        fns: cx.fns,
        consts: cx.consts,
        main: main?,
    })
}

/// What a name in a module stands for. Types, constants and functions share the one namespace, so
/// a type and a sub can't share a name.
#[derive(Clone, Copy)]
enum Def {
    Fn(FnId),
    Type(TypeDefId),
    Const(ConstDeclId),
}

define_id!(struct TypeDefId, "type");
define_id!(struct ConstDeclId, "constdecl");

/// A `const` item, which like a type is resolved when first named, so it may name a `const`
/// declared after it.
struct ConstDecl<'ast> {
    module: ModuleId,
    name: &'ast ast::Ident,
    ty: &'ast ast::TypeRef,
    value: &'ast ast::Expr,
    state: ConstState,
}

#[derive(Clone, Copy)]
enum ConstState {
    Declared,
    /// Being resolved: naming it now is a cycle.
    Resolving,
    Resolved(Result<ResolvedConst, ErrorReported>),
}

#[derive(Clone, Copy)]
struct ResolvedConst {
    id: ConstDefId,
    ty: TyId,
    /// The literal its value comes to, for an alarm code: `None` for a `bool`.
    literal: Option<Literal>,
}

/// A `type` item, which is resolved when first named, so it may name types declared after it.
struct TypeDecl<'ast> {
    module: ModuleId,
    name: &'ast ast::Ident,
    def: &'ast ast::TypeDef,
    state: TypeState,
}

#[derive(Clone, Copy)]
enum TypeState {
    Declared,
    /// Being resolved: naming it now is a cycle.
    Resolving,
    Resolved(TyId),
}

/// The type names the compiler defines, which a `type` item can't take.
const BUILTIN_TYPES: [&str; 5] = ["int", "bool", "sp", "dp", "time"];

struct Resolver<'a, 'ast> {
    interner: &'a mut Interner,
    types: &'a mut Types,
    diagnostics: &'a mut Diagnostics,
    modules: IndexVec<ModuleId, Module>,
    fns: IndexVec<FnId, Function>,
    type_defs: IndexVec<TypeDefId, TypeDecl<'ast>>,
    const_decls: IndexVec<ConstDeclId, ConstDecl<'ast>>,
    /// The resolved `const`s, each after those it names.
    consts: IndexVec<ConstDefId, ConstDef>,
    /// Every module's definitions, by name.
    defs: HashMap<(ModuleId, Symbol), Def>,
    /// The modules a path can name: all but the entry file's.
    named: HashMap<Symbol, ModuleId>,
    /// An error reported so far, if there is one: what stands behind a type that failed to resolve.
    reported: Option<ErrorReported>,
}

/// The locals in scope while resolving a body: later entries shadow earlier ones.
#[derive(Clone)]
struct Scope {
    module: ModuleId,
    f: FnId,
    names: Vec<(Symbol, LocalId)>,
}

impl<'ast> Resolver<'_, 'ast> {
    fn add_module(&mut self, name: ModuleName, file: ParsedFile) -> ModuleId {
        let id = self.modules.push(Module { name, file: file.file });
        if let ModuleName::Named(symbol) = name {
            let earlier = self.named.insert(symbol, id);
            debug_assert!(earlier.is_none(), "the standard library names each module once");
        }
        id
    }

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

    fn declare(&mut self, module: ModuleId, item: &ast::Item) -> FnId {
        let (kind, name, params, ret) = match &item.kind {
            ast::ItemKind::State { name, params, .. } => (FnKind::State, name, params, None),
            ast::ItemKind::Sub { name, params, ret, .. } => (FnKind::Sub, name, params, ret.as_ref()),
            ast::ItemKind::Type { .. } | ast::ItemKind::Const { .. } => unreachable!("only states and subs are functions"),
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
            // Types are resolved once every type is declared: `resolve_signature`.
            locals.push(hir::Local {
                name: symbol,
                ty: TyId::UNKNOWN,
                kind: LocalKind::Param,
                span: param.name.span,
            });
        }
        let param_count = to_u32(locals.len());
        // A state's values follow its parameters. `resolve_signature` resolves their types, and
        // `resolve_body` their initialisers.
        if let ast::ItemKind::State { values, .. } = &item.kind {
            for value in values {
                let symbol = self.interner.intern(&value.name.name);
                let earlier = locals
                    .iter()
                    .skip(param_count as usize)
                    .find(|l: &&hir::Local| l.name == symbol);
                if let Some(earlier) = earlier {
                    let earlier = earlier.span;
                    self.error(
                        Diagnostic::error(
                            Code::DuplicateValue,
                            format!("value `{}` is declared twice", value.name.name),
                            value.name.span,
                            "declared again here",
                        )
                        .with_secondary(earlier, "first declared here"),
                    );
                }
                locals.push(hir::Local {
                    name: symbol,
                    ty: TyId::UNKNOWN,
                    kind: LocalKind::Value,
                    span: value.name.span,
                });
            }
        }
        let ret = if ret.is_some() { TyId::UNKNOWN } else { TyId::UNIT };

        let symbol = self.interner.intern(&name.name);
        let id = self.fns.push(Function {
            kind,
            module,
            name: symbol,
            param_count,
            ret,
            locals,
            values: Vec::new(),
            body: hir::Block {
                stmts: Vec::new(),
                end: name.span,
            },
            span: name.span,
        });
        self.define(module, name, Def::Fn(id));
        id
    }

    /// Adds `def` to `module` under `name`, unless something there has the name already.
    fn define(&mut self, module: ModuleId, name: &ast::Ident, def: Def) {
        let symbol = self.interner.intern(&name.name);
        if let Some(&earlier) = self.defs.get(&(module, symbol)) {
            let earlier = match earlier {
                Def::Fn(f) => self.fns[f].span,
                Def::Type(t) => self.type_defs[t].name.span,
                Def::Const(c) => self.const_decls[c].name.span,
            };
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
            self.defs.insert((module, symbol), def);
        }
    }

    /// Declares a `type` item. It's resolved later, by `type_of`.
    fn declare_type(&mut self, module: ModuleId, name: &'ast ast::Ident, def: &'ast ast::TypeDef) {
        if BUILTIN_TYPES.contains(&name.name.as_str()) {
            self.error(Diagnostic::error(
                Code::BuiltinTypeName,
                format!("`{}` is a built-in type, so a `type` can't take its name", name.name),
                name.span,
                "a built-in type",
            ));
            return;
        }
        let id = self.type_defs.push(TypeDecl {
            module,
            name,
            def,
            state: TypeState::Declared,
        });
        self.define(module, name, Def::Type(id));
    }

    /// Declares a `const` item. It's resolved later, by `const_of`.
    fn declare_const(&mut self, module: ModuleId, name: &'ast ast::Ident, ty: &'ast ast::TypeRef, value: &'ast ast::Expr) {
        let id = self.const_decls.push(ConstDecl {
            module,
            name,
            ty,
            value,
            state: ConstState::Declared,
        });
        self.define(module, name, Def::Const(id));
    }

    /// The `const` `id`, resolving it the first time. `at` is where it's named, if it is: a cycle
    /// is reported there.
    fn const_of(&mut self, id: ConstDeclId, at: Option<Span>) -> Result<ResolvedConst, ErrorReported> {
        let decl = &self.const_decls[id];
        match decl.state {
            ConstState::Resolved(resolved) => resolved,
            ConstState::Resolving => {
                let (name, defined) = (decl.name.name.clone(), decl.name.span);
                let at = at.expect("only a named `const` can be met again");
                Err(self.error(
                    Diagnostic::error(
                        Code::RecursiveConst,
                        format!("`{name}` is defined in terms of itself"),
                        at,
                        format!("`{name}` again"),
                    )
                    .with_secondary(defined, format!("`{name}` is defined here")),
                ))
            }
            ConstState::Declared => {
                let (module, name, ty, value) = (decl.module, decl.name, decl.ty, decl.value);
                self.const_decls[id].state = ConstState::Resolving;
                let ty = self.resolve_type(module, ty);
                let resolved = self.const_value(module, value).map(|(value, literal)| ResolvedConst {
                    id: self.consts.push(ConstDef {
                        name: self.interner.intern(&name.name),
                        ty,
                        value,
                        span: name.span,
                    }),
                    ty,
                    literal,
                });
                self.const_decls[id].state = ConstState::Resolved(resolved);
                resolved
            }
        }
    }

    /// A `const`'s value, and the literal it comes to: a literal, `true` or `false`, another
    /// `const`, or minus a `const` (a minus on a literal is part of the literal).
    fn const_value(&mut self, module: ModuleId, e: &ast::Expr) -> Result<(Expr, Option<Literal>), ErrorReported> {
        let expr = |kind| Expr {
            kind,
            ty: TyId::UNKNOWN,
            span: e.span,
        };
        if let Some(literal) = self.literal_of(e)? {
            return Ok((expr(ExprKind::Literal(literal)), Some(literal)));
        }
        let (negative, operand) = match &e.kind {
            ast::ExprKind::Bool(b) => return Ok((expr(ExprKind::Bool(*b)), None)),
            ast::ExprKind::Unary {
                op: ast::UnOp::Neg,
                operand,
            } => (true, &**operand),
            _ => (false, e),
        };
        let ast::ExprKind::Name(ast::Path { module: None, name, .. }) = &operand.kind else {
            return Err(self.error(
                Diagnostic::error(
                    Code::BadConstValue,
                    "a `const`'s value must be a literal, another `const`, or minus either",
                    e.span,
                    "not a literal or a `const`",
                )
                .with_help("arithmetic on constants isn't supported yet: write the value out"),
            ));
        };
        let named = match self.module_const(module, name) {
            Some(named) => named?,
            None => {
                return Err(self.error(Diagnostic::error(
                    Code::UnknownName,
                    format!("unknown name `{}`", name.name),
                    name.span,
                    "not a `const`",
                )));
            }
        };
        let value = expr(ExprKind::Const(named.id));
        if !negative {
            return Ok((value, named.literal));
        }
        let value = expr(ExprKind::Unary {
            op: UnOp::Neg,
            operand: Box::new(Expr {
                span: name.span,
                ..value
            }),
        });
        let literal = named.literal.map(|l| Literal {
            negative: !l.negative,
            ..l
        });
        Ok((value, literal))
    }

    /// The `const` `name` names in `module`, or `None` if it names something else or nothing.
    fn module_const(&mut self, module: ModuleId, name: &ast::Ident) -> Option<Result<ResolvedConst, ErrorReported>> {
        let symbol = self.interner.intern(&name.name);
        let &Def::Const(id) = self.defs.get(&(module, symbol))? else {
            return None;
        };
        Some(self.const_of(id, Some(name.span)))
    }

    /// The `const` `path` names where `scope` is, or `None` if it's a local or names no `const`.
    fn scope_const(&mut self, scope: &Scope, path: &ast::Path) -> Option<Result<ResolvedConst, ErrorReported>> {
        if path.module.is_some() {
            return None;
        }
        let symbol = self.interner.intern(&path.name.name);
        if scope.names.iter().any(|&(n, _)| n == symbol) {
            return None;
        }
        self.module_const(scope.module, &path.name)
    }

    /// The type a `type` item defines, resolving it the first time. `at` is where it's named,
    /// if it is: a cycle is reported there.
    fn type_of(&mut self, id: TypeDefId, at: Option<Span>) -> TyId {
        let decl = &self.type_defs[id];
        match decl.state {
            TypeState::Resolved(ty) => ty,
            TypeState::Resolving => {
                let (name, defined) = (decl.name.name.clone(), decl.name.span);
                let at = at.expect("only a named type can be met again");
                self.error(
                    Diagnostic::error(
                        Code::RecursiveType,
                        format!("type `{name}` is defined in terms of itself"),
                        at,
                        format!("`{name}` again"),
                    )
                    .with_secondary(defined, format!("`{name}` is defined here")),
                );
                TyId::ERROR
            }
            TypeState::Declared => {
                let (module, def, name) = (decl.module, decl.def, decl.name);
                self.type_defs[id].state = TypeState::Resolving;
                let ty = match def {
                    ast::TypeDef::Alias(ty) => self.resolve_type(module, ty),
                    ast::TypeDef::Enum(variants) => self.new_enum(name, variants),
                    ast::TypeDef::Record(fields) => self.new_record(module, name, fields),
                };
                self.type_defs[id].state = TypeState::Resolved(ty);
                ty
            }
        }
    }

    /// An `enum` item's type. A variant named twice is reported and dropped.
    fn new_enum(&mut self, name: &ast::Ident, variants: &[ast::Ident]) -> TyId {
        let mut first: HashMap<Symbol, Span> = HashMap::new();
        let mut symbols = IndexVec::new();
        for v in variants {
            let symbol = self.interner.intern(&v.name);
            if let Some(&at) = first.get(&symbol) {
                self.error(
                    Diagnostic::error(
                        Code::DuplicateVariant,
                        format!("`{}` has two variants named `{}`", name.name, v.name),
                        v.span,
                        "named again here",
                    )
                    .with_secondary(at, "first named here"),
                );
                continue;
            }
            first.insert(symbol, v.span);
            symbols.push(symbol);
        }
        self.types.new_enum(EnumDef {
            name: self.interner.intern(&name.name),
            text: name.name.as_str().into(),
            variants: symbols,
        })
    }

    /// A record type item's type. A field named twice is reported and dropped. A field whose type
    /// names the record, directly or not, is a cycle (E0121): records don't contain themselves.
    fn new_record(&mut self, module: ModuleId, name: &ast::Ident, fields: &[ast::FieldDef]) -> TyId {
        let mut first: HashMap<Symbol, Span> = HashMap::new();
        let mut resolved = Vec::with_capacity(fields.len());
        for field in fields {
            let symbol = self.interner.intern(&field.name.name);
            let ty = self.resolve_type(module, &field.ty);
            if let Some(&at) = first.get(&symbol) {
                self.error(
                    Diagnostic::error(
                        Code::DuplicateField,
                        format!("`{}` has two fields named `{}`", name.name, field.name.name),
                        field.name.span,
                        "named again here",
                    )
                    .with_secondary(at, "first named here"),
                );
                continue;
            }
            first.insert(symbol, field.name.span);
            resolved.push((symbol, ty));
        }
        let symbol = self.interner.intern(&name.name);
        self.types.new_record(symbol, name.name.as_str().into(), resolved)
    }

    /// Resolves the types of a function's parameters and its return type.
    fn resolve_signature(&mut self, id: FnId, item: &ast::Item) {
        let (params, ret) = match &item.kind {
            ast::ItemKind::State { params, .. } => (params, None),
            ast::ItemKind::Sub { params, ret, .. } => (params, ret.as_ref()),
            ast::ItemKind::Type { .. } | ast::ItemKind::Const { .. } => unreachable!("only states and subs are functions"),
        };
        let module = self.fns[id].module;
        for (param, p) in params.iter().zip(self.fns[id].params()) {
            let ty = self.resolve_type(module, &param.ty);
            self.fns[id].locals[p].ty = ty;
        }
        if let Some(ret) = ret {
            self.fns[id].ret = self.resolve_type(module, ret);
        }
        if let ast::ItemKind::State { values, .. } = &item.kind {
            let first = self.fns[id].param_count as usize;
            for (i, value) in values.iter().enumerate() {
                let ty = match &value.def {
                    Some((ty, _)) => self.resolve_type(module, ty),
                    None => match self.kept_param(id, &value.name) {
                        Some(param) => self.fns[id].locals[param].ty,
                        None => TyId::ERROR,
                    },
                };
                self.fns[id].locals[LocalId::new(first + i)].ty = ty;
            }
        }
    }

    /// The parameter the shorthand value `[name]` keeps. Without one, reports the error.
    fn kept_param(&mut self, f: FnId, name: &ast::Ident) -> Option<LocalId> {
        let symbol = self.interner.intern(&name.name);
        let func = &self.fns[f];
        if let Some(param) = func.params().find(|&p| func.locals[p].name == symbol) {
            return Some(param);
        }
        let state = self.fn_name(f);
        self.error(
            Diagnostic::error(
                Code::ValueWithoutParameter,
                format!(
                    "`{}` has no type or initialiser, and `{state}` has no parameter `{}` to keep",
                    name.name, name.name
                ),
                name.span,
                "no parameter of this name",
            )
            .with_help(format!("give it a type and an initialiser: `{}: T = …`", name.name)),
        );
        None
    }

    /// A type the programmer wrote in `module`: `int`, `bool`, `sp<Bk>`, `dp<Bk>` or a `type`
    /// declared there. A wrong one is reported and becomes `Error`, so the code that uses it is
    /// still checked without more errors about it.
    fn resolve_type(&mut self, module: ModuleId, ty: &ast::TypeRef) -> TyId {
        let base = self.unranged_type(module, ty);
        match &ty.range {
            Some(range) => self.ranged(base, range),
            None => base,
        }
    }

    /// The type `ty` names, without the range written after it.
    fn unranged_type(&mut self, module: ModuleId, ty: &ast::TypeRef) -> TyId {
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
            "time" => {
                if let Some(arg) = ty.args.first() {
                    self.error(
                        Diagnostic::error(
                            Code::BadTypeArgument,
                            "`time` takes no scale or unit".to_string(),
                            arg.span(),
                            "remove this",
                        )
                        .with_note("`time` is `dp<B28, cs>`"),
                    );
                    return TyId::ERROR;
                }
                return self.types.time();
            }
            "Option" => return self.option_type(module, ty),
            "vec" => return self.vec_type(module, ty),
            _ => return self.named_type(module, ty),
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
        let (arg, unit) = match ty.args.as_slice() {
            [arg] => (arg, None),
            [arg, unit] => (arg, Some(unit)),
            [] => {
                self.error(bad_argument(ty.name.span));
                return TyId::ERROR;
            }
            [_, _, extra, ..] => {
                self.error(
                    Diagnostic::error(
                        Code::BadTypeArgument,
                        format!("`{name}` takes a scale and a unit, and nothing more"),
                        extra.span(),
                        "remove this",
                    )
                    .with_help(format!(
                        "a unit of more than one name is written with `*` and `/`: `{name}<B9, m/s>`"
                    )),
                );
                return TyId::ERROR;
            }
        };
        let Some(k) = scale_of(arg) else {
            let is_unit = match arg {
                ast::TypeArg::Name(ident) => Unit::term(&ident.name).is_ok(),
                ast::TypeArg::Unit(_) => true,
                ast::TypeArg::Minus { .. } | ast::TypeArg::Type(_) => false,
            };
            self.error(if is_unit {
                Diagnostic::error(
                    Code::BadTypeArgument,
                    format!("`{name}` takes a scale, then a unit, as in `{name}<B9, m/s>`"),
                    arg.span(),
                    "a unit where the scale goes",
                )
                .with_note("`Bk` stores a value as value / 2^k: an `sp<B9>` holds values between -512 and 512")
            } else {
                bad_argument(arg.span())
            });
            return TyId::ERROR;
        };
        let Some(scale) = scale_in_range(k) else {
            self.error(scale_out_of_range(format!("scale {k} is out of range"), arg.span()));
            return TyId::ERROR;
        };
        let unit = match unit {
            None => Unit::NONE,
            Some(second) if scale_of(second).is_some() => {
                self.error(Diagnostic::error(
                    Code::BadTypeArgument,
                    format!("`{name}` takes one scale, and then a unit if it has one, as in `{name}<B9, m/s>`"),
                    second.span(),
                    "a second scale",
                ));
                return TyId::ERROR;
            }
            Some(ast::TypeArg::Name(ident)) => {
                let one = ast::UnitRef {
                    terms: vec![ast::UnitTerm {
                        op: ast::UnitOp::Mul,
                        name: ident.clone(),
                    }],
                    span: ident.span,
                };
                match unit_of(&one, self.diagnostics) {
                    Ok(unit) => unit,
                    Err(_) => return TyId::ERROR,
                }
            }
            Some(ast::TypeArg::Unit(unit)) => match unit_of(unit, self.diagnostics) {
                Ok(unit) => unit,
                Err(_) => return TyId::ERROR,
            },
            Some(arg @ (ast::TypeArg::Minus { .. } | ast::TypeArg::Type(_))) => {
                self.error(
                    Diagnostic::error(
                        Code::BadTypeArgument,
                        format!("`{name}`'s second argument is a unit, such as `m/s`"),
                        arg.span(),
                        "not a unit",
                    )
                    .with_note(format!("`{name}` takes one scale, first")),
                );
                return TyId::ERROR;
            }
        };
        self.types.number(Num::new(arith::Ty { precision, scale }, unit))
    }

    /// `ty in lo..hi` (semantics 2.5): `ty`, holding only `lo` to `hi`. The bounds are constants
    /// of `ty`, in its unit, within any range `ty` already has.
    fn ranged(&mut self, ty: TyId, range: &ast::TypeRange) -> TyId {
        if ty == TyId::ERROR {
            return TyId::ERROR;
        }
        let Some(num) = self.types.get(ty).number() else {
            let name = self.types.display(ty);
            self.error(
                Diagnostic::error(
                    Code::BadTypeArgument,
                    format!("`{name}` has no range"),
                    range.span,
                    "remove this",
                )
                .with_note("only a number type declares a range, such as `int in 0..7`"),
            );
            return TyId::ERROR;
        };
        let (lo, hi) = (self.bound(num, &range.lo), self.bound(num, &range.hi));
        let (Ok(lo), Ok(hi)) = (lo, hi) else {
            return TyId::ERROR;
        };
        if Fixed::compare(lo, hi).is_gt() {
            self.error(
                Diagnostic::error(
                    Code::EmptyRange,
                    format!("the range {}..{} is empty", exact(lo), exact(hi)),
                    range.span,
                    "no value is in it",
                )
                .with_note("a range includes both ends, and goes up: `0..7` is 0 to 7"),
            );
            return TyId::ERROR;
        }
        self.types.number(num.in_range(lo, hi))
    }

    /// One end of a type's range: a literal, as a value of `num`.
    fn bound(&mut self, num: Num, e: &ast::Expr) -> Result<Fixed, ErrorReported> {
        let Some(literal) = self.literal_of(e)? else {
            return Err(self.error(
                Diagnostic::error(
                    Code::NotConstant,
                    "a type's range must be a constant",
                    e.span,
                    "not a constant",
                )
                .with_note("a range is part of the type, known when the program is compiled"),
            ));
        };
        let converts = literal.unit.is_none() == num.unit.is_none() && literal.unit.factor_to(num.unit).is_some();
        if !converts {
            let has = if literal.unit.is_none() {
                "has no unit".to_string()
            } else {
                format!("is in `{}`", literal.unit)
            };
            let is_in = if num.unit.is_none() {
                "has no unit".to_string()
            } else {
                format!("is in `{}`", num.unit)
            };
            return Err(self.error(Diagnostic::error(
                Code::UnitMismatch,
                format!("`{literal}` {has}, but `{num}` {is_in}"),
                e.span,
                "a range's ends are in its type's unit",
            )));
        }
        literal::typed(literal, num, e.span, self.diagnostics)
    }

    /// `Option<T>`: `T` is any type.
    fn option_type(&mut self, module: ModuleId, ty: &ast::TypeRef) -> TyId {
        let Some(payload) = self.type_argument(module, ty, "`Option<Rate>` or `Option<sp<B9, m/s>>`") else {
            return TyId::ERROR;
        };
        self.types.intern(Ty::Option(payload))
    }

    /// `vec<T>`: `T` is a number, `int`, `sp` or `dp`.
    fn vec_type(&mut self, module: ModuleId, ty: &ast::TypeRef) -> TyId {
        let Some(component) = self.type_argument(module, ty, "`vec<sp<B9, m/s>>`") else {
            return TyId::ERROR;
        };
        if !matches!(self.types.get(component), Ty::Num(_)) {
            let shown = self.types.display(component).to_string();
            self.error(Diagnostic::error(
                Code::BadTypeArgument,
                format!("a `vec` holds numbers, not `{shown}`"),
                ty.args[0].span(),
                "not `int`, `sp` or `dp`",
            ));
            return TyId::ERROR;
        }
        self.types.intern(Ty::Vec(component))
    }

    /// The one type that `Option` or `vec` takes, resolved, or `None` once its error is reported.
    fn type_argument(&mut self, module: ModuleId, ty: &ast::TypeRef, example: &str) -> Option<TyId> {
        let arg = match ty.args.as_slice() {
            [ast::TypeArg::Name(name)] => ast::TypeRef {
                name: name.clone(),
                args: Vec::new(),
                range: None,
                span: name.span,
            },
            [ast::TypeArg::Type(arg)] => (**arg).clone(),
            args => {
                let span = args.first().map_or(ty.name.span, ast::TypeArg::span);
                self.error(Diagnostic::error(
                    Code::BadTypeArgument,
                    format!("`{}` takes one type, as in {example}", ty.name.name),
                    span,
                    "expected one type",
                ));
                return None;
            }
        };
        let arg = self.resolve_type(module, &arg);
        (arg != TyId::ERROR).then_some(arg)
    }

    /// A type named by a `type` item in `module`.
    fn named_type(&mut self, module: ModuleId, ty: &ast::TypeRef) -> TyId {
        let name = &ty.name.name;
        let symbol = self.interner.intern(name);
        let label = match self.defs.get(&(module, symbol)) {
            Some(&Def::Type(id)) => {
                if let Some(arg) = ty.args.first() {
                    self.error(Diagnostic::error(
                        Code::BadTypeArgument,
                        format!("`{name}` takes no type arguments"),
                        arg.span(),
                        "remove this",
                    ));
                    return TyId::ERROR;
                }
                return self.type_of(id, Some(ty.name.span));
            }
            Some(Def::Fn(f)) if self.fns[*f].kind == FnKind::State => "a state, not a type",
            Some(Def::Fn(_)) => "a sub, not a type",
            Some(Def::Const(_)) => "a `const`, not a type",
            None => "not a type",
        };
        self.error(
            Diagnostic::error(Code::UnknownType, format!("unknown type `{name}`"), ty.name.span, label)
                .with_help("a type is `int`, `bool`, `sp<Bk>`, `dp<Bk>` or one a `type` item declares"),
        );
        TyId::ERROR
    }

    fn resolve_body(&mut self, id: FnId, item: &ast::Item) {
        let body = match &item.kind {
            ast::ItemKind::State { body, .. } | ast::ItemKind::Sub { body, .. } => body,
            ast::ItemKind::Type { .. } | ast::ItemKind::Const { .. } => unreachable!("only a function has a body"),
        };
        let f = &self.fns[id];
        let mut scope = Scope {
            module: f.module,
            f: id,
            names: f.params().map(|p| (f.locals[p].name, p)).collect(),
        };
        // A state's initialisers read its parameters, and its body its values (rule 1).
        if let ast::ItemKind::State { values, .. } = &item.kind {
            let first = f.param_count as usize;
            let mut resolved = Vec::with_capacity(values.len());
            for (i, value) in values.iter().enumerate() {
                let local = LocalId::new(first + i);
                let init = match &value.def {
                    Some((_, init)) => self.resolve_expr(&scope, init),
                    None => {
                        let symbol = self.interner.intern(&value.name.name);
                        let kind = match scope.names.iter().find(|&&(n, _)| n == symbol) {
                            Some(&(_, param)) => ExprKind::Local(param),
                            None => ExprKind::Error(self.reported()),
                        };
                        Expr {
                            kind,
                            ty: TyId::UNKNOWN,
                            span: value.name.span,
                        }
                    }
                };
                resolved.push(hir::Value { local, init });
            }
            let f = &self.fns[id];
            scope.names = resolved.iter().map(|v| (f.locals[v.local].name, v.local)).collect();
            self.fns[id].values = resolved;
        }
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
                // reads the outer `x`. Without a type, typeck gives the local its initialiser's.
                let ty = ty.as_ref().map_or(TyId::UNKNOWN, |ty| self.resolve_type(scope.module, ty));
                let init = self.resolve_expr(scope, init);
                let kind = match binding {
                    ast::Binding::Let => LocalKind::Let,
                    ast::Binding::Var => LocalKind::Var,
                };
                let local = self.new_local(scope, name, ty, kind);
                StmtKind::Let { local, init }
            }
            ast::StmtKind::Assign { target, value } => {
                // The variable the target is, or is a field of.
                let mut root = target;
                while let ast::ExprKind::Field { base, .. } | ast::ExprKind::Index { base, .. } = &root.kind {
                    root = base;
                }
                let local = match &root.kind {
                    ast::ExprKind::Name(ast::Path { module: None, name, .. }) => {
                        self.lookup_local(scope, name).map(|local| (local, name))
                    }
                    _ => Err(self.error(
                        Diagnostic::error(
                            Code::BadAssignTarget,
                            "only a variable, or a field or component of one, can be assigned",
                            target.span,
                            "not a variable",
                        )
                        .with_help("declare a `var` to hold the value, and assign that"),
                    )),
                };
                let value = self.resolve_expr(scope, value);
                let (local, name) = local.ok()?;
                self.assignable(scope, local, name, "assigned here")?;
                let target = self.resolve_expr(scope, target);
                StmtKind::Assign { target, value }
            }
            ast::StmtKind::Expr(ast::Expr {
                kind: ast::ExprKind::Match { scrutinee, arms },
                span,
            }) => {
                let scrutinee = self.resolve_expr(scope, scrutinee);
                let arms: Vec<_> = arms
                    .iter()
                    .map(|arm| {
                        // What the pattern binds is in scope in its arm only.
                        let outer = scope.names.len();
                        let pattern = self.resolve_pattern(scope, &arm.pattern);
                        let body = match &arm.body {
                            ast::ArmBody::Block(b) => self.resolve_block(scope, b),
                            ast::ArmBody::Expr(e) => {
                                let e = self.resolve_expr(scope, e);
                                let span = e.span;
                                hir::Block {
                                    stmts: vec![Stmt {
                                        kind: StmtKind::Expr(e),
                                        span,
                                    }],
                                    end: Span::new(span.file, span.hi, span.hi),
                                }
                            }
                        };
                        scope.names.truncate(outer);
                        Some(hir::Arm {
                            pattern: pattern.ok()?,
                            body,
                            span: arm.span,
                        })
                    })
                    .collect();
                match arms.into_iter().collect::<Option<Vec<_>>>() {
                    Some(arms) => StmtKind::Match { scrutinee, arms },
                    None => StmtKind::Expr(Expr {
                        kind: ExprKind::Error(self.reported()),
                        ty: TyId::UNKNOWN,
                        span: *span,
                    }),
                }
            }
            ast::StmtKind::Expr(e) => StmtKind::Expr(self.resolve_expr(scope, e)),
            ast::StmtKind::If { cond, then, else_ } => {
                let cond = self.resolve_expr(scope, cond);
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
                // `i` is `int in lo..hi` (semantics 2.5).
                let int = |units: i16| Fixed::from_units(arith::Ty::INT, i32::from(units)).expect("an `int` is a word");
                let counter = Num::plain(arith::Ty::INT).in_range(int(lo_value), int(hi_value));
                self.fns[scope.f].locals[local].ty = self.types.number(counter);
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
                let cond = self.resolve_expr(scope, cond);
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
                // Whether the value matches the return type is typeck's question.
                let value = value.as_ref().map(|v| self.resolve_expr(scope, v));
                if self.fns[scope.f].kind == FnKind::State {
                    let name = self.fn_name(scope.f);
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
            ast::StmtKind::Goto { state, args } => self.resolve_goto(scope, state, args, stmt.span)?,
            ast::StmtKind::Yield { wait } => self.resolve_yield(scope, wait.as_ref(), stmt.span)?,
            ast::StmtKind::Asm(asm) => self.resolve_asm(scope, asm)?,
            ast::StmtKind::Error => return None,
        })
    }

    /// A constant `int`: a literal, or a negated one. `what` says what needs it, for the error.
    fn constant(&mut self, e: &ast::Expr, what: &str) -> Result<i16, ErrorReported> {
        let Some(literal) = self.literal_of(e)? else {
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
        if !literal.unit.is_none() {
            return Err(self.error(
                Diagnostic::error(
                    Code::UnitMismatch,
                    format!("{what} must be a plain number, but `{literal}` is in `{}`", literal.unit),
                    e.span,
                    "a number with a unit",
                )
                .with_help(format!(
                    "write it without the unit: `{}`",
                    Literal {
                        unit: Unit::NONE,
                        ..literal
                    }
                )),
            ));
        }
        let value = literal::typed(literal, Num::plain(arith::Ty::INT), e.span, self.diagnostics)?;
        Ok(i16::try_from(value.units()).expect("an `int` is a word"))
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
        let effect = self.asm_effect(asm)?;
        Some(StmtKind::Asm { op, operand, effect })
    }

    /// The effect an `@asm` declares: `once` unless it says `effect: repeatable` (semantics 13).
    /// `effect` is the only declaration yet.
    fn asm_effect(&mut self, asm: &ast::Asm) -> Option<Effect> {
        let mut effect: Option<(Effect, Span)> = None;
        let mut ok = true;
        for decl in &asm.decls {
            if decl.name.name != "effect" {
                self.error(
                    Diagnostic::error(
                        Code::AsmDeclaration,
                        format!("@asm declares nothing called `{}`", decl.name.name),
                        decl.name.span,
                        "not a declaration @asm knows",
                    )
                    .with_help("the only declaration is `effect: repeatable` or `effect: once`"),
                );
                ok = false;
                continue;
            }
            let Some(e) = Effect::from_keyword(&decl.value.name) else {
                self.error(
                    Diagnostic::error(
                        Code::AsmDeclaration,
                        format!("`{}` isn't an effect", decl.value.name),
                        decl.value.span,
                        "not an effect",
                    )
                    .with_help("an effect is `repeatable` or `once`"),
                );
                ok = false;
                continue;
            };
            if let Some((_, first)) = effect {
                self.error(
                    Diagnostic::error(
                        Code::AsmDeclaration,
                        "the effect is declared twice",
                        decl.name.span,
                        "declared again here",
                    )
                    .with_secondary(first, "first declared here"),
                );
                ok = false;
                continue;
            }
            effect = Some((e, decl.name.span));
        }
        ok.then(|| effect.map_or(Effect::Once, |(e, _)| e))
    }

    /// Reports an error unless `local` is a `var`, which is all that can be written.
    fn assignable(&mut self, scope: &Scope, local: LocalId, name: &ast::Ident, label: &str) -> Option<()> {
        let l = &self.fns[scope.f].locals[local];
        let (kind, declared) = (l.kind, l.span);
        let what = match kind {
            LocalKind::Var | LocalKind::Value => return Some(()),
            LocalKind::Let => "a `let`",
            LocalKind::Param => "a parameter",
            LocalKind::For => "a `for` counter",
            LocalKind::Bound => "bound by a pattern",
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

    fn is_local(&mut self, scope: &Scope, name: &ast::Ident) -> bool {
        let symbol = self.interner.intern(&name.name);
        scope.names.iter().any(|&(n, _)| n == symbol)
    }

    fn lookup_local(&mut self, scope: &Scope, name: &ast::Ident) -> Result<LocalId, ErrorReported> {
        let symbol = self.interner.intern(&name.name);
        if let Some(&(_, local)) = scope.names.iter().rev().find(|(n, _)| *n == symbol) {
            return Ok(local);
        }
        let f = &self.fns[scope.f];
        if f.kind == FnKind::State
            && let Some(param) = f.params().find(|&p| f.locals[p].name == symbol)
        {
            let (state, declared) = (self.fn_name(scope.f), f.locals[param].span);
            return Err(self.error(
                Diagnostic::error(
                    Code::ParamInBody,
                    format!(
                        "`{}` is a parameter of `{state}`, which only its initialisers can read",
                        name.name
                    ),
                    name.span,
                    "read in the body",
                )
                .with_secondary(declared, "the parameter")
                .with_note("the body reads the state's values, which keep what it needs across a restart")
                .with_help(format!("keep it as a value: `[{}]`", name.name)),
            ));
        }
        Err(self.error(Diagnostic::error(
            Code::UnknownName,
            format!("unknown name `{}`", name.name),
            name.span,
            "not a parameter or a `let` in scope",
        )))
    }

    fn resolve_expr(&mut self, scope: &Scope, e: &ast::Expr) -> Expr {
        let span = e.span;
        let kind = match self.literal_of(e) {
            Ok(Some(literal)) => ExprKind::Literal(literal),
            Err(reported) => ExprKind::Error(reported),
            Ok(None) => match &e.kind {
                ast::ExprKind::Number(_) => unreachable!("a literal is resolved above"),
                ast::ExprKind::Bool(b) => ExprKind::Bool(*b),
                ast::ExprKind::Name(path) => self.resolve_name(scope, path),
                ast::ExprKind::Call { callee, args } => self.resolve_call(scope, callee, args, span),
                ast::ExprKind::Field { base, field } => ExprKind::FieldName {
                    base: Box::new(self.resolve_expr(scope, base)),
                    name: self.interner.intern(&field.name),
                    span: field.span,
                },
                ast::ExprKind::Record { ty, fields } => self.resolve_record(scope, ty, fields),
                ast::ExprKind::Index { base, index } => ExprKind::Index {
                    base: Box::new(self.resolve_expr(scope, base)),
                    index: Box::new(self.resolve_expr(scope, index)),
                },
                ast::ExprKind::Vector(components) => self.resolve_vector(scope, components, span),
                ast::ExprKind::Unary { op, operand } => {
                    let op = match op {
                        ast::UnOp::Neg => UnOp::Neg,
                        ast::UnOp::Not => UnOp::Not,
                    };
                    let operand = Box::new(self.resolve_expr(scope, operand));
                    ExprKind::Unary { op, operand }
                }
                ast::ExprKind::Binary { op, lhs, rhs } => {
                    let (lhs, rhs) = (
                        Box::new(self.resolve_expr(scope, lhs)),
                        Box::new(self.resolve_expr(scope, rhs)),
                    );
                    match op {
                        ast::BinOp::Add => ExprKind::Binary {
                            op: ArithOp::Add,
                            mode: ArithMode::Checked,
                            lhs,
                            rhs,
                        },
                        ast::BinOp::Sub => ExprKind::Binary {
                            op: ArithOp::Sub,
                            mode: ArithMode::Checked,
                            lhs,
                            rhs,
                        },
                        ast::BinOp::Mul => ExprKind::Mul { lhs, rhs },
                        ast::BinOp::Div => ExprKind::Div {
                            lhs,
                            rhs,
                            guard: Guard::Checked,
                        },
                        ast::BinOp::And => ExprKind::Logic {
                            op: LogicOp::And,
                            lhs,
                            rhs,
                        },
                        ast::BinOp::Or => ExprKind::Logic {
                            op: LogicOp::Or,
                            lhs,
                            rhs,
                        },
                        ast::BinOp::Lt => ExprKind::Compare { op: CmpOp::Lt, lhs, rhs },
                        ast::BinOp::Le => ExprKind::Compare { op: CmpOp::Le, lhs, rhs },
                        ast::BinOp::Gt => ExprKind::Compare { op: CmpOp::Gt, lhs, rhs },
                        ast::BinOp::Ge => ExprKind::Compare { op: CmpOp::Ge, lhs, rhs },
                        ast::BinOp::Eq => ExprKind::Compare { op: CmpOp::Eq, lhs, rhs },
                        ast::BinOp::Ne => ExprKind::Compare { op: CmpOp::Ne, lhs, rhs },
                    }
                }
                ast::ExprKind::Match { scrutinee, arms } => {
                    let scrutinee = self.resolve_expr(scope, scrutinee);
                    let arms: Vec<_> = arms
                        .iter()
                        .map(|arm| {
                            // What the pattern binds is in scope in its arm only.
                            let mut scope = scope.clone();
                            let pattern = self.resolve_pattern(&mut scope, &arm.pattern);
                            let body = match &arm.body {
                                ast::ArmBody::Expr(e) => Ok(self.resolve_expr(&scope, e)),
                                ast::ArmBody::Block(b) => Err(self.error(
                                    Diagnostic::error(
                                        Code::Unsupported,
                                        "a block can't give a value yet",
                                        b.span,
                                        "a block as a value",
                                    )
                                    .with_help("write the arm as one expression, or use the `match` as a statement"),
                                )),
                            };
                            Some(hir::Arm {
                                pattern: pattern.ok()?,
                                body: body.ok()?,
                                span: arm.span,
                            })
                        })
                        .collect();
                    match arms.into_iter().collect::<Option<Vec<_>>>() {
                        Some(arms) => ExprKind::Match {
                            scrutinee: Box::new(scrutinee),
                            arms,
                        },
                        None => ExprKind::Error(self.reported()),
                    }
                }
                ast::ExprKind::Cast { expr, ty } => {
                    let to = self.resolve_type(scope.module, ty);
                    let operand = self.resolve_expr(scope, expr);
                    if to == TyId::ERROR {
                        ExprKind::Error(self.reported())
                    } else {
                        ExprKind::As {
                            operand: Box::new(operand),
                            to,
                            guard: Guard::Checked,
                        }
                    }
                }
            },
        };
        Expr {
            kind,
            ty: TyId::UNKNOWN,
            span,
        }
    }

    /// A name used as a value: a local in scope, or `Enum::Variant`.
    fn resolve_name(&mut self, scope: &Scope, path: &ast::Path) -> ExprKind {
        if let Some(variant) = self.variant(scope.module, path) {
            return match variant {
                Ok((of, variant)) => ExprKind::Variant { of, variant },
                Err(reported) => ExprKind::Error(reported),
            };
        }
        if let Some(named) = self.scope_const(scope, path) {
            return match named {
                Ok(named) => ExprKind::Const(named.id),
                Err(reported) => ExprKind::Error(reported),
            };
        }
        // `None` is a name like any other, so a local can shadow it.
        if path.module.is_none() && path.name.name == "None" && !self.is_local(scope, &path.name) {
            return ExprKind::None;
        }
        if let Some(module) = &path.module {
            return ExprKind::Error(self.error(Diagnostic::error(
                Code::Unsupported,
                "names from other modules aren't supported yet",
                module.span.to(path.name.span),
                "only calls can name a module",
            )));
        }
        match self.lookup_local(scope, &path.name) {
            Ok(l) => ExprKind::Local(l),
            Err(reported) => ExprKind::Error(reported),
        }
    }

    /// `path` as `Enum::Variant`, or `None` if its first part doesn't name a type, so it may name
    /// a module.
    fn variant(&mut self, module: ModuleId, path: &ast::Path) -> Option<Result<(EnumId, VariantIdx), ErrorReported>> {
        let ty_name = path.module.as_ref()?;
        let &Def::Type(id) = self.defs.get(&(module, self.interner.intern(&ty_name.name)))? else {
            return None;
        };
        let ty = self.type_of(id, Some(ty_name.span));
        let of = match self.types.get(ty) {
            Ty::Enum(of) => of,
            Ty::Error => return Some(Err(self.reported())),
            _ => {
                return Some(Err(self.error(Diagnostic::error(
                    Code::UnknownVariant,
                    format!("`{}` isn't an enum, so it has no variants", ty_name.name),
                    path.span,
                    format!("`{}` is `{}`", ty_name.name, self.types.display(ty)),
                ))));
            }
        };
        let symbol = self.interner.intern(&path.name.name);
        let def = self.types.enum_def(of);
        if let Some((variant, _)) = def.variants.iter_enumerated().find(|&(_, &v)| v == symbol) {
            return Some(Ok((of, variant)));
        }
        let known: Vec<String> = def.variants.iter().map(|&v| format!("`{}`", self.interner.get(v))).collect();
        let d = Diagnostic::error(
            Code::UnknownVariant,
            format!("`{}` has no variant `{}`", ty_name.name, path.name.name),
            path.name.span,
            "not a variant",
        )
        .with_help(format!("its variants are {}", known.join(", ")));
        Some(Err(self.error(d)))
    }

    /// A pattern: `_`, `true`, `false`, `Enum::Variant`, `None`, or `Some` of a name or `_`. A
    /// name `Some` binds is added to `scope`, as a local of unknown type that typeck gives the
    /// payload's.
    fn resolve_pattern(&mut self, scope: &mut Scope, p: &ast::Pattern) -> Result<hir::Pattern, ErrorReported> {
        let module = scope.module;
        let kind = match &p.kind {
            ast::PatternKind::Wild => hir::PatternKind::Wild,
            ast::PatternKind::Bool(b) => hir::PatternKind::Bool(*b),
            ast::PatternKind::Path(ast::Path { module: None, name, .. }) if name.name == "None" => hir::PatternKind::None,
            ast::PatternKind::Apply { path, inner } => {
                if path.module.is_some() || path.name.name != "Some" {
                    return Err(self.error(Diagnostic::error(
                        Code::BadPattern,
                        "only `Some` takes a pattern in parentheses",
                        path.span,
                        "not `Some`",
                    )));
                }
                match &inner.kind {
                    ast::PatternKind::Wild => hir::PatternKind::Some(None),
                    ast::PatternKind::Path(ast::Path { module: None, name, .. }) if name.name != "None" => {
                        hir::PatternKind::Some(Some(self.new_local(scope, name, TyId::UNKNOWN, LocalKind::Bound)))
                    }
                    _ => {
                        return Err(self.error(
                            Diagnostic::error(
                                Code::Unsupported,
                                "a pattern inside `Some` can only be a name or `_` for now",
                                inner.span,
                                "a pattern inside a pattern",
                            )
                            .with_help("bind the value with `Some(v)`, then `match` on `v`"),
                        ));
                    }
                }
            }
            ast::PatternKind::Path(path) => match self.variant(module, path) {
                Some(variant) => {
                    let (of, variant) = variant?;
                    hir::PatternKind::Variant(of, variant)
                }
                None if path.module.is_none() => {
                    return Err(self.error(
                        Diagnostic::error(Code::Unsupported, "a pattern can't bind a name yet", p.span, "a name")
                            .with_help("name a variant with its enum, as in `Phase::Braking`, or match anything with `_`"),
                    ));
                }
                None => {
                    let name = &path.module.as_ref().expect("a path with a module").name;
                    return Err(self.error(Diagnostic::error(
                        Code::UnknownType,
                        format!("unknown type `{name}`"),
                        path.span,
                        "not an enum",
                    )));
                }
            },
        };
        Ok(hir::Pattern { kind, span: p.span })
    }

    fn resolve_call(&mut self, scope: &Scope, path: &ast::Path, args: &[ast::Arg], span: Span) -> ExprKind {
        // `$clock` is the runtime's, not a module of moonshot.
        if path.module.as_ref().is_some_and(|m| m.name == "$clock") && path.name.name == "now" {
            return self.intrinsic(scope, Intrinsic::Now, args, span);
        }
        let module = match &path.module {
            None => scope.module,
            Some(m) => {
                let symbol = self.interner.intern(&m.name);
                let Some(&module) = self.named.get(&symbol) else {
                    let mut d = Diagnostic::error(
                        Code::UnknownModule,
                        format!("unknown module `{}`", m.name),
                        m.span,
                        "no module by this name",
                    );
                    if !m.name.starts_with('$') {
                        d = d.with_note("including other files isn't supported yet");
                    }
                    return ExprKind::Error(self.error(d));
                };
                module
            }
        };

        let symbol = self.interner.intern(&path.name.name);
        let Some(&Def::Fn(callee)) = self.defs.get(&(module, symbol)) else {
            let intrinsic = match (path.module.as_ref().map(|m| m.name.as_str()), path.name.name.as_str()) {
                (None, "abs") => Some(Intrinsic::Abs),
                (None, "saturate") => Some(Intrinsic::Saturate),
                (None, "wrap") => Some(Intrinsic::Wrap),
                (None, "alarm") => Some(Intrinsic::Alarm),
                (None, "check") => Some(Intrinsic::Check),
                (None, "clamp") => Some(Intrinsic::Clamp),
                (None, "Some") => Some(Intrinsic::Some),
                (Some("$tests"), "set_raw") => Some(Intrinsic::SetRaw),
                _ => None,
            };
            if let Some(intrinsic) = intrinsic {
                return self.intrinsic(scope, intrinsic, args, span);
            }
            let reported = self.error(Diagnostic::error(
                Code::UnknownSub,
                format!("unknown sub `{}`", path.name.name),
                path.name.span,
                "nothing by this name to call",
            ));
            self.resolve_args_for_errors(scope, args);
            return ExprKind::Error(reported);
        };

        let callee_name = self.fn_name(callee);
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
                .with_help(format!("enter it with `goto {callee_name}(…);`")),
            );
            self.resolve_args_for_errors(scope, args);
            return ExprKind::Error(reported);
        }
        let names: Vec<Symbol> = {
            let f = &self.fns[callee];
            f.params().map(|p| f.locals[p].name).collect()
        };
        let (matched, reported) = self.match_args(scope, &callee_name, Some(defined), &names, args, span);
        // In the order they're written, which is the order they're evaluated in.
        let args = matched
            .into_iter()
            .map(|(param, arg)| Arg {
                param: ParamIdx::new(param),
                value: self.resolve_expr(scope, &arg.value),
            })
            .collect();
        match reported {
            Some(reported) => ExprKind::Error(reported),
            None => ExprKind::Call { callee, args },
        }
    }

    /// `goto S(args)`: from a state, to a state of the entry module, with its parameters given as
    /// in a call. `None` once an error is reported.
    fn resolve_goto(&mut self, scope: &Scope, path: &ast::Path, args: &[ast::Arg], span: Span) -> Option<StmtKind> {
        if self.fns[scope.f].kind == FnKind::Sub {
            let name = self.fn_name(scope.f);
            self.error(
                Diagnostic::error(
                    Code::GotoInSub,
                    format!("`{name}` is a sub, and only a state can `goto`"),
                    span,
                    "goto here",
                )
                .with_note("a sub runs to completion, and returns to its caller")
                .with_help("return to the state, and `goto` from there"),
            );
            self.resolve_args_for_errors(scope, args);
            return None;
        }
        let symbol = self.interner.intern(&path.name.name);
        let state = match (&path.module, self.defs.get(&(scope.module, symbol))) {
            (None, Some(&Def::Fn(f))) if self.fns[f].kind == FnKind::State => f,
            (None, Some(&Def::Fn(f))) => {
                let defined = self.fns[f].span;
                self.error(
                    Diagnostic::error(
                        Code::GotoNotAState,
                        format!("`{}` is a sub, not a state", path.name.name),
                        path.name.span,
                        "`goto` enters a state",
                    )
                    .with_secondary(defined, "the sub is defined here")
                    .with_help(format!("call it: `{}(…);`", path.name.name)),
                );
                self.resolve_args_for_errors(scope, args);
                return None;
            }
            _ => {
                let what = match &path.module {
                    Some(m) => format!("{}::{}", m.name, path.name.name),
                    None => path.name.name.clone(),
                };
                self.error(
                    Diagnostic::error(
                        Code::GotoNotAState,
                        format!("unknown state `{what}`"),
                        path.span,
                        "no state of the program by this name",
                    )
                    .with_note("`goto` enters one of the program's own states"),
                );
                self.resolve_args_for_errors(scope, args);
                return None;
            }
        };
        let name = self.fn_name(state);
        let defined = self.fns[state].span;
        let names: Vec<Symbol> = {
            let f = &self.fns[state];
            f.params().map(|p| f.locals[p].name).collect()
        };
        let (matched, reported) = self.match_args(scope, &name, Some(defined), &names, args, span);
        let args = matched
            .into_iter()
            .map(|(param, arg)| Arg {
                param: ParamIdx::new(param),
                value: self.resolve_expr(scope, &arg.value),
            })
            .collect();
        reported.is_none().then_some(StmtKind::Goto { state, args })
    }

    /// `yield;`, `yield after d;` or `yield at t;`: only in a state. `after d` is `at` now plus
    /// `d` (semantics 9). `None` once an error is reported.
    fn resolve_yield(&mut self, scope: &Scope, wait: Option<&(ast::Ident, ast::Expr)>, span: Span) -> Option<StmtKind> {
        let value = wait.map(|(_, value)| self.resolve_expr(scope, value));
        if self.fns[scope.f].kind == FnKind::Sub {
            let name = self.fn_name(scope.f);
            self.error(
                Diagnostic::error(
                    Code::YieldInSub,
                    format!("`{name}` is a sub, and only a state can `yield`"),
                    span,
                    "yield here",
                )
                .with_note("a yield is a checkpoint of its state: a restart goes on from there")
                .with_help("return to the state, and `yield` from there"),
            );
            return None;
        }
        let Some(((word, _), value)) = wait.zip(value) else {
            return Some(StmtKind::Yield(None));
        };
        match word.name.as_str() {
            "at" => Some(StmtKind::Yield(Some(value))),
            "after" => {
                let now = Expr {
                    kind: ExprKind::Now,
                    ty: TyId::UNKNOWN,
                    span: word.span,
                };
                let span = word.span.to(value.span);
                Some(StmtKind::Yield(Some(Expr {
                    kind: ExprKind::Binary {
                        op: ArithOp::Add,
                        mode: ArithMode::Checked,
                        lhs: Box::new(now),
                        rhs: Box::new(value),
                    },
                    ty: TyId::UNKNOWN,
                    span,
                })))
            }
            other => {
                self.error(
                    Diagnostic::error(
                        Code::YieldWord,
                        format!("`yield` waits `after` a time or `at` one, not `{other}`"),
                        word.span,
                        "expected `after` or `at`",
                    )
                    .with_help("`yield after 2s;` or `yield at t;`, or `yield;` to give way and go on"),
                );
                None
            }
        }
    }

    /// The arguments of a call that failed before them, resolved only for the errors in them.
    fn resolve_args_for_errors(&mut self, scope: &Scope, args: &[ast::Arg]) {
        for arg in args {
            self.resolve_expr(scope, &arg.value);
        }
    }

    /// `R { f: e, … }`: every field of the record type `R`, each once, in any order. The values
    /// are resolved whatever is wrong with the fields, for the errors in them.
    /// `[x, y, z]`: a `vec` has exactly three components.
    fn resolve_vector(&mut self, scope: &Scope, components: &[ast::Expr], span: Span) -> ExprKind {
        let resolved: Vec<Expr> = components.iter().map(|c| self.resolve_expr(scope, c)).collect();
        match <Box<[Expr; 3]>>::try_from(resolved.into_boxed_slice()) {
            Ok(components) => ExprKind::Vector(components),
            Err(_) => ExprKind::Error(self.error(Diagnostic::error(
                Code::VecLength,
                format!("a vector literal has three components, not {}", components.len()),
                span,
                "not three",
            ))),
        }
    }

    fn resolve_record(&mut self, scope: &Scope, name: &ast::Ident, inits: &[ast::FieldInit]) -> ExprKind {
        let ty = self.resolve_type(
            scope.module,
            &ast::TypeRef {
                name: name.clone(),
                args: Vec::new(),
                range: None,
                span: name.span,
            },
        );
        let of = match self.types.get(ty) {
            Ty::Record(of) => Ok(of),
            Ty::Error => Err(self.reported()),
            _ => Err(self.error(Diagnostic::error(
                Code::NotARecord,
                format!("`{}` isn't a record type", name.name),
                name.span,
                format!("`{}` is `{}`", name.name, self.types.display(ty)),
            ))),
        };
        let Ok(of) = of else {
            for init in inits {
                self.resolve_expr(scope, &init.value);
            }
            return ExprKind::Error(self.reported());
        };
        let field_count = self.types.record_def(of).fields.len();
        let mut given: IndexVec<FieldIdx, Option<Span>> = (0..field_count).map(|_| None).collect();
        let mut fields = Vec::with_capacity(inits.len());
        let mut reported = None;
        for init in inits {
            let value = self.resolve_expr(scope, &init.value);
            let symbol = self.interner.intern(&init.name.name);
            let Some(field) = self.types.record_def(of).field(symbol) else {
                reported = Some(self.error(Diagnostic::error(
                    Code::UnknownField,
                    format!("`{}` has no field `{}`", name.name, init.name.name),
                    init.name.span,
                    "no such field",
                )));
                continue;
            };
            if let Some(first) = given[field] {
                reported = Some(
                    self.error(
                        Diagnostic::error(
                            Code::FieldGivenTwice,
                            format!("field `{}` of `{}` is given more than once", init.name.name, name.name),
                            init.span,
                            "given again here",
                        )
                        .with_secondary(first, "first given here"),
                    ),
                );
                continue;
            }
            given[field] = Some(init.span);
            fields.push(FieldValue { field, value });
        }
        let def = self.types.record_def(of);
        let missing: Vec<String> = given
            .iter_enumerated()
            .filter(|(_, given)| given.is_none())
            .map(|(f, _)| format!("`{}`", self.interner.get(def.fields[f].name)))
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
                        Code::MissingField,
                        format!("this `{}` is missing field{s} {list}", name.name),
                        name.span,
                        format!("missing {list}"),
                    )
                    .with_note("a record is built with every field"),
                ),
            );
        }
        match reported {
            Some(reported) => ExprKind::Error(reported),
            None => ExprKind::Record { of, fields },
        }
    }

    /// Matches named arguments to the parameters `params` of `callee`: each argument that matches
    /// one, in the order they're written, with its parameter's index, and the last error found.
    /// An argument that matches nothing is resolved here, for the errors in it.
    /// `defined` is where the callee is defined, for the errors to point at; an intrinsic has none.
    fn match_args<'e>(
        &mut self,
        scope: &Scope,
        callee: &str,
        defined: Option<Span>,
        params: &[Symbol],
        args: &'e [ast::Arg],
        span: Span,
    ) -> (Vec<(usize, &'e ast::Arg)>, Option<ErrorReported>) {
        // An intrinsic has nowhere it's defined to point at.
        let defined_here = |d: Diagnostic| match defined {
            Some(at) => d.with_secondary(at, format!("`{callee}` is defined here")),
            None => d,
        };
        let mut given: Vec<Option<Span>> = vec![None; params.len()];
        let mut matched = Vec::new();
        let mut reported = None;
        for arg in args {
            let Some(arg_name) = &arg.name else {
                self.resolve_expr(scope, &arg.value);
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
                self.resolve_expr(scope, &arg.value);
                let d = Diagnostic::error(
                    Code::UnknownArgument,
                    format!("`{callee}` has no parameter `{}`", arg_name.name),
                    arg_name.span,
                    "no such parameter",
                );
                reported = Some(self.error(defined_here(d)));
                continue;
            };
            if let Some(first) = given[param] {
                self.resolve_expr(scope, &arg.value);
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
            let d = Diagnostic::error(
                Code::MissingArgument,
                format!("call to `{callee}` is missing parameter{s} {list}"),
                span,
                format!("missing {list}"),
            );
            reported = Some(self.error(defined_here(d)));
        }
        (matched, reported)
    }

    /// A call to something the compiler provides rather than a sub.
    fn intrinsic(&mut self, scope: &Scope, intrinsic: Intrinsic, args: &[ast::Arg], span: Span) -> ExprKind {
        match intrinsic {
            Intrinsic::Abs => match self.only_arg(scope, "abs", "x", args, span) {
                Ok(operand) => ExprKind::Unary {
                    op: UnOp::Abs,
                    operand: Box::new(operand),
                },
                Err(reported) => ExprKind::Error(reported),
            },
            Intrinsic::Saturate => match self.only_arg(scope, "saturate", "e", args, span) {
                Ok(e) => self.handle_overflow(e, ArithMode::Saturate),
                Err(reported) => ExprKind::Error(reported),
            },
            Intrinsic::Some => match self.only_arg(scope, "Some", "e", args, span) {
                Ok(e) => ExprKind::Some(Box::new(e)),
                Err(reported) => ExprKind::Error(reported),
            },
            Intrinsic::Wrap => match self.only_arg(scope, "wrap", "e", args, span) {
                Ok(e) => self.handle_overflow(e, ArithMode::Wrap),
                Err(reported) => ExprKind::Error(reported),
            },
            Intrinsic::Alarm => {
                let [arg] = args else {
                    self.resolve_args_for_errors(scope, args);
                    return ExprKind::Error(self.error(Diagnostic::error(
                        Code::MissingArgument,
                        format!("`alarm` takes one argument, but this gives it {}", args.len()),
                        span,
                        "expected `alarm(code)`",
                    )));
                };
                if let Some(param) = &arg.name {
                    self.resolve_args_for_errors(scope, args);
                    return ExprKind::Error(self.error(Diagnostic::error(
                        Code::UnknownArgument,
                        format!("`alarm` has no parameter `{}`", param.name),
                        param.span,
                        "write `alarm(code)`, with no name",
                    )));
                }
                match self.alarm_code(scope, &arg.value) {
                    Ok(code) => ExprKind::Alarm(code),
                    Err(reported) => ExprKind::Error(reported),
                }
            }
            Intrinsic::Check => {
                let params = [self.interner.intern("alarm")];
                let (cond, named) = self.first_and_named(scope, "check", "check(cond, alarm: code)", &params, args, span);
                let code = named[0].map(|a| self.alarm_code(scope, &a.value));
                match (cond, code) {
                    (Ok(cond), Some(Ok(code))) => ExprKind::Check {
                        cond: Box::new(cond),
                        code,
                    },
                    (Err(reported), _) | (_, Some(Err(reported))) => ExprKind::Error(reported),
                    (Ok(_), None) => unreachable!("a missing argument is reported"),
                }
            }
            Intrinsic::Clamp => {
                let params = [self.interner.intern("lo"), self.interner.intern("hi")];
                let (value, named) = self.first_and_named(scope, "clamp", "clamp(x, lo: a, hi: b)", &params, args, span);
                let lo = named[0].map(|a| self.resolve_expr(scope, &a.value));
                let hi = named[1].map(|a| self.resolve_expr(scope, &a.value));
                match (value, lo, hi) {
                    (Ok(value), Some(lo), Some(hi)) => ExprKind::Clamp {
                        value: Box::new(value),
                        lo: Box::new(lo),
                        hi: Box::new(hi),
                    },
                    (Err(reported), ..) => ExprKind::Error(reported),
                    (Ok(_), ..) => unreachable!("a missing argument is reported"),
                }
            }
            Intrinsic::Now => {
                if let Some(arg) = args.first() {
                    self.resolve_args_for_errors(scope, args);
                    return ExprKind::Error(self.error(Diagnostic::error(
                        Code::UnknownArgument,
                        "`$clock::now` takes no arguments".to_string(),
                        arg.value.span,
                        "remove this",
                    )));
                }
                ExprKind::Now
            }
            Intrinsic::SetRaw => {
                let params = [self.interner.intern("slot"), self.interner.intern("value")];
                let (matched, reported) = self.match_args(scope, "set_raw", None, &params, args, span);
                let arg = |i: usize| matched.iter().find(|(p, _)| *p == i).map(|&(_, a)| a);
                let (slot_arg, value_arg) = (arg(0), arg(1));
                let slot = slot_arg.map(|a| self.constant(&a.value, "a test word's slot"));
                let value = value_arg.map(|a| self.resolve_expr(scope, &a.value));
                if let Some(reported) = reported {
                    return ExprKind::Error(reported);
                }
                let (Some(slot), Some(value), Some(slot_arg)) = (slot, value, slot_arg) else {
                    unreachable!("an argument that's missing is reported")
                };
                let slot = match slot {
                    Ok(slot) => slot,
                    Err(reported) => return ExprKind::Error(reported),
                };
                // Whether the value's words fit from there is typeck's question.
                let Some(slot) = u8::try_from(slot).ok().filter(|&s| s < TEST_WORDS) else {
                    return ExprKind::Error(self.error(Diagnostic::error(
                        Code::LiteralOutOfRange,
                        format!("there is no test word {slot}"),
                        slot_arg.value.span,
                        format!("the test words are 0 to {}", TEST_WORDS - 1),
                    )));
                };
                ExprKind::SetRaw {
                    slot,
                    value: Box::new(value),
                }
            }
        }
    }

    /// The one unnamed argument of the intrinsic `name`, resolved: `name(x)`, with `x` its
    /// argument's name in the message.
    fn only_arg(&mut self, scope: &Scope, name: &str, x: &str, args: &[ast::Arg], span: Span) -> Result<Expr, ErrorReported> {
        let [arg] = args else {
            self.resolve_args_for_errors(scope, args);
            return Err(self.error(Diagnostic::error(
                Code::MissingArgument,
                format!("`{name}` takes one argument, but this gives it {}", args.len()),
                span,
                format!("expected `{name}({x})`"),
            )));
        };
        if let Some(param) = &arg.name {
            self.resolve_args_for_errors(scope, args);
            return Err(self.error(Diagnostic::error(
                Code::UnknownArgument,
                format!("`{name}` has no parameter `{}`", param.name),
                param.span,
                format!("write `{name}({x})`, with no name"),
            )));
        }
        Ok(self.resolve_expr(scope, &arg.value))
    }

    /// The arguments of an intrinsic written `name(x, p: a, q: b)`, as `usage` shows: `x`
    /// unnamed and resolved, then named arguments for `params`, unresolved, each where its
    /// parameter is. Any error in them makes the first an error.
    fn first_and_named<'e>(
        &mut self,
        scope: &Scope,
        name: &str,
        usage: &str,
        params: &[Symbol],
        args: &'e [ast::Arg],
        span: Span,
    ) -> (Result<Expr, ErrorReported>, Vec<Option<&'e ast::Arg>>) {
        let mut named = vec![None; params.len()];
        let Some((first, rest)) = args.split_first().filter(|(first, _)| first.name.is_none()) else {
            self.resolve_args_for_errors(scope, args);
            let reported = self.error(Diagnostic::error(
                Code::MissingArgument,
                format!("`{name}` takes its first argument without a name"),
                args.first().map_or(span, |a| a.span),
                format!("expected `{usage}`"),
            ));
            return (Err(reported), named);
        };
        let first = self.resolve_expr(scope, &first.value);
        let (matched, reported) = self.match_args(scope, name, None, params, rest, span);
        for (param, arg) in matched {
            named[param] = Some(arg);
        }
        match reported {
            Some(reported) => {
                // The named arguments aren't resolved by anyone else now.
                for arg in named.iter().flatten() {
                    self.resolve_expr(scope, &arg.value);
                }
                (Err(reported), named)
            }
            None => (Ok(first), named),
        }
    }

    /// The alarm code `e` is: a whole number written out, such as `0o4001`, that a program may
    /// raise (`AlarmCode::new`).
    fn alarm_code(&mut self, scope: &Scope, e: &ast::Expr) -> Result<AlarmCode, ErrorReported> {
        let literal = match &e.kind {
            ast::ExprKind::Name(path) => match self.scope_const(scope, path).transpose()? {
                Some(c) if c.ty == TyId::ERROR => return Err(self.reported()),
                // An `int` `const` is checked as its literal would be, where it's used.
                Some(c) if self.types.get(c.ty) == Ty::INT => Ok(c.literal),
                Some(c) => Err(format!(
                    "`{}` is a `{}`, but an alarm code is an `int`",
                    path.name.name,
                    self.types.display(c.ty)
                )),
                None => Ok(None),
            },
            _ => Ok(self.literal_of(e)?),
        };
        let why = match literal {
            Err(why) => why,
            Ok(None) => "an alarm code must be a number written out, such as `0o4001`".to_string(),
            Ok(Some(l)) if !l.value.is_whole() => format!("`{l}` isn't an alarm code: a code is a whole number"),
            Ok(Some(l)) if l.negative => format!("`-0o{:o}` isn't an alarm code: a code is above zero", l.value.digits),
            Ok(Some(l)) => match AlarmCode::new(l.value.digits) {
                Ok(code) => return Ok(code),
                Err(BadAlarmCode::Zero) => "0 isn't an alarm code: an empty alarm word means no alarm".to_string(),
                Err(BadAlarmCode::TooLarge) => {
                    format!(
                        "`0o{:o}` is too large for an alarm code, which is at most `0o37777`",
                        l.value.digits
                    )
                }
                Err(BadAlarmCode::Check) => format!(
                    "`0o{:o}` is an alarm code the compiler's checks use: theirs are `0o{:o}` to `0o{:o}`",
                    l.value.digits,
                    AlarmCode::CHECKS.start(),
                    AlarmCode::CHECKS.end()
                ),
                Err(BadAlarmCode::Runtime) => format!(
                    "`0o{:o}` is an alarm code the runtime uses: the runtime's are `0o{:o}` to `0o{:o}`",
                    l.value.digits,
                    AlarmCode::RUNTIME.start(),
                    AlarmCode::RUNTIME.end()
                ),
            },
        };
        Err(self.error(
            Diagnostic::error(Code::BadAlarmCode, why, e.span, "not an alarm code a program can raise")
                .with_note("alarm codes are octal, as the DSKY shows them: write them with `0o`"),
        ))
    }

    /// `saturate(e)` or `wrap(e)`: `e`'s outermost operation saturates or wraps instead of
    /// failing (semantics 3.2). `saturate` applies to `+`, `-`, `/` and `as`; `wrap` to `+` and
    /// `-`, which are the operations that wrap in ones' complement.
    fn handle_overflow(&mut self, mut e: Expr, mode: ArithMode) -> ExprKind {
        let name = mode.intrinsic().expect("saturate or wrap");
        let applies = match (&mut e.kind, mode.guard()) {
            (ExprKind::Error(_), _) => return e.kind,
            (
                ExprKind::Binary {
                    mode: m @ ArithMode::Checked,
                    ..
                },
                _,
            ) => {
                *m = mode;
                true
            }
            (
                ExprKind::Div {
                    guard: g @ Guard::Checked,
                    ..
                }
                | ExprKind::As {
                    guard: g @ Guard::Checked,
                    ..
                },
                Some(guard),
            ) => {
                *g = guard;
                true
            }
            _ => false,
        };
        if applies {
            return e.kind;
        }
        let (what, operations) = match mode {
            ArithMode::Wrap => ("wrap", "a `+` or `-`"),
            _ => ("saturate", "a `+`, `-`, `/` or `as`"),
        };
        let outermost = match &e.kind {
            ExprKind::Div {
                guard: Guard::Checked, ..
            }
            | ExprKind::As {
                guard: Guard::Checked, ..
            } => "this can saturate, but not wrap",
            ExprKind::Binary { .. } | ExprKind::Div { .. } | ExprKind::As { .. } => "this already saturates or wraps",
            _ => "not an operation that can fail",
        };
        ExprKind::Error(
            self.error(
                Diagnostic::error(
                    Code::NothingToHandle,
                    format!("`{name}` has nothing to {what}: its argument's outermost operation isn't {operations}"),
                    e.span,
                    outermost,
                )
                .with_note("only the outermost operation saturates or wraps: `saturate(a + b + c)` still checks `a + b`"),
            ),
        )
    }

    /// The literal `e` is, with the minus in front of it if there is one, and its unit: `3`, `-3`
    /// or `2.5m/s`.
    fn literal_of(&mut self, e: &ast::Expr) -> Result<Option<Literal>, ErrorReported> {
        let (n, negative) = match &e.kind {
            ast::ExprKind::Number(n) => (n, false),
            ast::ExprKind::Unary {
                op: ast::UnOp::Neg,
                operand,
            } => match &operand.kind {
                ast::ExprKind::Number(n) => (n, true),
                _ => return Ok(None),
            },
            _ => return Ok(None),
        };
        let unit = match &n.unit {
            Some(unit) => unit_of(unit, self.diagnostics)?,
            None => Unit::NONE,
        };
        Ok(Some(Literal {
            value: n.value,
            negative,
            unit,
            approx: n.approx,
        }))
    }
}

/// The `k` of a scale argument, `Bk`: `B3` is one name, and `B-6` is the name `B`, a minus and a
/// number. A `k` too large for an `i64` saturates, for `scale_in_range` to refuse.
fn scale_of(arg: &ast::TypeArg) -> Option<i64> {
    match arg {
        ast::TypeArg::Name(ident) => ident
            .name
            .strip_prefix('B')
            .filter(|digits| !digits.is_empty() && digits.bytes().all(|b| b.is_ascii_digit()))
            .map(|digits| digits.parse::<i64>().unwrap_or(i64::MAX)),
        ast::TypeArg::Minus { name, number } if name.name == "B" && number.unit.is_none() && number.value.is_whole() => {
            Some(i64::try_from(number.value.digits).map_or(i64::MIN, |k| -k))
        }
        ast::TypeArg::Minus { .. } | ast::TypeArg::Unit(_) | ast::TypeArg::Type(_) => None,
    }
}

/// The unit `written` names, or the error that it isn't one (semantics 2.2).
fn unit_of(written: &ast::UnitRef, diagnostics: &mut Diagnostics) -> Result<Unit, ErrorReported> {
    let mut unit = Unit::NONE;
    for term in &written.terms {
        let text = term.name.name.as_str();
        let one = Unit::term(text).map_err(|error| {
            let d = match error {
                UnitError::Unknown => {
                    let d = Diagnostic::error(
                        Code::UnknownUnit,
                        format!("unknown unit `{text}`"),
                        term.name.span,
                        "not a unit",
                    );
                    if text.contains('^') {
                        d.with_help(format!(
                            "write a power straight after its unit, without `^`: `{}`",
                            text.replace('^', "")
                        ))
                    } else {
                        d.with_note(
                            "the units are m, ft, nmi, cs, ms, s, mct, kg, N, Hz, rev, rad and deg, and programs can't \
                             define more",
                        )
                    }
                }
                UnitError::BadPower => Diagnostic::error(
                    Code::UnknownUnit,
                    format!("`{text}` isn't a unit and a power"),
                    term.name.span,
                    "not a power",
                )
                .with_help(format!(
                    "a power is 2 to {MAX_POWER}, written straight after its unit: `m/s2`"
                )),
                UnitError::TooLarge => too_large(written.span),
            };
            diagnostics.emit(d)
        })?;
        let combined = match term.op {
            ast::UnitOp::Mul => unit * one,
            ast::UnitOp::Div => unit / one,
        };
        unit = combined.ok_or_else(|| diagnostics.emit(too_large(written.span)))?;
    }
    Ok(unit)
}

fn too_large(span: Span) -> Diagnostic {
    Diagnostic::error(Code::UnknownUnit, "this unit's powers are too large", span, "too large").with_note(format!(
        "a unit has each named unit to a power of at most {MAX_POWER}, either way"
    ))
}

#[derive(Debug, Clone, Copy)]
enum Intrinsic {
    /// `abs(x)`.
    Abs,
    /// `saturate(e)`: `e`'s outermost operation saturates.
    Saturate,
    /// `wrap(e)`: `e`'s outermost `+` or `-` wraps.
    Wrap,
    /// `alarm(code)`.
    Alarm,
    /// `check(cond, alarm: code)`.
    Check,
    /// `clamp(x, lo: a, hi: b)`.
    Clamp,
    /// `Some(e)`.
    Some,
    /// `$tests::set_raw(slot: n, value: e)`.
    SetRaw,
    /// `$clock::now()`.
    Now,
}
