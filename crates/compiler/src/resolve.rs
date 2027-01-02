//! Name resolution: AST → HIR.
//!
//! Declarations come first, so a body can call a function defined after it and a type can name
//! one declared after it: every name in every module, then every `type` item, then each
//! function's signature, then the bodies. Names become ids, written types become
//! `TyId`s and named arguments are matched to parameters; the rest is `typeck`'s, so every
//! expression's type is left `UNKNOWN`. Every error is collected, and an expression that fails
//! becomes `ExprKind::Error` so one mistake doesn't cause others.

use std::collections::{HashMap, HashSet};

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
        self, Arg, ArithMode, ArithOp, AsmOperand, CmpOp, ConstDef, ConstDefId, Expr, ExprKind, Field, FieldValue, FnId, FnKind,
        Function, Global, GlobalId, Guard, HeaderValue, Hir, Job, JobId, LocalId, LocalKind, LogicOp, Module, ModuleId,
        ModuleName, OnError, Owner, ParamIdx, Program, ProgramId, Request, RuntimeState, Stmt, StmtKind, Task, TaskId, TestEnd,
        UnOp, VecProduct, Wait,
    },
    interface::{Fill, interface},
    literal::{self, Literal},
    symbol::{Interner, Symbol},
    typeck::{self, scale_out_of_range},
    types::{EnumDef, EnumId, FieldIdx, Num, Ty, TyId, Types, VariantIdx, exact, scale_in_range},
    units::{MAX_POWER, Unit, UnitError},
};

/// One parsed file.
#[derive(Clone, Copy)]
pub struct ParsedFile<'a> {
    pub file: FileId,
    pub ast: &'a ast::Module,
}

/// One of the DSKY job's hooks (<stdlib>/job.moon): what it is, and its parameter's `$dsky` type.
struct DskyHook {
    name: &'static str,
    kind: FnKind,
    number: &'static str,
    declaration: &'static str,
}

const DSKY_HOOKS: [DskyHook; 4] = [
    DskyHook {
        name: "noun",
        kind: FnKind::Sub,
        number: "NounNumber",
        declaration: "sub noun(number: $dsky::NounNumber) -> bool { … }",
    },
    DskyHook {
        name: "load",
        kind: FnKind::Sub,
        number: "NounNumber",
        declaration: "sub load(number: $dsky::NounNumber) -> bool { … }",
    },
    DskyHook {
        name: "verb",
        kind: FnKind::Sub,
        number: "VerbNumber",
        declaration: "sub verb(number: $dsky::VerbNumber) -> bool { … }",
    },
    DskyHook {
        name: "change_program",
        kind: FnKind::State,
        number: "ProgramNumber",
        declaration: "state change_program (number: $dsky::ProgramNumber) { … }",
    },
];

/// The stdlib files whose items go in the entry module rather than a `$` module of their own.
pub struct EntryFiles<'a> {
    /// A test build's test side (docs/testing.md): its items are the entry module's, as the
    /// program's are, and `MAIN` goes to its `test`.
    pub test: Option<ParsedFile<'a>>,
    /// What every program has in its entry module: `MAIN`, `DSKY`, `P00` and `OnError`.
    pub prelude: ParsedFile<'a>,
    /// The runtime library's waits, which go in the entry module of a program that names them.
    pub waits: ParsedFile<'a>,
    /// The DSKY job's hooks for a program that defines none of them.
    pub hooks: ParsedFile<'a>,
}

/// Resolves the entry file and the standard library's modules, each with its name (`$tests`),
/// and the files whose items join the entry module.
pub fn resolve<'ast>(
    entry: ParsedFile<'ast>,
    stdlib: &[(&str, ParsedFile<'ast>)],
    EntryFiles {
        test,
        prelude,
        waits,
        hooks,
    }: EntryFiles<'ast>,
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
        globals: IndexVec::new(),
        global_decls: Vec::new(),
        defs: HashMap::new(),
        named: HashMap::new(),
        reported: None,
        commit: None,
        first_action: None,
        in_requires: None,
        requests: HashMap::new(),
        calls: HashMap::new(),
        requires_calls: Vec::new(),
        var_reads: HashMap::new(),
        frames: Vec::new(),
        sites: HashMap::new(),
        bare_gotos: HashSet::new(),
        arm_names: HashMap::new(),
        waits: waits.ast,
        wait_fns: HashMap::new(),
        pending_waits: Vec::new(),
        jobs: IndexVec::new(),
        tasks: IndexVec::new(),
        program_decls: IndexVec::new(),
        task_runs: HashSet::new(),
        block_defs: HashMap::new(),
        prelude: prelude.file,
        prelude_names: HashSet::new(),
    };

    let entry_module = cx.add_module(ModuleName::Entry, entry);
    debug_assert_eq!(entry_module, ModuleId::ENTRY);
    let mut files = vec![(entry_module, entry)];
    files.extend(test.map(|test| (entry_module, test)));
    for &(name, file) in stdlib {
        let name = ModuleName::Named(cx.interner.intern(name));
        files.push((cx.add_module(name, file), file));
    }
    // The prelude's items are the entry module's, after the program's own, so that the program's
    // functions keep their ids. A program can't take their names.
    cx.prelude_names = prelude
        .ast
        .items
        .iter()
        .map(|item| cx.interner.intern(&item.name().name))
        .collect();
    files.push((entry_module, prelude));
    // The DSKY job calls the entry module's hooks: the program's, or if it defines none of them,
    // the runtime's nouns and OPR ERR for the rest.
    let defines_hook = entry
        .ast
        .items
        .iter()
        .any(|item| DSKY_HOOKS.iter().any(|hook| hook.name == item.name().name));
    if !defines_hook {
        files.push((entry_module, hooks));
    }

    // Declarations are order-independent (semantics 2.1.1): every name is declared before any
    // type is resolved, and every type before any signature uses it.
    let mut fns = Vec::new();
    let mut downlists = Vec::new();
    for (module, file) in files {
        for item in &file.ast.items {
            cx.no_annotations(item);
            match &item.kind {
                ast::ItemKind::Type { name, def } => cx.declare_type(module, name, def),
                ast::ItemKind::Const { name, ty, value } => cx.declare_const(module, name, ty, value),
                ast::ItemKind::Var { name, ty, value } => cx.declare_global(module, name, ty, value.as_ref()),
                ast::ItemKind::State { .. } | ast::ItemKind::Sub { .. } => fns.push((cx.declare(module, item), item)),
                ast::ItemKind::Job { .. } => cx.declare_job(module, item, &mut fns),
                ast::ItemKind::Task { .. } => cx.declare_task(module, item, &mut fns),
                ast::ItemKind::Program { name, header, roots } => cx.declare_program(module, name, header, roots, item.span),
                ast::ItemKind::Downlist { entries, .. } => downlists.extend(entries.iter().map(|e| (module, e))),
            }
        }
    }
    cx.check_block_names();
    for id in cx.type_defs.ids() {
        cx.type_of(id, None);
    }
    for id in cx.const_decls.ids() {
        // An error is reported, and each use becomes `ExprKind::Error`.
        let _ = cx.const_of(id, None);
    }
    cx.resolve_globals();
    let downlist = cx.resolve_downlist(&downlists);
    let headers: Vec<_> = cx.jobs.ids().map(|id| cx.job_header(id)).collect();
    let task_headers: Vec<_> = cx.tasks.ids().map(|id| cx.task_header(id)).collect();
    let programs: Vec<_> = cx.program_decls.ids().map(|id| cx.program(id)).collect();
    for &(id, item) in &fns {
        cx.resolve_signature(id, item);
    }
    // Before any body, so that each `goto` knows whether its state has one.
    for &(id, item) in &fns {
        cx.resolve_requires(id, item);
    }
    // `MAIN` goes to `main`, or in a test build to the test side's `test`, which goes to `main`.
    let main_is_good = cx.check_start("main", "the program", entry.file)
        & test.is_none_or(|test| cx.check_start("test", "the test side", test.file));
    let hooks_are_good = !defines_hook || cx.check_hooks(entry.file);
    for (id, item) in fns {
        // `MAIN` goes to `main`, and `DSKY` to the hooks, which have been reported if they can't.
        if item.span.file != cx.prelude || (main_is_good && hooks_are_good) {
            cx.resolve_body(id, item);
        }
    }
    // The waits the bodies named, which name none themselves.
    for (id, item) in std::mem::take(&mut cx.pending_waits) {
        cx.resolve_body(id, item);
    }
    cx.check_requests_in_requires();

    let main_symbol = cx.interner.intern("MAIN");
    let Some(&Def::Job(main)) = cx.defs.get(&(ModuleId::ENTRY, main_symbol)) else {
        unreachable!("<stdlib>/job.moon defines `MAIN`, and no program can");
    };
    let dsky_symbol = cx.interner.intern("DSKY");
    let Some(&Def::Job(dsky)) = cx.defs.get(&(ModuleId::ENTRY, dsky_symbol)) else {
        unreachable!("<stdlib>/job.moon defines `DSKY`, and no program can");
    };
    let mut jobs = IndexVec::new();
    for (decl, header) in cx.jobs.iter().zip(headers) {
        let (Some(start), Some(header)) = (decl.start, header) else {
            continue;
        };
        jobs.push(Job {
            name: cx.interner.intern(&decl.name.name),
            module: decl.module,
            start,
            priority: header.priority,
            on_error: header.on_error,
            period: header.period,
            deadline: header.deadline,
            span: decl.span,
        });
    }
    let mut tasks = IndexVec::new();
    for (decl, header) in cx.tasks.iter().zip(task_headers) {
        let (Some(run), Some(TaskHeader { every, on_error, timer })) = (decl.run, header) else {
            continue;
        };
        tasks.push(Task {
            name: cx.interner.intern(&decl.name.name),
            module: decl.module,
            run,
            every,
            on_error,
            timer,
            span: decl.span,
        });
    }
    let idle_symbol = cx.interner.intern("P00");
    let Some(&Def::Program(idle)) = cx.defs.get(&(ModuleId::ENTRY, idle_symbol)) else {
        unreachable!("<stdlib>/job.moon defines `P00`, and no program can");
    };
    let programs: Option<IndexVec<ProgramId, Program>> = programs.into_iter().collect();
    let programs = programs.filter(|programs| cx.check_aborts(programs));
    let (true, Some(programs)) = (
        main_is_good && hooks_are_good && jobs.len() == cx.jobs.len() && tasks.len() == cx.tasks.len(),
        programs,
    ) else {
        return None;
    };
    Some(Hir {
        modules: cx.modules,
        fns: cx.fns,
        consts: cx.consts,
        globals: cx.globals,
        jobs,
        tasks,
        main,
        dsky,
        programs,
        idle,
        downlist,
    })
}

/// What a name in a module stands for. Types, constants, variables and functions share the one
/// namespace, so a type and a sub can't share a name.
#[derive(Clone, Copy)]
enum Def {
    Fn(FnId),
    Type(TypeDefId),
    Const(ConstDeclId),
    Global(GlobalId),
    Job(JobId),
    Task(TaskId),
    Program(ProgramId),
}

/// A `job` item, its header resolved once every `const` is.
struct JobDecl<'ast> {
    module: ModuleId,
    name: &'ast ast::Ident,
    header: &'ast [ast::Arg],
    /// Its block's `state start ()`, if it has a good one (E0902).
    start: Option<FnId>,
    span: Span,
}

/// What a job's header gives: `priority`, and the optional fields.
struct JobHeader {
    priority: HeaderValue,
    on_error: Option<HeaderValue>,
    period: Option<HeaderValue>,
    deadline: Option<HeaderValue>,
}

/// What a task's header gives: every field is optional.
struct TaskHeader {
    every: Option<HeaderValue>,
    on_error: Option<HeaderValue>,
    timer: Option<HeaderValue>,
}

/// A `task` item, its header resolved once every `const` is.
struct TaskDecl<'ast> {
    module: ModuleId,
    name: &'ast ast::Ident,
    header: &'ast [ast::Arg],
    /// Its block's `sub run()`, if it has a good one (E0906).
    run: Option<FnId>,
    span: Span,
}

/// A `program` item, resolved once every `const`, job and task is declared.
struct ProgramDecl<'ast> {
    module: ModuleId,
    name: &'ast ast::Ident,
    header: &'ast [ast::Arg],
    roots: &'ast [ast::Ident],
    span: Span,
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
const BUILTIN_TYPES: [&str; 8] = ["int", "bool", "sp", "dp", "time", "Job", "Task", "Program"];

/// Why a loop's bounds must be constants.
const LOOP_COUNT: &str = "every loop's count is known when the program is compiled";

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
    /// The module-level `var`s, and the type and value each declares, resolved once every `const`
    /// is.
    globals: IndexVec<GlobalId, Global>,
    global_decls: Vec<(GlobalId, ModuleId, &'ast ast::TypeRef, Option<&'ast ast::Expr>)>,
    /// Every module's definitions, by name.
    defs: HashMap<(ModuleId, Symbol), Def>,
    /// The modules a path can name: all but the entry file's.
    named: HashMap<Symbol, ModuleId>,
    /// An error reported so far, if there is one: what stands behind a type that failed to resolve.
    reported: Option<ErrorReported>,
    /// Inside a `commit`: whether a `once` action is in it yet. Without one, the `commit` isn't
    /// needed (W0005).
    commit: Option<bool>,
    /// The first `once` action of the body being resolved.
    first_action: Option<Span>,
    /// Resolving the `requires` of this state: it runs at every `goto` into it, so it may not
    /// commit or call a `once` sub (E0810).
    in_requires: Option<FnId>,
    /// The first `$core::start` or `$core::stop` in each function's body, its first read of a
    /// module-level `var`, the subs each body calls, and each call in a `requires`: a `requires`
    /// may not make a request or read a `var`, through a sub either (E0810).
    requests: HashMap<FnId, Span>,
    var_reads: HashMap<FnId, (Span, GlobalId)>,
    calls: HashMap<FnId, Vec<FnId>>,
    requires_calls: Vec<(FnId, FnId, Span)>,
    /// The arms being resolved, innermost last: everything resolved while there is one is in
    /// the innermost.
    frames: Vec<Frame>,
    /// How many `goto … then`s into each state there are so far: the next one's site number.
    sites: HashMap<FnId, u32>,
    /// The `goto`s written bare, `goto S;`, so that a missing argument says so.
    bare_gotos: HashSet<Span>,
    /// How many arms of each name each module has, so that a second `goto … then` in a state
    /// names its arms apart.
    arm_names: HashMap<(ModuleId, String), u32>,
    /// Where the runtime library's waits are defined.
    waits: &'ast ast::Module,
    /// The waits added so far: a `goto` adds each the first time it names it.
    wait_fns: HashMap<Wait, FnId>,
    /// The waits added whose bodies are still to be resolved.
    pending_waits: Vec<(FnId, &'ast ast::Item)>,
    /// The `job` items.
    jobs: IndexVec<JobId, JobDecl<'ast>>,
    /// The `task` items, and their blocks' `run`s, which nothing but T3RUPT calls.
    tasks: IndexVec<TaskId, TaskDecl<'ast>>,
    task_runs: HashSet<FnId>,
    /// The `program` items, numbered as HIR numbers them.
    program_decls: IndexVec<ProgramId, ProgramDecl<'ast>>,
    /// The states and subs in each block, which only the block can name.
    block_defs: HashMap<(Owner, Symbol), FnId>,
    /// The file `<stdlib>/job.moon`, whose items are the entry module's.
    prelude: FileId,
    /// The names it defines, which the program's own items can't take.
    prelude_names: HashSet<Symbol>,
}

/// What an arm runs: its block, or the one `goto` of `then goto X(…);`.
#[derive(Clone, Copy)]
enum ArmBody<'ast> {
    Block(&'ast ast::Block),
    Stmt(&'ast ast::Stmt),
}

/// One arm as written: the names it binds the exit's values to, what it runs, and where it is.
type WrittenArm<'ast> = (Vec<Option<&'ast ast::Ident>>, ArmBody<'ast>, Span);

/// An arm being resolved, and the scope of the `goto` it's an arm of: the names it can capture.
struct Frame {
    arm: FnId,
    caller: Scope,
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
    /// That `file` (the program, or a test build's test side) defines the state `name` that
    /// `MAIN` goes to, with no parameters or exits.
    fn check_start(&mut self, name: &str, file_is: &str, file: FileId) -> bool {
        let symbol = self.interner.intern(name);
        let Some(&Def::Fn(start)) = self.defs.get(&(ModuleId::ENTRY, symbol)) else {
            self.diagnostics.emit(
                Diagnostic::unlabelled(Code::NoMain, format!("{file_is} has no `{name}`"), Span::new(file, 0, 0))
                    .with_help(format!("add `state {name} () {{ … }}`, where {file_is} starts")),
            );
            return false;
        };
        let f = &self.fns[start];
        let problem = match (f.kind, f.param_count) {
            (FnKind::State, 0) if !f.exits.is_empty() => {
                format!("`{name}` has exits, but nothing goes to it to say what happens on them")
            }
            (FnKind::State, 0) => return true,
            (FnKind::Sub, _) => format!("`{name}` is a sub, but {file_is} starts in a state"),
            (FnKind::State, _) => format!("`{name}` has parameters, but nothing gives them values"),
        };
        let span = f.span;
        self.error(
            Diagnostic::error(Code::BadMain, problem, span, format!("{file_is} starts here"))
                .with_help(format!("declare it `state {name} () {{ … }}`")),
        );
        false
    }

    /// A program that defines any of the DSKY job's hooks defines all four, as the job calls them.
    fn check_hooks(&mut self, entry: FileId) -> bool {
        let dsky = self.named[&self.interner.intern("$dsky")];
        let mut good = true;
        let mut missing = Vec::new();
        let mut first = None;
        for hook in DSKY_HOOKS {
            let symbol = self.interner.intern(hook.name);
            let Some(&Def::Fn(f)) = self.defs.get(&(ModuleId::ENTRY, symbol)) else {
                missing.push(hook);
                continue;
            };
            let ty = self.interner.intern(hook.number);
            let Some(&Def::Type(ty)) = self.defs.get(&(dsky, ty)) else {
                unreachable!("<stdlib>/dsky.moon defines `{}`", hook.number);
            };
            let ty = self.type_of(ty, None);
            let f = &self.fns[f];
            first.get_or_insert(f.span);
            let param = f.params().next().map(|p| &f.locals[p]);
            let fits = f.kind == hook.kind
                && f.param_count == 1
                && param.is_some_and(|p| p.ty == ty && self.interner.get(p.name) == "number")
                && match hook.kind {
                    FnKind::Sub => f.ret == TyId::BOOL,
                    FnKind::State => f.exits.is_empty(),
                };
            if !fits {
                let span = f.span;
                good = false;
                self.error(
                    Diagnostic::error(
                        Code::BadDskyHook,
                        format!("`{}` isn't as the DSKY job calls it", hook.name),
                        span,
                        "defined here",
                    )
                    .with_help(format!("declare it `{}`", hook.declaration)),
                );
            }
        }
        if !missing.is_empty() {
            let names: Vec<String> = missing.iter().map(|hook| format!("`{}`", hook.name)).collect();
            let mut diagnostic = Diagnostic::error(
                Code::BadDskyHook,
                format!(
                    "the program defines some of the DSKY job's hooks, but not {}",
                    names.join(", ")
                ),
                first.unwrap_or(Span::new(entry, 0, 0)),
                "a hook",
            )
            .with_note("a program that defines any of `noun`, `load`, `verb` and `change_program` defines all four");
            for hook in missing {
                diagnostic = diagnostic.with_help(format!("add `{}`", hook.declaration));
            }
            self.error(diagnostic);
            good = false;
        }
        good
    }

    fn declare(&mut self, module: ModuleId, item: &ast::Item) -> FnId {
        let id = self.add_fn(module, item, None);
        let name = match &item.kind {
            ast::ItemKind::State { name, .. } | ast::ItemKind::Sub { name, .. } => name,
            ast::ItemKind::Type { .. }
            | ast::ItemKind::Const { .. }
            | ast::ItemKind::Var { .. }
            | ast::ItemKind::Job { .. }
            | ast::ItemKind::Task { .. }
            | ast::ItemKind::Program { .. }
            | ast::ItemKind::Downlist { .. } => {
                unreachable!("only states and subs are functions")
            }
        };
        self.define(module, name, Def::Fn(id));
        id
    }

    /// The function `item` defines, in the block of `owner` if it's in one, with its signature
    /// still to be resolved, and no name in the module yet.
    fn add_fn(&mut self, module: ModuleId, item: &ast::Item, owner: Option<Owner>) -> FnId {
        let (kind, name, params, ret) = match &item.kind {
            ast::ItemKind::State { name, params, .. } => (FnKind::State, name, params, None),
            ast::ItemKind::Sub { name, params, ret, .. } => (FnKind::Sub, name, params, ret.as_ref()),
            ast::ItemKind::Type { .. }
            | ast::ItemKind::Const { .. }
            | ast::ItemKind::Var { .. }
            | ast::ItemKind::Job { .. }
            | ast::ItemKind::Task { .. }
            | ast::ItemKind::Program { .. }
            | ast::ItemKind::Downlist { .. } => {
                unreachable!("only states and subs are functions")
            }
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
        let effect = match &item.kind {
            ast::ItemKind::Sub { effects, .. } => self.declared_effect(effects),
            _ => Effect::Repeatable,
        };
        let ret = if ret.is_some() { TyId::UNKNOWN } else { TyId::UNIT };
        let budget = self.budget(item);

        let symbol = self.interner.intern(&name.name);
        self.fns.push(Function {
            kind,
            module,
            name: symbol,
            effect,
            param_count,
            ret,
            requires: Vec::new(),
            exits: IndexVec::new(),
            arm: None,
            wait: None,
            budget,
            owner,
            locals,
            body: hir::Block {
                stmts: Vec::new(),
                end: name.span,
            },
            span: name.span,
        })
    }

    /// The runtime library's `wait`, adding it to the program the first time it's named. Its body
    /// is resolved with the others'.
    fn wait_state(&mut self, wait: Wait) -> FnId {
        if let Some(&f) = self.wait_fns.get(&wait) {
            return f;
        }
        let waits = self.waits;
        let item = waits
            .items
            .iter()
            .find(|item| matches!(&item.kind, ast::ItemKind::State { name, .. } if name.name == wait.name()))
            .expect("waits.moon defines each wait");
        let id = self.add_fn(ModuleId::ENTRY, item, None);
        self.fns[id].wait = Some(wait);
        self.resolve_signature(id, item);
        self.pending_waits.push((id, item));
        self.wait_fns.insert(wait, id);
        id
    }

    /// Adds `def` to `module` under `name`, unless something there has the name already.
    fn define(&mut self, module: ModuleId, name: &ast::Ident, def: Def) {
        let symbol = self.interner.intern(&name.name);
        let runtime = RuntimeState::from_name(&name.name).is_some() || Wait::from_name(&name.name).is_some();
        if matches!(def, Def::Fn(_)) && module == ModuleId::ENTRY && runtime {
            self.error(
                Diagnostic::error(
                    Code::DuplicateDefinition,
                    format!("`{}` is defined more than once", name.name),
                    name.span,
                    "defined again here",
                )
                .with_note(format!(
                    "the runtime provides the state `{}`, and every program can `goto` it",
                    name.name
                ))
                .with_help("give this one another name"),
            );
        } else if module == ModuleId::ENTRY && name.span.file != self.prelude && self.prelude_names.contains(&symbol) {
            self.error(
                Diagnostic::error(
                    Code::DuplicateDefinition,
                    format!("`{}` is defined more than once", name.name),
                    name.span,
                    "defined again here",
                )
                .with_note(format!("the standard library provides `{}` to every program", name.name))
                .with_help("give this one another name"),
            );
        } else if let Some(&earlier) = self.defs.get(&(module, symbol)) {
            let earlier = match earlier {
                Def::Fn(f) => self.fns[f].span,
                Def::Type(t) => self.type_defs[t].name.span,
                Def::Const(c) => self.const_decls[c].name.span,
                Def::Global(g) => self.globals[g].span,
                Def::Job(j) => self.jobs[j].name.span,
                Def::Task(t) => self.tasks[t].name.span,
                Def::Program(p) => self.program_decls[p].name.span,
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

    /// Declares a module-level `var`. Its type and value are resolved later, by `resolve_globals`.
    fn declare_global(
        &mut self,
        module: ModuleId,
        name: &'ast ast::Ident,
        ty: &'ast ast::TypeRef,
        value: Option<&'ast ast::Expr>,
    ) {
        let id = self.globals.push(Global {
            name: self.interner.intern(&name.name),
            module,
            ty: TyId::UNKNOWN,
            value: None,
            span: name.span,
        });
        self.global_decls.push((id, module, ty, value));
        self.define(module, name, Def::Global(id));
    }

    /// Each module-level `var`'s type, and its first value, so that it's set when the program
    /// starts: what a `const`'s may be, or a record, a `vec`, `Some` or `None` of those.
    fn resolve_globals(&mut self) {
        for (id, module, ty, value) in std::mem::take(&mut self.global_decls) {
            let ty = self.resolve_type(module, ty);
            let value = value.map(|value| self.global_value(module, value));
            self.globals[id].ty = ty;
            self.globals[id].value = value;
        }
    }

    /// What the `downlist` blocks put in the runtime's slots (semantics 9.5): for each entry, a
    /// slot `extern downlist` names, at most once (E0143), and a `var` or a field of one whose
    /// words fill its pairs, or its one word, exactly (E0142).
    fn resolve_downlist(&mut self, entries: &[(ModuleId, &ast::DownlistEntry)]) -> Vec<hir::Downlisted> {
        let mut downlist: Vec<hir::Downlisted> = Vec::new();
        for &(module, entry) in entries {
            let slots = interface().downlist();
            let Some(slot) = slots.iter().find(|s| s.name == entry.slot.name) else {
                let names: Vec<_> = slots.iter().map(|s| s.name.as_str()).collect();
                self.error(
                    Diagnostic::error(
                        Code::UnknownDownlistSlot,
                        format!("the downlist has no slot `{}`", entry.slot.name),
                        entry.slot.span,
                        "not a slot the runtime's list has",
                    )
                    .with_note(format!("a program may fill {}", names.join(", "))),
                );
                continue;
            };
            let symbol = self.interner.intern(&entry.var.name);
            let Some(&Def::Global(global)) = self.defs.get(&(module, symbol)) else {
                self.error(
                    Diagnostic::error(
                        Code::UnknownName,
                        format!("no module-level `var` `{}`", entry.var.name),
                        entry.var.span,
                        "not a `var` or `pad var` of this module",
                    )
                    .with_help("a downlist slot takes a module-level `var`, or a field of one"),
                );
                continue;
            };
            let (mut ty, mut offset) = (self.globals[global].ty, 0);
            let mut path = entry.var.name.clone();
            let mut good = true;
            for field in &entry.fields {
                let found = match self.types.get(ty) {
                    Ty::Record(r) => {
                        let def = self.types.record_def(r);
                        def.field(self.interner.intern(&field.name)).map(|i| def.fields[i])
                    }
                    _ => None,
                };
                let Some(found) = found else {
                    let ty = self.types.display(ty);
                    self.error(Diagnostic::error(
                        Code::UnknownField,
                        format!("`{path}` has no field `{}`", field.name),
                        field.span,
                        format!("`{path}` is a `{ty}`"),
                    ));
                    good = false;
                    break;
                };
                ty = found.ty;
                offset += found.offset;
                path = format!("{path}.{}", field.name);
            }
            if !good || self.types.get(ty) == Ty::Error {
                continue;
            }
            let words = self.types.words(ty);
            if words != slot.words() {
                let display = self.types.display(ty);
                self.error(
                    Diagnostic::error(
                        Code::DownlistWords,
                        format!(
                            "`{path}` is {}, and `{}` sends {}",
                            counted(words),
                            slot.name,
                            counted(slot.words())
                        ),
                        entry.span,
                        format!("a `{display}`"),
                    )
                    .with_note(match slot.fill {
                        Fill::Pairs(_) => "a slot sends its words whole, as they are, a pair every 20 ms",
                        Fill::Word(_) => "a slot that packs two words sends each as it is, with the other, every 20 ms",
                    }),
                );
                continue;
            }
            if let Some(earlier) = downlist.iter().find(|d| d.slot == slot.slot && d.fill == slot.fill) {
                let earlier = earlier.span;
                self.error(
                    Diagnostic::error(
                        Code::DownlistTwice,
                        format!("`{}` is filled twice", slot.name),
                        entry.span,
                        "filled again here",
                    )
                    .with_secondary(earlier, "first filled here"),
                );
                continue;
            }
            downlist.push(hir::Downlisted {
                slot: slot.slot,
                fill: slot.fill,
                global,
                offset,
                span: entry.span,
            });
        }
        downlist.sort_by_key(|d| (d.slot, d.fill == Fill::Word(2)));
        downlist
    }

    /// A module-level `var`'s first value, or a part of it.
    fn global_value(&mut self, module: ModuleId, e: &ast::Expr) -> Expr {
        let expr = |kind| Expr {
            kind,
            ty: TyId::UNKNOWN,
            span: e.span,
        };
        match &e.kind {
            ast::ExprKind::Record { ty, fields } => {
                expr(self.resolve_record(module, ty, fields, &mut |r, e| r.global_value(module, e)))
            }
            ast::ExprKind::Vector(components) => {
                expr(self.resolve_vector(components, e.span, &mut |r, e| r.global_value(module, e)))
            }
            ast::ExprKind::Call {
                callee: ast::Path { module: None, name, .. },
                args,
            } if name.name == "Some" => {
                match self.only_arg_by("Some", "e", args, e.span, &mut |r, e| r.global_value(module, e)) {
                    Ok(value) => expr(ExprKind::Some(Box::new(value))),
                    Err(reported) => expr(ExprKind::Error(reported)),
                }
            }
            ast::ExprKind::Name(ast::Path { module: None, name, .. }) if name.name == "None" => expr(ExprKind::None),
            ast::ExprKind::Name(path) if let Some(variant) = self.variant(module, path) => expr(match variant {
                Ok((of, variant)) => ExprKind::Variant { of, variant },
                Err(reported) => ExprKind::Error(reported),
            }),
            _ => self
                .const_value(
                    module,
                    e,
                    "a module-level `var`'s first value must be a literal, a `const`, minus either, \
                     an enum variant, or a record, `vec`, `Some` or `None` of them",
                )
                .map_or_else(|reported| expr(ExprKind::Error(reported)), |(value, _)| value),
        }
    }

    /// Declares a `job` item and the states and subs in its block, which go in `fns` with the
    /// module's. Its header is resolved later, by `job_header`.
    fn declare_job(&mut self, module: ModuleId, item: &'ast ast::Item, fns: &mut Vec<(FnId, &'ast ast::Item)>) {
        let ast::ItemKind::Job { name, header, items } = &item.kind else {
            unreachable!("declare_job takes a job");
        };
        let id = self.jobs.push(JobDecl {
            module,
            name,
            header,
            start: None,
            span: item.span,
        });
        self.define(module, name, Def::Job(id));
        self.declare_block(module, Owner::Job(id), name, items, fns);
        self.jobs[id].start = self.job_start(id, name, items);
    }

    /// Declares a `task` item and the subs in its block, which go in `fns` with the module's. Its
    /// header is resolved later, by `task_header`.
    fn declare_task(&mut self, module: ModuleId, item: &'ast ast::Item, fns: &mut Vec<(FnId, &'ast ast::Item)>) {
        let ast::ItemKind::Task { name, header, items } = &item.kind else {
            unreachable!("declare_task takes a task");
        };
        let id = self.tasks.push(TaskDecl {
            module,
            name,
            header,
            run: None,
            span: item.span,
        });
        self.define(module, name, Def::Task(id));
        self.declare_block(module, Owner::Task(id), name, items, fns);
        let run = self.task_run(id, name, items);
        self.tasks[id].run = run;
        self.task_runs.extend(run);
    }

    /// Declares a `program` item. Its header and list are resolved later, by `program`, once
    /// every job and task has a name.
    fn declare_program(
        &mut self,
        module: ModuleId,
        name: &'ast ast::Ident,
        header: &'ast [ast::Arg],
        roots: &'ast [ast::Ident],
        span: Span,
    ) {
        let id = self.program_decls.push(ProgramDecl {
            module,
            name,
            header,
            roots,
            span,
        });
        self.define(module, name, Def::Program(id));
    }

    /// The program `id` declares: its header's values and the jobs and tasks it lists, each a
    /// job or task of its module, once. Its `abort` is `P00` if the header leaves it out.
    fn program(&mut self, id: ProgramId) -> Option<Program> {
        let ProgramDecl {
            module,
            name,
            header,
            roots,
            span,
        } = self.program_decls[id];
        let values = self.header(module, name, header, &Field::PROGRAM);
        let mut jobs = Vec::new();
        let mut tasks = Vec::new();
        let mut listed: Vec<&ast::Ident> = Vec::new();
        let mut failed = values.is_none();
        for root in roots {
            if let Some(earlier) = listed.iter().find(|r| r.name == root.name) {
                let earlier = earlier.span;
                self.error(
                    Diagnostic::error(
                        Code::ProgramRoot,
                        format!("`{}` lists `{}` twice", name.name, root.name),
                        root.span,
                        "listed again here",
                    )
                    .with_secondary(earlier, "first listed here"),
                );
                failed = true;
                continue;
            }
            listed.push(root);
            let symbol = self.interner.intern(&root.name);
            match self.defs.get(&(module, symbol)) {
                Some(&Def::Job(job)) => jobs.push(job),
                Some(&Def::Task(task)) => tasks.push(task),
                found => {
                    let label = if found.is_some() {
                        "not a job or a task"
                    } else {
                        "not defined in this module"
                    };
                    self.error(
                        Diagnostic::error(
                            Code::ProgramRoot,
                            format!("`{}` lists `{}`, which isn't a job or a task", name.name, root.name),
                            root.span,
                            label,
                        )
                        .with_help("a program lists the jobs and tasks of its module that run while it's selected"),
                    );
                    failed = true;
                }
            }
        }
        let mut values = values?;
        let mut take = |field: Field| values[field as usize].take();
        let (number, abort, load_limit, background) = (
            take(Field::Number),
            take(Field::Abort),
            take(Field::LoadLimit),
            take(Field::Background),
        );
        let Some(number) = number else {
            self.error(
                Diagnostic::error(
                    Code::ProgramNumber,
                    format!("`{}` has no `number`", name.name),
                    name.span,
                    "a program shows its number in PROG",
                )
                .with_help(format!(
                    "give it one from {} to {}: `program {}(number: 63) {{ … }}`",
                    Program::NUMBERS.start(),
                    Program::NUMBERS.end(),
                    name.name
                )),
            );
            return None;
        };
        let is_idle = module == ModuleId::ENTRY && span.file == self.prelude;
        let abort = match abort {
            Some(HeaderValue {
                value:
                    Expr {
                        kind: ExprKind::Program(abort),
                        span: at,
                        ..
                    },
                ..
            }) => Some((abort, at)),
            Some(_) => unreachable!("header_value gives an `abort` a program"),
            None => None,
        };
        let abort = match abort {
            Some((abort, at)) if abort == id => {
                self.error(
                    Diagnostic::error(
                        Code::ProgramAbort,
                        format!("`{}` aborts into itself", name.name),
                        at,
                        "its own name",
                    )
                    .with_note("an abort selects another program, one that makes the program's work safe")
                    .with_help("leave `abort` out to abort into `P00`"),
                );
                return None;
            }
            Some((abort, _)) => abort,
            None if is_idle => id,
            None => {
                let idle = self.interner.intern("P00");
                let Some(&Def::Program(idle)) = self.defs.get(&(ModuleId::ENTRY, idle)) else {
                    unreachable!("<stdlib>/job.moon defines `P00`");
                };
                idle
            }
        };
        (!failed).then(|| Program {
            name: self.interner.intern(&name.name),
            module,
            number,
            abort,
            load_limit,
            background,
            jobs,
            tasks,
            span,
        })
    }

    /// Reports each program whose `abort` lists one of its roots: an abort ends the failing root
    /// and selects the abort program, which would start it again (E0913). And more programs than
    /// a membership mask has bits for (E0914). `true` if there's neither.
    fn check_aborts(&mut self, programs: &IndexVec<ProgramId, Program>) -> bool {
        let mut good = true;
        for program in programs.iter() {
            let abort = &programs[program.abort];
            let shared = program
                .jobs
                .iter()
                .find(|job| abort.jobs.contains(job))
                .map(|&job| self.jobs[job].name.name.clone())
                .or_else(|| {
                    let task = program.tasks.iter().find(|task| abort.tasks.contains(task))?;
                    Some(self.tasks[*task].name.name.clone())
                });
            if let Some(shared) = shared {
                let at = abort.span;
                let (name, abort) = (
                    self.interner.get(program.name).to_owned(),
                    self.interner.get(abort.name).to_owned(),
                );
                self.error(
                    Diagnostic::error(
                        Code::ProgramAbort,
                        format!("`{name}` aborts into `{abort}`, which lists `{shared}` as `{name}` does"),
                        program.span,
                        format!("`{name}` lists `{shared}`"),
                    )
                    .with_secondary(at, format!("`{abort}` lists it too"))
                    .with_note("an abort ends the root that failed, and its abort program would start it again")
                    .with_help(format!("take `{shared}` out of one of them")),
                );
                good = false;
            }
        }
        if programs.len() > Program::MAX {
            let span = programs
                .iter()
                .find(|p| p.module == ModuleId::ENTRY && p.span.file != self.prelude)
                .map_or(Span::new(self.prelude, 0, 0), |p| p.span);
            self.error(
                Diagnostic::unlabelled(
                    Code::TooManyPrograms,
                    format!(
                        "the program has {} programs, with `P00`, but at most {}",
                        programs.len(),
                        Program::MAX
                    ),
                    span,
                )
                .with_note("the runtime keeps which programs list a job or task in one word, a bit for each but `P00`"),
            );
            good = false;
        }
        good
    }

    /// Declares the functions in `owner`'s block, `items`, reporting anything else there: a job's
    /// block holds states and subs, a task's only subs, since interrupt code has no states.
    fn declare_block(
        &mut self,
        module: ModuleId,
        owner: Owner,
        name: &ast::Ident,
        items: &'ast [ast::Item],
        fns: &mut Vec<(FnId, &'ast ast::Item)>,
    ) {
        let (holds, help) = match owner {
            Owner::Job(_) => ("a job's block holds only its states and subs", "declare it outside the job"),
            Owner::Task(_) => (
                "a task's block holds only its subs",
                "declare it outside the task; a task runs to its end, so it has no states",
            ),
        };
        for item in items {
            self.no_annotations(item);
            let what = match &item.kind {
                ast::ItemKind::Sub { .. } => {
                    self.declare_in_block(module, owner, item, fns);
                    continue;
                }
                ast::ItemKind::State { .. } if matches!(owner, Owner::Job(_)) => {
                    self.declare_in_block(module, owner, item, fns);
                    continue;
                }
                ast::ItemKind::State { .. } => "a state",
                ast::ItemKind::Type { .. } => "a type",
                ast::ItemKind::Const { .. } => "a `const`",
                ast::ItemKind::Var { .. } => "a `var`",
                ast::ItemKind::Job { .. } => "a job",
                ast::ItemKind::Task { .. } => "a task",
                ast::ItemKind::Program { .. } => "a program",
                ast::ItemKind::Downlist { .. } => "a `downlist`",
            };
            self.error(
                Diagnostic::error(
                    Code::BlockItem,
                    format!("`{}` is {what} in the block of `{}`", item.name().name, name.name),
                    item.name().span,
                    holds,
                )
                .with_help(help),
            );
        }
    }

    /// Declares the state or sub `item` in `owner`'s block.
    fn declare_in_block(
        &mut self,
        module: ModuleId,
        owner: Owner,
        item: &'ast ast::Item,
        fns: &mut Vec<(FnId, &'ast ast::Item)>,
    ) {
        let f = self.add_fn(module, item, Some(owner));
        let symbol = self.fns[f].name;
        if let Some(&earlier) = self.block_defs.get(&(owner, symbol)) {
            let earlier = self.fns[earlier].span;
            self.error(
                Diagnostic::error(
                    Code::DuplicateDefinition,
                    format!("`{}` is defined more than once", item.name().name),
                    item.name().span,
                    "defined again here",
                )
                .with_secondary(earlier, "first defined here"),
            );
        } else {
            self.block_defs.insert((owner, symbol), f);
        }
        fns.push((f, item));
    }

    /// The `state start ()` in a job's block, where the job starts with nothing to give it.
    fn job_start(&mut self, id: JobId, job: &ast::Ident, items: &[ast::Item]) -> Option<FnId> {
        let Some(start) = items.iter().find(|item| {
            matches!(&item.kind, ast::ItemKind::State { name, .. } | ast::ItemKind::Sub { name, .. } if name.name == "start")
        }) else {
            self.error(
                Diagnostic::error(
                    Code::JobStart,
                    format!("`{}` has no `start`", job.name),
                    job.span,
                    "a job starts in its block's `start`",
                )
                .with_help("add `state start () { … }` to its block"),
            );
            return None;
        };
        let problem = match &start.kind {
            ast::ItemKind::Sub { .. } => "`start` is a sub, but a job starts in a state",
            ast::ItemKind::State { params, .. } if !params.is_empty() => "`start` has parameters, but nothing gives them values",
            ast::ItemKind::State { requires, .. } if !requires.is_empty() => {
                "`start` has a `requires`, but nothing goes to it to check it"
            }
            ast::ItemKind::State { exits, .. } if !exits.is_empty() => {
                "`start` has exits, but nothing goes to it to say what happens on them"
            }
            _ => {
                let symbol = self.interner.intern("start");
                return self.block_defs.get(&(Owner::Job(id), symbol)).copied();
            }
        };
        self.error(
            Diagnostic::error(
                Code::JobStart,
                problem,
                start.name().span,
                format!("`{}` starts here", job.name),
            )
            .with_help("declare it `state start () { … }`"),
        );
        None
    }

    /// The `sub run()` in a task's block, which T3RUPT runs when the task is due. A restart in it
    /// runs it again from the top, so it's repeatable, not `once`.
    fn task_run(&mut self, id: TaskId, task: &ast::Ident, items: &[ast::Item]) -> Option<FnId> {
        let Some(run) = items.iter().find(|item| {
            matches!(&item.kind, ast::ItemKind::State { name, .. } | ast::ItemKind::Sub { name, .. } if name.name == "run")
        }) else {
            self.error(
                Diagnostic::error(
                    Code::TaskRun,
                    format!("`{}` has no `run`", task.name),
                    task.span,
                    "a task runs its block's `run`",
                )
                .with_help("add `sub run() { … }` to its block"),
            );
            return None;
        };
        let problem = match &run.kind {
            // Reported as a state in a task's block.
            ast::ItemKind::State { .. } => return None,
            ast::ItemKind::Sub { params, .. } if !params.is_empty() => "`run` has parameters, but nothing gives them values",
            ast::ItemKind::Sub { ret: Some(_), .. } => "`run` returns a value, but nothing takes it",
            ast::ItemKind::Sub { effects, .. } if effects.iter().any(|e| e.name == "once") => {
                "`run` is `once`, but a restart runs it again from the top"
            }
            _ => {
                let symbol = self.interner.intern("run");
                return self.block_defs.get(&(Owner::Task(id), symbol)).copied();
            }
        };
        self.error(
            Diagnostic::error(Code::TaskRun, problem, run.name().span, format!("`{}` runs here", task.name))
                .with_help("declare it `sub run() { … }`"),
        );
        None
    }

    /// Reports each state or sub in a block that takes a name the block could otherwise see: one
    /// in its module, or a runtime state or wait. Every job's block has its `start`, and every
    /// task's its `run`.
    fn check_block_names(&mut self) {
        let start = self.interner.intern("start");
        let run = self.interner.intern("run");
        let mut taken: Vec<FnId> = self
            .block_defs
            .iter()
            .filter(|&(&(owner, symbol), _)| {
                let name = self.interner.get(symbol);
                let (module, entry) = match owner {
                    Owner::Job(job) => (self.jobs[job].module, start),
                    Owner::Task(task) => (self.tasks[task].module, run),
                };
                symbol != entry
                    && (self.defs.contains_key(&(module, symbol))
                        || RuntimeState::from_name(name).is_some()
                        || Wait::from_name(name).is_some())
            })
            .map(|(_, &f)| f)
            .collect();
        taken.sort_unstable();
        for f in taken {
            let (name, span, owner) = (self.fns[f].name, self.fns[f].span, self.fns[f].owner.expect("in a block"));
            let owner = match owner {
                Owner::Job(job) => self.jobs[job].name.name.clone(),
                Owner::Task(task) => self.tasks[task].name.name.clone(),
            };
            let name = self.interner.get(name).to_owned();
            self.error(
                Diagnostic::error(
                    Code::BlockItem,
                    format!("`{name}` in the block of `{owner}` takes a name its module has already"),
                    span,
                    "a name the block can see",
                )
                .with_help("give this one another name"),
            );
        }
    }

    /// The values `id`'s header gives its fields: a named argument each, `priority` required.
    fn job_header(&mut self, id: JobId) -> Option<JobHeader> {
        let JobDecl {
            module, name, header, ..
        } = self.jobs[id];
        let mut values = self.header(module, name, header, &Field::JOB)?;
        let mut take = |field: Field| values[field as usize].take();
        let (priority, on_error, period, deadline) = (
            take(Field::Priority),
            take(Field::OnError),
            take(Field::Period),
            take(Field::Deadline),
        );
        let Some(priority) = priority else {
            self.error(
                Diagnostic::error(
                    Code::MissingArgument,
                    format!("`{}` has no `priority`", name.name),
                    name.span,
                    "a job runs at the priority its header gives",
                )
                .with_help(format!(
                    "give it one from {} to {}, higher first: `job {}(priority: 20)`",
                    Job::PRIORITIES.start(),
                    Job::PRIORITIES.end(),
                    name.name
                )),
            );
            return None;
        };
        Some(JobHeader {
            priority,
            on_error,
            period,
            deadline,
        })
    }

    /// The values `id`'s header gives its fields: a named argument each, neither required.
    fn task_header(&mut self, id: TaskId) -> Option<TaskHeader> {
        let TaskDecl {
            module, name, header, ..
        } = self.tasks[id];
        let [_, on_error, every, .., timer] = self.header(module, name, header, &Field::TASK)?;
        if let Some(value) = &on_error
            && let ExprKind::Variant { variant, .. } = value.value.kind
            && OnError::ALL[variant.index()] == OnError::Restart
        {
            self.error(
                Diagnostic::error(
                    Code::TaskRestart,
                    format!("`{}` restarts the computer when a check in it fails", name.name),
                    value.value.span,
                    "a task can't restart",
                )
                .with_note(
                    "a task's restart would come back inside whatever job it interrupted, and with no job running nothing would stop it failing again",
                )
                .with_help("give it `OnError::Abort` or `OnError::Continue`"),
            );
            return None;
        }
        Some(TaskHeader { every, on_error, timer })
    }

    /// The values `header` gives `fields`, the fields of `name`'s declaration, each where its
    /// `Field` is: `None` if any is wrong.
    fn header(
        &mut self,
        module: ModuleId,
        name: &ast::Ident,
        header: &[ast::Arg],
        fields: &[Field],
    ) -> Option<[Option<HeaderValue>; Field::ALL.len()]> {
        let mut values: [Option<HeaderValue>; Field::ALL.len()] = Default::default();
        let mut failed = false;
        let what = if fields == Field::JOB {
            "a job"
        } else if fields == Field::TASK {
            "a task"
        } else {
            "a program"
        };
        for arg in header {
            let Some(arg_name) = &arg.name else {
                self.error(
                    Diagnostic::error(
                        Code::UnknownArgument,
                        format!("`{}`'s header names each field it gives a value for", name.name),
                        arg.span,
                        "a value without a field",
                    )
                    .with_help(format!("write `{}: …`", fields[0].name())),
                );
                failed = true;
                continue;
            };
            let Some(&field) = fields.iter().find(|f| f.name() == arg_name.name) else {
                let names: Vec<String> = fields.iter().map(|f| f.name().to_string()).collect();
                self.error(
                    Diagnostic::error(
                        Code::UnknownArgument,
                        format!("{what} has no field `{}`", arg_name.name),
                        arg_name.span,
                        "not a field",
                    )
                    .with_help(format!("its fields are {}", typeck::list(&names, "and"))),
                );
                failed = true;
                continue;
            };
            if values[field as usize].is_some() {
                self.error(Diagnostic::error(
                    Code::DuplicateArgument,
                    format!("`{}` is given twice", field.name()),
                    arg_name.span,
                    "given again here",
                ));
                failed = true;
                continue;
            }
            match self.header_value(module, what, field, &arg.value) {
                Ok(value) => values[field as usize] = Some(value),
                Err(_) => failed = true,
            }
        }
        (!failed).then_some(values)
    }

    /// The value a header of `what`, "a job", "a task" or "a program", gives `field`: a priority,
    /// a period or a number is written as a `const`'s value is, an `on_error` is a variant of
    /// `OnError`, and an `abort` names a program of the module.
    fn header_value(&mut self, module: ModuleId, what: &str, field: Field, e: &ast::Expr) -> Result<HeaderValue, ErrorReported> {
        match field {
            Field::Priority
            | Field::Every
            | Field::Number
            | Field::Period
            | Field::Deadline
            | Field::LoadLimit
            | Field::Background => {
                let int = |units| Fixed::from_units(arith::Ty::INT, units).expect("an int");
                let range =
                    match field {
                        Field::Priority => {
                            Num::plain(arith::Ty::INT).in_range(int(*Job::PRIORITIES.start()), int(*Job::PRIORITIES.end()))
                        }
                        Field::Number => {
                            Num::plain(arith::Ty::INT).in_range(int(*Program::NUMBERS.start()), int(*Program::NUMBERS.end()))
                        }
                        Field::LoadLimit => Num::plain(arith::Ty::INT)
                            .in_range(int(*Program::LOAD_LIMITS.start()), int(*Program::LOAD_LIMITS.end())),
                        Field::Background => Num::plain(arith::Ty::INT)
                            .in_range(int(*Program::BACKGROUNDS.start()), int(*Program::BACKGROUNDS.end())),
                        _ => {
                            let time = Num::time();
                            let cs = |units| Fixed::from_units(time.repr, units).expect("a period is a time");
                            time.in_range(cs(*Task::EVERY.start()), cs(*Task::EVERY.end()))
                        }
                    };
                let ty = self.types.number(range);
                let message = format!("{what}'s `{}` must be a literal, a `const`, or minus either", field.name());
                let (value, _) = self.const_value(module, e, &message)?;
                Ok(HeaderValue { ty, value })
            }
            Field::Abort => {
                let named = match &e.kind {
                    ast::ExprKind::Name(ast::Path { module: None, name, .. }) => {
                        let symbol = self.interner.intern(&name.name);
                        match self.defs.get(&(module, symbol)) {
                            Some(&Def::Program(program)) => Ok(program),
                            Some(_) => Err("not a program"),
                            None => Err("not defined in this module"),
                        }
                    }
                    _ => Err("not a program's name"),
                };
                let program = named.map_err(|label| {
                    self.error(
                        Diagnostic::error(
                            Code::ProgramAbort,
                            "a program's `abort` must name a program of its module",
                            e.span,
                            label,
                        )
                        .with_help("name the program an abort selects: `abort: SAFING`"),
                    )
                })?;
                let value = Expr {
                    kind: ExprKind::Program(program),
                    ty: TyId::PROGRAM,
                    span: e.span,
                };
                Ok(HeaderValue {
                    ty: TyId::PROGRAM,
                    value,
                })
            }
            Field::OnError | Field::Timer => {
                let (name, help) = match field {
                    Field::OnError => ("OnError", "write `OnError::Restart`, `OnError::Abort` or `OnError::Continue`"),
                    _ => ("Timer", "write `Timer::T3` or `Timer::T5`"),
                };
                let symbol = self.interner.intern(name);
                let Some(&Def::Type(of)) = self.defs.get(&(ModuleId::ENTRY, symbol)) else {
                    unreachable!("<stdlib>/job.moon defines `OnError` and `Timer`");
                };
                let ty = self.type_of(of, None);
                let kind = match &e.kind {
                    ast::ExprKind::Name(path) if path.module.as_ref().is_some_and(|m| m.name == name) => {
                        match self.variant(ModuleId::ENTRY, path).expect("it's a type") {
                            Ok((of, variant)) => ExprKind::Variant { of, variant },
                            Err(reported) => return Err(reported),
                        }
                    }
                    _ => {
                        return Err(self.error(
                            Diagnostic::error(
                                Code::BadConstValue,
                                format!("{what}'s `{}` must be a variant of `{name}`", field.name()),
                                e.span,
                                format!("not `{name}::…`"),
                            )
                            .with_help(help),
                        ));
                    }
                };
                let value = Expr {
                    kind,
                    ty: TyId::UNKNOWN,
                    span: e.span,
                };
                Ok(HeaderValue { ty, value })
            }
        }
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
                let resolved = self
                    .const_value(
                        module,
                        value,
                        "a `const`'s value must be a literal, another `const`, or minus either",
                    )
                    .map(|(value, literal)| ResolvedConst {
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
    /// `const`, or minus a `const` (a minus on a literal is part of the literal). `rule` says so,
    /// for anything else.
    fn const_value(&mut self, module: ModuleId, e: &ast::Expr, rule: &str) -> Result<(Expr, Option<Literal>), ErrorReported> {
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
                Diagnostic::error(Code::BadConstValue, rule, e.span, "not a literal or a `const`")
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
        if self.names_local(scope, symbol) {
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
            let ty = if ty.is_handle() {
                self.error(handle_held(field.ty.name.span, "a record field", ty));
                TyId::ERROR
            } else {
                ty
            };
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
            ast::ItemKind::Type { .. }
            | ast::ItemKind::Const { .. }
            | ast::ItemKind::Var { .. }
            | ast::ItemKind::Job { .. }
            | ast::ItemKind::Task { .. }
            | ast::ItemKind::Program { .. }
            | ast::ItemKind::Downlist { .. } => {
                unreachable!("only states and subs are functions")
            }
        };
        let module = self.fns[id].module;
        for (param, p) in params.iter().zip(self.fns[id].params()) {
            let ty = self.resolve_type(module, &param.ty);
            self.fns[id].locals[p].ty = ty;
        }
        if let Some(ret) = ret {
            self.fns[id].ret = self.resolve_type(module, ret);
        }
        if let ast::ItemKind::State { name, exits, .. } = &item.kind {
            self.resolve_exits(id, name, exits);
        }
    }

    /// A state's `exits { … }`: each exit once, each value of one once. A state has one clause
    /// (E0814).
    fn resolve_exits(&mut self, id: FnId, name: &ast::Ident, clauses: &[ast::ExitsClause]) {
        let Some(first) = clauses.first() else {
            return;
        };
        for clause in &clauses[1..] {
            self.error(
                Diagnostic::error(
                    Code::RequiresClause,
                    format!("`{}` has a second `exits`", name.name),
                    clause.span,
                    "a second clause",
                )
                .with_secondary(first.span, "the first")
                .with_help("put every exit in the one `exits { … }`, with a comma between them"),
            );
        }
        let module = self.fns[id].module;
        for decl in clauses.iter().flat_map(|c| &c.exits) {
            let symbol = self.interner.intern(&decl.name.name);
            let earlier = self.fns[id].exits.iter().find(|e| e.name == symbol).map(|e| e.span);
            if let Some(earlier) = earlier {
                self.error(
                    Diagnostic::error(
                        Code::UndeclaredExit,
                        format!("`{}` declares the exit `{}` twice", name.name, decl.name.name),
                        decl.name.span,
                        "declared again here",
                    )
                    .with_secondary(earlier, "first declared here"),
                );
                continue;
            }
            let mut values: Vec<hir::ExitValue> = Vec::new();
            for value in &decl.values {
                let symbol = self.interner.intern(&value.name.name);
                if let Some(earlier) = values.iter().find(|v| v.name == symbol) {
                    let earlier = earlier.span;
                    self.error(
                        Diagnostic::error(
                            Code::DuplicateParameter,
                            format!("value `{}` of exit `{}` is declared twice", value.name.name, decl.name.name),
                            value.name.span,
                            "declared again here",
                        )
                        .with_secondary(earlier, "first declared here"),
                    );
                    continue;
                }
                let ty = self.resolve_type(module, &value.ty);
                values.push(hir::ExitValue {
                    name: symbol,
                    ty,
                    span: value.name.span,
                });
            }
            self.fns[id].exits.push(hir::ExitDef {
                name: symbol,
                values,
                span: decl.name.span,
            });
        }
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

    /// The module a path names, as `$pinball` in `$pinball::key()`.
    fn named_module(&mut self, m: &ast::Ident) -> Result<ModuleId, ErrorReported> {
        if let Some(&module) = self.named.get(&self.interner.intern(&m.name)) {
            return Ok(module);
        }
        let mut d = Diagnostic::error(
            Code::UnknownModule,
            format!("unknown module `{}`", m.name),
            m.span,
            "no module by this name",
        );
        if !m.name.starts_with('$') {
            d = d.with_note("including other files isn't supported yet");
        }
        Err(self.error(d))
    }

    /// The type `ty` names, without the range written after it.
    fn unranged_type(&mut self, module: ModuleId, ty: &ast::TypeRef) -> TyId {
        // Another module's type, as `$pinball::Key`: one its `type` or `enum` items declare.
        if let Some(m) = &ty.module {
            return match self.named_module(m) {
                Ok(other) => self.named_type(other, ty),
                Err(_) => TyId::ERROR,
            };
        }
        let name = ty.name.name.as_str();
        let precision = match name {
            "sp" => Precision::Single,
            "dp" => Precision::Double,
            "int" | "bool" | "Job" | "Task" | "Program" => {
                if let Some(arg) = ty.args.first() {
                    self.error(Diagnostic::error(
                        Code::BadTypeArgument,
                        format!("`{name}` takes no scale"),
                        arg.span(),
                        "remove this",
                    ));
                    return TyId::ERROR;
                }
                return match name {
                    "int" => TyId::INT,
                    "bool" => TyId::BOOL,
                    "Job" => TyId::JOB,
                    "Task" => TyId::TASK,
                    _ => TyId::PROGRAM,
                };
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
            "mat" => return self.mat_type(module, ty),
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
        if payload.is_handle() {
            self.error(handle_held(ty.args[0].span(), "an `Option`'s payload", payload));
            return TyId::ERROR;
        }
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

    /// `mat<T>`: `T` is a `dp`, and the matrix is three rows of `vec<T>`.
    fn mat_type(&mut self, module: ModuleId, ty: &ast::TypeRef) -> TyId {
        let Some(element) = self.type_argument(module, ty, "`mat<dp<B1>>`") else {
            return TyId::ERROR;
        };
        if !matches!(self.types.get(element), Ty::Num(n) if n.repr.precision == Precision::Double) {
            let shown = self.types.display(element).to_string();
            self.error(
                Diagnostic::error(
                    Code::BadTypeArgument,
                    format!("a `mat` holds `dp`s, not `{shown}`"),
                    ty.args[0].span(),
                    "not a `dp`",
                )
                .with_note("the interpreter's matrix ops are on double precision"),
            );
            return TyId::ERROR;
        }
        let row = self.types.intern(Ty::Vec(element));
        self.types.intern(Ty::Mat(row))
    }

    /// The one type that `Option` or `vec` takes, resolved, or `None` once its error is reported.
    fn type_argument(&mut self, module: ModuleId, ty: &ast::TypeRef, example: &str) -> Option<TyId> {
        let arg = match ty.args.as_slice() {
            [ast::TypeArg::Name(name)] => ast::TypeRef {
                module: None,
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
        let name = match &ty.module {
            Some(m) => format!("{}::{name}", m.name),
            None => name.clone(),
        };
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
            Some(Def::Global(_)) => "a `var`, not a type",
            Some(Def::Job(_)) => "a job, not a type",
            Some(Def::Task(_)) => "a task, not a type",
            Some(Def::Program(_)) => "a program, not a type",
            None => "not a type",
        };
        self.error(
            Diagnostic::error(Code::UnknownType, format!("unknown type `{name}`"), ty.name.span, label)
                .with_help("a type is `int`, `bool`, `sp<Bk>`, `dp<Bk>` or one a `type` item declares"),
        );
        TyId::ERROR
    }

    /// A state's `requires`, whose conditions see only the state's parameters. `main` can't have
    /// one: nothing goes to it. A state has one clause, braced (E0814).
    fn resolve_requires(&mut self, id: FnId, item: &ast::Item) {
        let ast::ItemKind::State { name, requires, .. } = &item.kind else {
            return;
        };
        let Some(first) = requires.first() else {
            return;
        };
        for clause in requires.iter().filter(|c| !c.braced) {
            self.error(
                Diagnostic::error(
                    Code::RequiresClause,
                    "a `requires` takes its conditions in braces",
                    clause.span,
                    "no braces",
                )
                .with_help("write `requires { … }`, with a comma between conditions"),
            );
        }
        for clause in &requires[1..] {
            self.error(
                Diagnostic::error(
                    Code::RequiresClause,
                    format!("`{}` has a second `requires`", name.name),
                    clause.span,
                    "a second clause",
                )
                .with_secondary(first.span, "the first")
                .with_help("put every condition in the one `requires { … }`, with a comma between them"),
            );
        }
        let f = &self.fns[id];
        let scope = Scope {
            module: f.module,
            f: id,
            names: f.params().map(|p| (f.locals[p].name, p)).collect(),
        };
        if f.module == ModuleId::ENTRY && name.name == "main" {
            self.error(
                Diagnostic::error(
                    Code::BadMain,
                    "`main` has a `requires`, but the program starts in it with no `goto`",
                    first.span,
                    "nothing checks this",
                )
                .with_help("leave out the `requires`"),
            );
        }
        self.in_requires = Some(id);
        let conds = requires.iter().flat_map(|c| &c.conds);
        let exprs = conds.map(|r| self.resolve_expr(&scope, r)).collect();
        self.in_requires = None;
        self.fns[id].requires = exprs;
    }

    /// E0810 for each sub a `requires` calls that makes a request or reads a module-level `var`,
    /// itself or through the subs it calls: the request would be the `goto`'s, applied by its
    /// save, and the `var` can change before the state runs.
    fn check_requests_in_requires(&mut self) {
        for (state, callee, span) in std::mem::take(&mut self.requires_calls) {
            let mut seen = HashSet::new();
            let mut stack = vec![callee];
            while let Some(f) = stack.pop() {
                if !seen.insert(f) {
                    continue;
                }
                let found = if let Some(&at) = self.requests.get(&f) {
                    Some(("makes a request".to_string(), at, "the request"))
                } else if let Some(&(at, global)) = self.var_reads.get(&f) {
                    let name = self.interner.get(self.globals[global].name);
                    Some((format!("reads `{name}`, a module-level `var`,"), at, "the read"))
                } else {
                    None
                };
                if let Some((does, at, label)) = found {
                    let (callee_name, f_name) = (self.fn_name(callee), self.fn_name(f));
                    let what = if f == callee {
                        format!("calls `{callee_name}`, which {}", does.trim_end_matches(','))
                    } else {
                        format!("calls `{callee_name}`, which {does} through `{f_name}`")
                    };
                    let d = self.requires_diagnostic(state, span, what).with_secondary(at, label);
                    self.error(d);
                    break;
                }
                stack.extend(self.calls.get(&f).into_iter().flatten().copied());
            }
        }
    }

    /// E0810: an action in a `requires`, which runs again at every `goto`.
    fn action_in_requires(&mut self, state: FnId, span: Span, what: String) -> ErrorReported {
        let d = self.requires_diagnostic(state, span, what);
        self.error(d)
    }

    fn requires_diagnostic(&self, state: FnId, span: Span, what: String) -> Diagnostic {
        let name = self.fn_name(state);
        Diagnostic::error(
            Code::RequiresNotRepeatable,
            format!("the `requires` of `{name}` {what}"),
            span,
            "not repeatable",
        )
        .with_note("a `requires` is checked at every `goto` into the state, before anything is saved")
        .with_help("check only the parameters, with repeatable subs")
    }

    fn resolve_body(&mut self, id: FnId, item: &ast::Item) {
        let body = match &item.kind {
            ast::ItemKind::State { body, .. } | ast::ItemKind::Sub { body, .. } => body,
            ast::ItemKind::Type { .. }
            | ast::ItemKind::Const { .. }
            | ast::ItemKind::Var { .. }
            | ast::ItemKind::Job { .. }
            | ast::ItemKind::Task { .. }
            | ast::ItemKind::Program { .. }
            | ast::ItemKind::Downlist { .. } => {
                unreachable!("only a function has a body")
            }
        };
        let f = &self.fns[id];
        let mut scope = Scope {
            module: f.module,
            f: id,
            names: f.params().map(|p| (f.locals[p].name, p)).collect(),
        };
        self.first_action = None;
        self.fns[id].body = self.resolve_block(&mut scope, body);
        if let ast::ItemKind::Sub { effects, .. } = &item.kind {
            self.check_declared_effect(id, effects);
        }
    }

    /// The names a block declares go out of scope at its end. A `commit` block's statements are
    /// the block's own: `commit` permits, and adds no code.
    fn resolve_block(&mut self, scope: &mut Scope, block: &ast::Block) -> hir::Block {
        let outer = scope.names.len();
        let mut stmts = Vec::new();
        self.resolve_stmts(scope, &block.stmts, &mut stmts);
        scope.names.truncate(outer);
        let end = Span::new(block.span.file, block.span.hi.saturating_sub(1), block.span.hi);
        hir::Block { stmts, end }
    }

    fn resolve_stmts(&mut self, scope: &mut Scope, stmts: &[ast::Stmt], out: &mut Vec<Stmt>) {
        for stmt in stmts {
            if let ast::StmtKind::Commit(block) = &stmt.kind {
                if self.in_arm(scope) {
                    self.commit_in_arm(stmt.span, "`commit` here");
                }
                let outer = scope.names.len();
                let errors = self.diagnostics.error_count();
                let acted = self.in_commit(|cx| cx.resolve_stmts(scope, &block.stmts, out));
                scope.names.truncate(outer);
                if !acted && self.diagnostics.error_count() == errors {
                    self.unneeded_commit(stmt.span, "nothing in the block is `once`");
                }
                continue;
            }
            if let Some(kind) = self.resolve_stmt(scope, stmt) {
                out.push(Stmt { kind, span: stmt.span });
            }
        }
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
                // A module-level `var` has no parts: if a field is taken of one, typeck says so.
                if let ast::ExprKind::Name(ast::Path { module: None, name, .. }) = &root.kind
                    && self.global(scope, name).is_some()
                {
                    let value = self.resolve_expr(scope, value);
                    let target = self.resolve_expr(scope, target);
                    return Some(StmtKind::Assign { target, value });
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
                let ends = (
                    self.constant(lo, "a `for` range", LOOP_COUNT),
                    self.constant(hi, "a `for` range", LOOP_COUNT),
                );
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
                let bound_value = self.constant(bound, "a `while` bound", LOOP_COUNT);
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
            ast::StmtKind::Goto {
                state,
                args,
                bare,
                rest,
                else_,
                then,
            } => {
                if *bare {
                    self.bare_gotos.insert(stmt.span);
                }
                self.resolve_goto(scope, state, args, *rest, else_.as_ref(), then.as_ref(), stmt.span)?
            }
            ast::StmtKind::Exit { name, args } => self.resolve_exit(scope, name, args, stmt.span)?,
            ast::StmtKind::Asm(asm) => self.resolve_asm(scope, asm, stmt.span)?,
            ast::StmtKind::Commit(_) => unreachable!("`resolve_block` takes a `commit` block apart"),
            ast::StmtKind::Error => return None,
        })
    }

    /// A constant `int`: a literal, or a negated one. `what` says what needs it, for the error.
    /// `e`'s value, which must be a plain constant: `what` is what it is, and `why` why it must be.
    fn constant(&mut self, e: &ast::Expr, what: &str, why: &str) -> Result<i16, ErrorReported> {
        let Some(literal) = self.literal_of(e)? else {
            return Err(self.error(
                Diagnostic::error(
                    Code::NotConstant,
                    format!("{what} must be a constant"),
                    e.span,
                    "not a constant",
                )
                .with_note(why.to_string()),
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

    fn resolve_asm(&mut self, scope: &Scope, asm: &ast::Asm, span: Span) -> Option<StmtKind> {
        let Some(op) = Op::from_mnemonic(&asm.op.name).filter(|op| op.in_asm()) else {
            let known: Vec<&str> = Op::ALL.iter().filter(|op| op.in_asm()).map(|op| op.mnemonic()).collect();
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
                if let Some(symbol) = runtime::Symbol::from_name(&label.name)
                    && !symbol.in_asm()
                {
                    self.error(
                        Diagnostic::error(
                            Code::UnknownRuntimeSymbol,
                            format!("@asm can't name `{symbol}`"),
                            label.span,
                            "the compiler's: it switches the bank the code runs in",
                        )
                        .with_note("the compiler places the code in banks, and makes the jumps and calls between them itself"),
                    );
                    return None;
                }
                let Some(symbol) = runtime::Symbol::from_name(&label.name) else {
                    let known: Vec<&str> = runtime::Symbol::ALL.iter().filter(|s| s.in_asm()).map(|s| s.name()).collect();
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
        if effect == Effect::Once {
            self.action(span, None);
        }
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

    /// The `@budget` before the sub or state `item`, if it has one (E1001 for any other
    /// annotation, a second one, or a value that isn't a positive constant duration).
    fn budget(&mut self, item: &ast::Item) -> Option<hir::Budget> {
        let mut budget: Option<hir::Budget> = None;
        for annotation in &item.annotations {
            if annotation.name.name != "budget" {
                self.unknown_annotation(annotation);
                continue;
            }
            if let Some(earlier) = budget {
                self.error(
                    Diagnostic::error(
                        Code::BadAnnotation,
                        format!("`{}` has two budgets", item.name().name),
                        annotation.span,
                        "a second one",
                    )
                    .with_secondary(earlier.span, "the first"),
                );
                continue;
            }
            let Some(thirds) = self.budget_value(annotation) else {
                continue;
            };
            let value = annotation.args[0].span;
            budget = Some(hir::Budget {
                thirds,
                span: annotation.span,
                value,
            });
        }
        budget
    }

    /// The value of `@budget(t)` in thirds of an MCT, or `None` once it's reported.
    fn budget_value(&mut self, annotation: &ast::Annotation) -> Option<u64> {
        let bad = |what: &str| {
            Diagnostic::error(
                Code::BadAnnotation,
                format!("a budget is one positive duration: {what}"),
                annotation.span,
                "not a budget",
            )
            .with_help("write a literal in `mct`, `ms`, `cs` or `s`, such as `@budget(10ms)`")
        };
        let [arg] = annotation.args.as_slice() else {
            self.error(bad(&format!("this has {} values", annotation.args.len())));
            return None;
        };
        let ast::ExprKind::Number(number) = &arg.kind else {
            self.error(bad("this isn't a literal"));
            return None;
        };
        let unit = match &number.unit {
            Some(written) => unit_of(written, self.diagnostics).ok()?,
            None => Unit::NONE,
        };
        // Thirds of an MCT: 3 a mct.
        let Some(factor) = unit.factor_to(Unit::term("mct").expect("a unit")).and_then(|f| f.ratio()) else {
            self.error(bad("this isn't a duration"));
            return None;
        };
        let (num, den) = factor;
        let ten = 10u128.checked_pow(number.value.frac_digits);
        let exact = ten.and_then(|ten| {
            let top = number.value.digits.checked_mul(num)?.checked_mul(3)?;
            let bottom = den.checked_mul(ten)?;
            Some((top / bottom, top % bottom == 0))
        });
        let Some((thirds, whole)) = exact else {
            self.error(bad("this is too large"));
            return None;
        };
        if !whole && !number.approx {
            // Rounding down is the claim's safe side: a segment that fits it fits the budget.
            self.error(
                Diagnostic::error(
                    Code::InexactLiteral,
                    "a budget is counted in thirds of an MCT, and this isn't a whole number of them",
                    arg.span,
                    "not exact",
                )
                .with_help("write `~` before it to round it down to a third"),
            );
            return None;
        }
        match u64::try_from(thirds) {
            Ok(0) => {
                self.error(bad("this is zero"));
                None
            }
            Ok(thirds) => Some(thirds),
            Err(_) => {
                self.error(bad("this is too large"));
                None
            }
        }
    }

    /// E1001 for an annotation that names no annotation.
    fn unknown_annotation(&mut self, annotation: &ast::Annotation) {
        self.error(
            Diagnostic::error(
                Code::BadAnnotation,
                format!("unknown annotation `@{}`", annotation.name.name),
                annotation.name.span,
                "not an annotation",
            )
            .with_help("the one annotation is `@budget`, before a sub or a state"),
        );
    }

    /// E1001 for each annotation on `item`, which isn't a sub or a state.
    fn no_annotations(&mut self, item: &ast::Item) {
        let what = match item.kind {
            ast::ItemKind::State { .. } | ast::ItemKind::Sub { .. } => return,
            ast::ItemKind::Type { .. } => "a type",
            ast::ItemKind::Const { .. } => "a `const`",
            ast::ItemKind::Var { .. } => "a `var`",
            ast::ItemKind::Job { .. } => "a job",
            ast::ItemKind::Task { .. } => "a task",
            ast::ItemKind::Program { .. } => "a program",
            ast::ItemKind::Downlist { .. } => "a `downlist`",
        };
        for annotation in &item.annotations {
            if annotation.name.name != "budget" {
                self.unknown_annotation(annotation);
                continue;
            }
            let help = match item.kind {
                ast::ItemKind::Task { .. } => "put it before the task's `sub run()`",
                _ => "put it before a sub or a state",
            };
            self.error(
                Diagnostic::error(
                    Code::BadAnnotation,
                    format!("`{}` is {what}, and only a sub or a state has a budget", item.name().name),
                    annotation.span,
                    "not on a sub or a state",
                )
                .with_help(help),
            );
        }
    }

    /// The effect a sub's signature declares: `once` if it says so (semantics 6.4). `once` is the
    /// only effect yet; later ones join the list, space-separated, in a fixed order.
    fn declared_effect(&mut self, effects: &[ast::Ident]) -> Effect {
        let mut once: Option<Span> = None;
        for word in effects {
            match word.name.as_str() {
                "once" => {
                    if let Some(first) = once {
                        self.error(
                            Diagnostic::error(Code::BadEffect, "`once` is declared twice", word.span, "declared again here")
                                .with_secondary(first, "first declared here"),
                        );
                    }
                    once.get_or_insert(word.span);
                }
                "repeatable" => {
                    self.error(
                        Diagnostic::error(
                            Code::BadEffect,
                            "`repeatable` isn't written in a signature",
                            word.span,
                            "every sub is repeatable unless it says `once`",
                        )
                        .with_help("leave it out"),
                    );
                }
                other => {
                    self.error(
                        Diagnostic::error(
                            Code::BadEffect,
                            format!("`{other}` isn't an effect"),
                            word.span,
                            "not an effect",
                        )
                        .with_help("the only effect is `once`, written between `)` and `->`"),
                    );
                }
            }
        }
        if once.is_some() { Effect::Once } else { Effect::Repeatable }
    }

    /// Whether `id` is the `run` in a task's block, good or not.
    fn is_task_run(&self, id: FnId) -> bool {
        self.block_defs
            .iter()
            .any(|(&(owner, symbol), &f)| f == id && matches!(owner, Owner::Task(_)) && self.interner.get(symbol) == "run")
    }

    /// A sub commits an action exactly when it's declared `once` (E0411, W0004).
    fn check_declared_effect(&mut self, id: FnId, effects: &[ast::Ident]) {
        let name = self.fn_name(id);
        let f = &self.fns[id];
        match (f.effect, self.first_action) {
            (Effect::Repeatable, Some(action)) if self.task_runs.contains(&id) => {
                let span = f.span;
                self.error(
                    Diagnostic::error(
                        Code::TaskRun,
                        "`run` commits an action, but a restart runs it again from the top",
                        action,
                        "committed here",
                    )
                    .with_secondary(span, "a task's `run`")
                    .with_note("a task can't be `once`: a restart in it runs its `run` again, so the action would happen twice")
                    .with_help("commit the action in a job's state, and have the task leave it a value"),
                );
            }
            (Effect::Repeatable, Some(action)) => {
                let span = f.span;
                self.error(
                    Diagnostic::error(
                        Code::CommitInRepeatableSub,
                        format!("`{name}` commits an action, so it must be declared `once`"),
                        action,
                        "committed here",
                    )
                    .with_secondary(span, "declared without `once`")
                    .with_note("calling it does something a restart mustn't repeat, and the call has to say so with `commit`")
                    .with_help(format!("declare it `sub {name}(…) once`")),
                );
            }
            // A task's `run` that's `once` is E0906 already.
            (Effect::Once, None) if !self.is_task_run(id) => {
                let span = effects.iter().find(|w| w.name == "once").map_or(f.span, |w| w.span);
                self.diagnostics.warn(
                    Diagnostic::warning(
                        Code::OnceNeverCommits,
                        format!("`{name}` is declared `once`, but commits nothing"),
                        span,
                        "declared `once` here",
                    )
                    .with_help("leave out `once` if calling it twice is harmless"),
                );
            }
            _ => {}
        }
    }

    /// A `once` action: a call to `callee`, a `once` sub, or a plain `@asm` when it's `None`. It
    /// needs a `commit` around it (E0410).
    fn action(&mut self, span: Span, callee: Option<FnId>) {
        self.first_action.get_or_insert(span);
        if let Some(acted) = &mut self.commit {
            *acted = true;
            return;
        }
        // Everything resolved while there's a frame is in an arm.
        if !self.frames.is_empty() {
            let label = match callee {
                Some(callee) => format!("`{}` is `once`", self.fn_name(callee)),
                None => "a plain `@asm` is `once`".to_string(),
            };
            self.commit_in_arm(span, &label);
            return;
        }
        if let Some(state) = self.in_requires {
            let what = match callee {
                Some(callee) => format!("calls `{}`, which is `once`", self.fn_name(callee)),
                None => "runs a plain `@asm`".to_string(),
            };
            self.action_in_requires(state, span, what);
            return;
        }
        let d = match callee {
            Some(callee) => {
                let name = self.fn_name(callee);
                Diagnostic::error(
                    Code::CommitMissing,
                    format!("`{name}` is `once`, so calling it takes `commit`"),
                    span,
                    "called without `commit`",
                )
                .with_secondary(self.fns[callee].span, "declared `once` here")
                .with_help(format!("write `commit {name}(…)`, or call it in a `commit {{ … }}` block"))
            }
            None => Diagnostic::error(
                Code::CommitMissing,
                "a plain `@asm` is `once`, so it takes `commit`",
                span,
                "run without `commit`",
            )
            .with_help("put it in a `commit { … }` block, or write `@asm(effect: repeatable)` if running it twice is harmless"),
        };
        self.error(d);
    }

    /// Runs `resolve` inside a `commit`: whether a `once` action was in it.
    fn in_commit(&mut self, resolve: impl FnOnce(&mut Self)) -> bool {
        let outer = self.commit.replace(false);
        resolve(self);
        let acted = std::mem::replace(&mut self.commit, outer).expect("set above");
        if let Some(outer) = &mut self.commit {
            *outer |= acted;
        }
        acted
    }

    /// E0424: an arm runs again from its start after a restart, so nothing in it may be `once`.
    fn commit_in_arm(&mut self, span: Span, label: &str) {
        self.error(
            Diagnostic::error(Code::CommitInArm, "an arm can't commit an action", span, label)
                .with_note("a restart while an arm runs runs it again from its start")
                .with_help("`goto` a state of your own, and commit the action there"),
        );
    }

    fn unneeded_commit(&mut self, span: Span, why: &str) {
        self.diagnostics.warn(
            Diagnostic::warning(Code::UnneededCommit, "`commit` isn't needed", span, why)
                .with_help("leave out `commit`: it's for `once` calls and plain `@asm`"),
        );
    }

    /// `commit f(…)`: the call, with permission for its action.
    fn resolve_commit_call(&mut self, scope: &Scope, callee: &ast::Path, args: &[ast::Arg], span: Span) -> ExprKind {
        let mut kind = None;
        let acted = self.in_commit(|cx| kind = Some(cx.resolve_call(scope, callee, args, span)));
        let kind = kind.expect("resolved above");
        if self.in_arm(scope) {
            self.commit_in_arm(span, "`commit` here");
            return ExprKind::Error(self.reported());
        }
        if let Some(state) = self.in_requires {
            self.action_in_requires(state, span, "commits".to_string());
            return ExprKind::Error(self.reported());
        }
        if !acted && !matches!(kind, ExprKind::Error(_)) {
            self.unneeded_commit(span, "this call is repeatable");
        }
        kind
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
            LocalKind::Bound => "bound by a pattern",
            LocalKind::Captured => "a caller's value, taken at its `goto`",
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
        } else if kind == LocalKind::Param && self.fns[scope.f].kind == FnKind::State {
            d = d.with_help("a state's parameters change only by `goto`; copy it into a `var` to work on it");
        }
        self.error(d);
        None
    }

    /// The module-level `var` `name` names where `scope` is, unless a local shadows it.
    fn global(&mut self, scope: &Scope, name: &ast::Ident) -> Option<GlobalId> {
        if self.is_local(scope, name) {
            return None;
        }
        let symbol = self.interner.intern(&name.name);
        match self.lookup(scope, symbol) {
            Some(Def::Global(global)) => Some(global),
            _ => None,
        }
    }

    fn is_local(&mut self, scope: &Scope, name: &ast::Ident) -> bool {
        let symbol = self.interner.intern(&name.name);
        self.names_local(scope, symbol)
    }

    /// Whether `symbol` names a local where `scope` is: one of its own, or in an arm, one of a
    /// caller's that it can capture.
    fn names_local(&self, scope: &Scope, symbol: Symbol) -> bool {
        let named = |s: &Scope| s.names.iter().any(|&(n, _)| n == symbol);
        named(scope) || (self.in_arm(scope) && self.frames.iter().any(|frame| named(&frame.caller)))
    }

    /// Whether `scope` is an arm's: everything resolved while there's a frame is in the innermost
    /// arm.
    fn in_arm(&self, scope: &Scope) -> bool {
        self.frames.last().is_some_and(|frame| frame.arm == scope.f)
    }

    fn lookup_local(&mut self, scope: &Scope, name: &ast::Ident) -> Result<LocalId, ErrorReported> {
        let symbol = self.interner.intern(&name.name);
        if let Some(&(_, local)) = scope.names.iter().rev().find(|(n, _)| *n == symbol) {
            return Ok(local);
        }
        if self.in_arm(scope)
            && let Some(local) = self.capture_name(self.frames.len() - 1, symbol)
        {
            return Ok(local);
        }
        Err(self.error(Diagnostic::error(
            Code::UnknownName,
            format!("unknown name `{}`", name.name),
            name.span,
            "not a parameter or a `let` in scope",
        )))
    }

    /// The caller's local named `symbol`, as a local of frame `k`'s arm: captured from the scope
    /// of the arm's `goto`, or through it from the frame outside.
    fn capture_name(&mut self, k: usize, symbol: Symbol) -> Option<LocalId> {
        let found = self.frames[k].caller.names.iter().rev().find(|(n, _)| *n == symbol);
        let local = match found {
            Some(&(_, local)) => local,
            None if k > 0 => self.capture_name(k - 1, symbol)?,
            None => return None,
        };
        Some(self.capture(k, local))
    }

    /// Parameter `p` of the arms' home state, as a local of frame `k`'s arm.
    fn capture_home(&mut self, k: usize, p: LocalId) -> LocalId {
        let local = if k == 0 { p } else { self.capture_home(k - 1, p) };
        self.capture(k, local)
    }

    /// `local`, of the caller of frame `k`'s arm, as a `Captured` local of the arm: made the first
    /// time the arm names it.
    fn capture(&mut self, k: usize, local: LocalId) -> LocalId {
        let Frame { arm, ref caller } = self.frames[k];
        let caller = caller.f;
        let captures = &self.fns[arm].arm.as_ref().expect("a frame is an arm's").captures;
        if let Some(&(l, _)) = captures.iter().find(|&&(_, c)| c == local) {
            return l;
        }
        let c = &self.fns[caller].locals[local];
        let captured = hir::Local {
            kind: LocalKind::Captured,
            ..*c
        };
        let l = self.fns[arm].locals.push(captured);
        self.fns[arm]
            .arm
            .as_mut()
            .expect("a frame is an arm's")
            .captures
            .push((l, local));
        l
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
                ast::ExprKind::Commit { callee, args } => self.resolve_commit_call(scope, callee, args, span),
                ast::ExprKind::Field { base, field } => ExprKind::FieldName {
                    base: Box::new(self.resolve_expr(scope, base)),
                    name: self.interner.intern(&field.name),
                    span: field.span,
                },
                ast::ExprKind::Record { ty, fields } => {
                    self.resolve_record(scope.module, ty, fields, &mut |r, e| r.resolve_expr(scope, e))
                }
                ast::ExprKind::Index { base, index } => ExprKind::Index {
                    base: Box::new(self.resolve_expr(scope, base)),
                    index: Box::new(self.resolve_expr(scope, index)),
                },
                ast::ExprKind::Vector(components) => self.resolve_vector(components, span, &mut |r, e| r.resolve_expr(scope, e)),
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
        // A job, a task or a program is a value, its handle: a local can shadow its name, as it
        // can `None`'s.
        let symbol = self.interner.intern(&path.name.name);
        if path.module.is_none() && !self.is_local(scope, &path.name) {
            match self.lookup(scope, symbol) {
                Some(Def::Job(job)) => return ExprKind::Job(job),
                Some(Def::Task(task)) => return ExprKind::Task(task),
                Some(Def::Program(program)) => return ExprKind::Program(program),
                _ => {}
            }
        }
        if path.module.is_none()
            && let Some(global) = self.global(scope, &path.name)
        {
            if let Some(state) = self.in_requires {
                let what = format!("reads `{}`, a module-level `var`", path.name.name);
                return ExprKind::Error(self.action_in_requires(state, path.span, what));
            }
            self.var_reads.entry(scope.f).or_insert((path.span, global));
            return ExprKind::Global(global);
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

    /// What `symbol`, written without a module, names where `scope` is: its block's states and
    /// subs shadow its module's.
    fn lookup(&self, scope: &Scope, symbol: Symbol) -> Option<Def> {
        let block = self.fns[scope.f]
            .owner
            .and_then(|owner| self.block_defs.get(&(owner, symbol)));
        block
            .map(|&f| Def::Fn(f))
            .or_else(|| self.defs.get(&(scope.module, symbol)).copied())
    }

    /// `path` as `Enum::Variant` or `$module::Enum::Variant`, or `None` if it's `a::b` and `a`
    /// doesn't name a type, so it may name a module.
    fn variant(&mut self, module: ModuleId, path: &ast::Path) -> Option<Result<(EnumId, VariantIdx), ErrorReported>> {
        let ty_name = path.module.as_ref()?;
        let id = match &path.enum_module {
            None => match self.defs.get(&(module, self.interner.intern(&ty_name.name)))? {
                &Def::Type(id) => id,
                _ => return None,
            },
            // `$module::Enum::Variant` can only be a variant.
            Some(m) => {
                let other = match self.named_module(m) {
                    Ok(other) => other,
                    Err(reported) => return Some(Err(reported)),
                };
                let d = match self.defs.get(&(other, self.interner.intern(&ty_name.name))) {
                    Some(&Def::Type(id)) => return self.variant_of(id, ty_name, path),
                    Some(_) => Diagnostic::error(
                        Code::UnknownVariant,
                        format!("`{}::{}` isn't an enum, so it has no variants", m.name, ty_name.name),
                        ty_name.span,
                        "not a type",
                    ),
                    None => Diagnostic::error(
                        Code::UnknownType,
                        format!("unknown type `{}::{}`", m.name, ty_name.name),
                        ty_name.span,
                        "not declared in that module",
                    ),
                };
                return Some(Err(self.error(d)));
            }
        };
        self.variant_of(id, ty_name, path)
    }

    /// `path`'s last part as a variant of the type `id`, which `ty_name` names.
    fn variant_of(
        &mut self,
        id: TypeDefId,
        ty_name: &ast::Ident,
        path: &ast::Path,
    ) -> Option<Result<(EnumId, VariantIdx), ErrorReported>> {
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
        // `$clock` is the runtime's, not a module of moonshot: runtime/interface.moon declares
        // what it has.
        if let Some(m) = &path.module
            && m.name == "$clock"
            && let Some(call) = interface().named(Some(&m.name), &path.name.name)
        {
            let intrinsic = match call.symbol {
                runtime::Symbol::Clocknow => Intrinsic::Now,
                s => unreachable!("{s} is in `$clock` but isn't an intrinsic"),
            };
            return self.intrinsic(scope, intrinsic, args, span);
        }
        // So is `$core`: its intrinsics make requests the caller's next save applies.
        if path.module.as_ref().is_some_and(|m| m.name == "$core") {
            let intrinsic = match path.name.name.as_str() {
                "start" => Some(Intrinsic::Request(Request::Start)),
                "stop" => Some(Intrinsic::Request(Request::Stop)),
                "disarm" => Some(Intrinsic::Request(Request::Disarm)),
                "select" => Some(Intrinsic::Request(Request::Select)),
                "arm" => Some(Intrinsic::Arm),
                _ => None,
            };
            if let Some(intrinsic) = intrinsic {
                return self.intrinsic(scope, intrinsic, args, span);
            }
        }
        if path.module.as_ref().is_some_and(|m| m.name == "$task")
            && path.name.name == "schedule_at"
            && let Some(reported) = self.schedule_periodic(scope, args)
        {
            self.resolve_args_for_errors(scope, args);
            return ExprKind::Error(reported);
        }
        let module = match &path.module {
            None => scope.module,
            Some(m) => match self.named_module(m) {
                Ok(module) => module,
                Err(reported) => return ExprKind::Error(reported),
            },
        };

        let symbol = self.interner.intern(&path.name.name);
        let def = match path.module {
            None => self.lookup(scope, symbol),
            Some(_) => self.defs.get(&(module, symbol)).copied(),
        };
        let Some(Def::Fn(callee)) = def else {
            let intrinsic = match (path.module.as_ref().map(|m| m.name.as_str()), path.name.name.as_str()) {
                (None, "abs") => Some(Intrinsic::Abs),
                (None, "unit") => Some(Intrinsic::Unit),
                (None, "sin") => Some(Intrinsic::Trig(UnOp::Sin)),
                (None, "cos") => Some(Intrinsic::Trig(UnOp::Cos)),
                (None, "transpose") => Some(Intrinsic::Transpose),
                (None, "dot") => Some(Intrinsic::VecProduct(VecProduct::Dot)),
                (None, "cross") => Some(Intrinsic::VecProduct(VecProduct::Cross)),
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
        if self.task_runs.contains(&callee) {
            let reported = self.error(
                Diagnostic::error(
                    Code::TaskRun,
                    "a task's `run` is called by nothing but its timer",
                    path.name.span,
                    "a call to `run`",
                )
                .with_secondary(defined, "the task's `run` is defined here")
                .with_help("move what both need into a sub that each calls"),
            );
            self.resolve_args_for_errors(scope, args);
            return ExprKind::Error(reported);
        }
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
        let (matched, reported) = self.match_args(scope, &callee_name, Some(defined), &names, args, Some(span));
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
            None => {
                if self.fns[callee].effect == Effect::Once {
                    self.action(span, Some(callee));
                }
                match self.in_requires {
                    Some(state) => self.requires_calls.push((state, callee, span)),
                    None => self.calls.entry(scope.f).or_default().push(callee),
                }
                ExprKind::Call { callee, args }
            }
        }
    }

    /// `goto S(args)`: from a state, to a state of the entry module, with its parameters given as
    /// in a call. `goto S(a: x, ..)` keeps the parameters it doesn't name, so only a state can
    /// write it of itself. `goto wait(for: d)` and `goto wait_until(time: t)` enter the runtime
    /// library's waits (proposal state-exits, 8). `None` once an error is reported.
    #[expect(clippy::too_many_arguments, reason = "the parts of one `goto`")]
    fn resolve_goto(
        &mut self,
        scope: &Scope,
        path: &ast::Path,
        args: &[ast::Arg],
        rest: Option<Span>,
        else_: Option<&ast::Block>,
        then: Option<&ast::Then>,
        span: Span,
    ) -> Option<StmtKind> {
        let mut reported = None;
        let else_span = else_.map(|block| block.span);
        let else_ = else_.map(|block| self.resolve_block(&mut scope.clone(), block));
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
        // A library module's state, as `$program::select`, or one in scope.
        let def = match &path.module {
            None => self.lookup(scope, symbol),
            Some(m) => {
                let module = self.named.get(&self.interner.intern(&m.name)).copied();
                module.and_then(|module| self.defs.get(&(module, symbol)).copied())
            }
        };
        // The runtime's states are in scope everywhere: a program can't define its own by the names.
        let runtime = RuntimeState::from_name(&path.name.name);
        if let (None, Some(runtime)) = (&path.module, runtime) {
            return self.resolve_runtime_goto(scope, runtime, args, rest, else_span, then, span);
        }
        if path.module.as_ref().is_some_and(|m| m.name == "$tests")
            && let Some(test) = TestState::from_name(&path.name.name)
        {
            return self.resolve_test_goto(scope, test, args, rest, else_span, then, span);
        }
        let waits = Wait::from_name(&path.name.name).filter(|_| path.module.is_none());
        let state = match (waits, &path.module, def) {
            (Some(wait), ..) => self.wait_state(wait),
            (None, _, Some(Def::Fn(f))) if self.fns[f].kind == FnKind::State => f,
            (None, _, Some(Def::Fn(f))) => {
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
        // A wait's definition is the runtime library's, which a note couldn't show.
        let defined = waits.is_none().then_some(self.fns[state].span);
        let names: Vec<Symbol> = match waits {
            // `wait`'s parameter is its due time, and the `goto` gives how long until it.
            Some(Wait::For) => vec![self.interner.intern("for")],
            _ => {
                let f = &self.fns[state];
                f.params().map(|p| f.locals[p].name).collect()
            }
        };
        let (matched, unmatched) = self.match_args(scope, &name, defined, &names, args, rest.is_none().then_some(span));
        reported = reported.or(unmatched);
        let mut args: Vec<Arg> = matched
            .into_iter()
            .map(|(param, arg)| {
                let value = self.resolve_expr(scope, &arg.value);
                Arg {
                    param: ParamIdx::new(param),
                    value: match waits {
                        Some(Wait::For) => due(arg, value),
                        _ => value,
                    },
                }
            })
            .collect();
        let home = self.fns[scope.f].arm.as_ref().map_or(scope.f, |arm| arm.home);
        if let Some(rest) = rest {
            if state == home {
                // The parameters left out keep their values: each is given as itself, or in an
                // arm, as the value taken at the `goto` (proposal state-exits, 5.2).
                let left_out: Vec<(usize, LocalId)> = self.fns[state]
                    .params()
                    .enumerate()
                    .filter(|&(i, _)| !args.iter().any(|a| a.param.index() == i))
                    .collect();
                for (i, p) in left_out {
                    let local = match self.frames.len() {
                        _ if state == scope.f => p,
                        0 => unreachable!("only an arm has another home"),
                        n => self.capture_home(n - 1, p),
                    };
                    args.push(Arg {
                        param: ParamIdx::new(i),
                        value: Expr {
                            kind: ExprKind::Local(local),
                            ty: self.fns[scope.f].locals[local].ty,
                            span: rest,
                        },
                    });
                }
            } else {
                let here = self.fn_name(scope.f);
                reported = Some(
                    self.error(
                        Diagnostic::error(
                            Code::GotoRestOtherState,
                            format!("`..` keeps the parameters of `{here}`, and this goes to `{name}`"),
                            rest,
                            "only in a `goto` to the same state",
                        )
                        .with_note("`goto S(a: x, ..)` changes some of a state's parameters and keeps the rest")
                        .with_help(format!("give every parameter of `{name}`")),
                    ),
                );
            }
        }
        if let Some(else_span) = else_span.filter(|_| self.fns[state].requires.is_empty()) {
            reported = Some(
                self.error(
                    Diagnostic::error(
                        Code::GotoElseNoRequires,
                        format!("`{name}` has no `requires`, so this `else` never runs"),
                        else_span,
                        "nothing to check",
                    )
                    .with_secondary(self.fns[state].span, "declared here, with no `requires`")
                    .with_help("leave out the `else`"),
                ),
            );
        }
        let then = self.resolve_then(scope, state, then, span);
        let then = match (then, reported) {
            (Ok(then), None) => then,
            _ => return None,
        };
        Some(StmtKind::Goto {
            state,
            args,
            else_,
            then,
        })
    }

    /// What a `goto` into `state` says about its exits (proposal state-exits, 4). Its arms are
    /// made states and resolved here, each in a scope that can capture the caller's names.
    fn resolve_then(
        &mut self,
        scope: &Scope,
        state: FnId,
        then: Option<&ast::Then>,
        span: Span,
    ) -> Result<hir::Then, ErrorReported> {
        let name = self.fn_name(state);
        let target = &self.fns[state];
        let declared = target.exits.iter().next().map_or(target.span, |e| e.span);
        let exits: Vec<(Symbol, usize)> = target.exits.iter().map(|e| (e.name, e.values.len())).collect();
        let Some(then) = then else {
            if exits.is_empty() {
                return Ok(hir::Then::None);
            }
            // A state with exits that goes to itself keeps them pending, and so does an arm that
            // goes back to its home: it hands the return it took on (proposal, 6).
            if state == scope.f {
                return Ok(hir::Then::Pass);
            }
            if self.in_arm(scope) && self.fns[scope.f].arm.as_ref().is_some_and(|arm| arm.home == state) {
                for frame in &self.frames {
                    self.fns[frame.arm].arm.as_mut().expect("a frame is an arm's").keeps_return = true;
                }
                return Ok(hir::Then::Pass);
            }
            let list: Vec<String> = exits.iter().map(|&(e, _)| format!("`{}`", self.interner.get(e))).collect();
            return Err(self.error(
                Diagnostic::error(
                    Code::ThenMissing,
                    format!("`{name}` has exits, so this `goto` must say what happens on each"),
                    span,
                    "no `then`",
                )
                .with_secondary(declared, "exits declared here")
                .with_help(format!("add `then {{ … }}` with an arm for each of {}", list.join(", "))),
            ));
        };
        if exits.is_empty() {
            let at = match then {
                ast::Then::Arms(_, at) => *at,
                ast::Then::Goto(stmt) => stmt.span,
            };
            return Err(self.error(
                Diagnostic::error(
                    Code::ThenMissing,
                    format!("`{name}` has no exits, so this `then` never runs"),
                    at,
                    "nothing to handle",
                )
                .with_secondary(declared, "declared here, with no `exits`")
                .with_help("leave out the `then`"),
            ));
        }
        let mut by_exit: Vec<Option<WrittenArm>> = (0..exits.len()).map(|_| None).collect();
        let mut reported = None;
        match then {
            ast::Then::Goto(stmt) => {
                if exits.len() != 1 || exits[0].1 != 0 {
                    return Err(self.error(
                        Diagnostic::error(
                            Code::ShortThen,
                            format!("`then goto …` stands for the one arm of a state with one exit, with no values, and `{name}` has more"),
                            stmt.span,
                            "which exit is this for?",
                        )
                        .with_secondary(declared, "exits declared here")
                        .with_help("write `then { exit => { … } }`, with an arm for each exit"),
                    ));
                }
                by_exit[0] = Some((Vec::new(), ArmBody::Stmt(stmt), stmt.span));
            }
            ast::Then::Arms(arms, at) => {
                for arm in arms {
                    let symbol = self.interner.intern(&arm.exit.name);
                    let Some(i) = exits.iter().position(|&(e, _)| e == symbol) else {
                        reported = Some(
                            self.error(
                                Diagnostic::error(
                                    Code::ArmsNotExhaustive,
                                    format!("`{name}` has no exit `{}`", arm.exit.name),
                                    arm.exit.span,
                                    "no such exit",
                                )
                                .with_secondary(declared, "exits declared here"),
                            ),
                        );
                        continue;
                    };
                    if let Some((_, _, first)) = &by_exit[i] {
                        let first = *first;
                        reported = Some(
                            self.error(
                                Diagnostic::error(
                                    Code::ArmsNotExhaustive,
                                    format!("exit `{}` is handled twice", arm.exit.name),
                                    arm.exit.span,
                                    "handled again here",
                                )
                                .with_secondary(first, "first handled here"),
                            ),
                        );
                        continue;
                    }
                    let values = exits[i].1;
                    let binds = match &arm.binds {
                        ast::ArmBinds::Ignore(_) => vec![None; values],
                        ast::ArmBinds::Each(binds) if binds.len() == values => binds.iter().map(Option::as_ref).collect(),
                        ast::ArmBinds::Each(binds) => {
                            let s = if values == 1 { "" } else { "s" };
                            reported = Some(
                                self.error(
                                    Diagnostic::error(
                                        Code::ArmsNotExhaustive,
                                        format!(
                                            "exit `{}` has {values} value{s}, and this arm binds {}",
                                            arm.exit.name,
                                            binds.len()
                                        ),
                                        arm.exit.span,
                                        "a name or `_` for each value",
                                    )
                                    .with_secondary(declared, "exits declared here")
                                    .with_help(format!("write `{}(..)` to ignore all of them", arm.exit.name)),
                                ),
                            );
                            continue;
                        }
                    };
                    by_exit[i] = Some((binds, ArmBody::Block(&arm.body), arm.span));
                }
                let missing: Vec<String> = by_exit
                    .iter()
                    .zip(&exits)
                    .filter(|(arm, _)| arm.is_none())
                    .map(|(_, &(e, _))| format!("`{}`", self.interner.get(e)))
                    .collect();
                if reported.is_none() && !missing.is_empty() {
                    let s = if missing.len() == 1 { "" } else { "s" };
                    reported = Some(
                        self.error(
                            Diagnostic::error(
                                Code::ArmsNotExhaustive,
                                format!("this `then` doesn't handle exit{s} {} of `{name}`", missing.join(", ")),
                                *at,
                                "an arm for each exit",
                            )
                            .with_secondary(declared, "exits declared here")
                            .with_note("an arm says what runs once the state takes that exit"),
                        ),
                    );
                }
            }
        }
        if let Some(reported) = reported {
            return Err(reported);
        }
        let next = self.sites.entry(state).or_default();
        let site = hir::SiteIdx::new(*next as usize);
        *next += 1;
        let arms = by_exit
            .into_iter()
            .enumerate()
            .map(|(i, arm)| {
                let (binds, body, at) = arm.expect("every exit has an arm");
                self.resolve_arm(scope, (state, site, span), hir::ExitIdx::new(i), &binds, body, at)
            })
            .collect();
        Ok(hir::Then::Arms { site, arms })
    }

    /// An arm, made a state of its own named `caller.then.exit` (proposal state-exits, 5): its
    /// parameters are the exit's values, `binds` naming them, and it captures what else it reads
    /// from `scope`.
    fn resolve_arm(
        &mut self,
        scope: &Scope,
        (target, site, goto): (FnId, hir::SiteIdx, Span),
        exit: hir::ExitIdx,
        binds: &[Option<&ast::Ident>],
        body: ArmBody,
        span: Span,
    ) -> FnId {
        let caller = scope.f;
        let home = self.fns[caller].arm.as_ref().map_or(caller, |arm| arm.home);
        let def = &self.fns[target].exits[exit];
        let base = format!("{}.then.{}", self.fn_name(caller), self.interner.get(def.name));
        let values: Vec<(TyId, Span)> = def.values.iter().map(|v| (v.ty, v.span)).collect();
        // A second `goto … then` in one state, to the same exit name, has its arms named apart.
        let count = self.arm_names.entry((scope.module, base.clone())).or_default();
        *count += 1;
        let name = match *count {
            1 => base,
            n => format!("{}.then{n}.{}", self.fn_name(caller), self.interner.get(def.name)),
        };
        let underscore = self.interner.intern("_");
        let mut names = Vec::new();
        let mut locals = IndexVec::new();
        for (&(ty, value_span), bind) in values.iter().zip(binds.iter().copied().chain(std::iter::repeat(None))) {
            let (symbol, at) = match bind {
                Some(ident) => (self.interner.intern(&ident.name), ident.span),
                None => (underscore, value_span),
            };
            let local = locals.push(hir::Local {
                name: symbol,
                ty,
                kind: LocalKind::Param,
                span: at,
            });
            if bind.is_some() {
                names.push((symbol, local));
            }
        }
        let end = match body {
            ArmBody::Block(block) => Span::new(block.span.file, block.span.hi.saturating_sub(1), block.span.hi),
            ArmBody::Stmt(stmt) => Span::new(stmt.span.file, stmt.span.hi, stmt.span.hi),
        };
        let id = self.fns.push(Function {
            kind: FnKind::State,
            module: scope.module,
            name: self.interner.intern(&name),
            param_count: to_u32(values.len()),
            effect: Effect::Repeatable,
            ret: TyId::UNIT,
            requires: Vec::new(),
            exits: IndexVec::new(),
            arm: Some(hir::ArmOf {
                caller,
                home,
                target,
                site,
                goto,
                exit,
                captures: Vec::new(),
                keeps_return: false,
            }),
            wait: None,
            budget: None,
            owner: self.fns[caller].owner,
            locals,
            body: hir::Block { stmts: Vec::new(), end },
            span,
        });
        self.frames.push(Frame {
            arm: id,
            caller: scope.clone(),
        });
        // An arm commits nothing (E0424), whatever is around its `goto`.
        let commit = self.commit.take();
        let mut arm_scope = Scope {
            module: scope.module,
            f: id,
            names,
        };
        let body = match body {
            ArmBody::Block(block) => self.resolve_block(&mut arm_scope, block),
            ArmBody::Stmt(stmt) => {
                let mut stmts = Vec::new();
                self.resolve_stmts(&mut arm_scope, std::slice::from_ref(stmt), &mut stmts);
                hir::Block { stmts, end }
            }
        };
        self.commit = commit;
        self.frames.pop();
        self.fns[id].body = body;
        id
    }

    /// `exit name(values)`: only in a state that declares the exit, with each value given once,
    /// as in a call. In an arm it's an exit of the arm's home, which then keeps the home's
    /// pending return, as a `goto` back to the home does.
    fn resolve_exit(&mut self, scope: &Scope, name: &ast::Ident, args: &[ast::Arg], span: Span) -> Option<StmtKind> {
        let symbol = self.interner.intern(&name.name);
        let home = self.fns[scope.f].home(scope.f);
        let f = &self.fns[home];
        let exit = f.exits.iter().position(|e| e.name == symbol);
        let Some(exit) = exit else {
            let here = self.fn_name(home);
            let why = match f.kind {
                FnKind::Sub => format!("`{here}` is a sub, and only a state has exits"),
                FnKind::State if f.exits.is_empty() => format!("`{here}` declares no exits"),
                FnKind::State => format!("`{here}` has no exit `{}`", name.name),
            };
            let mut diagnostic = Diagnostic::error(Code::UndeclaredExit, why, name.span, "not an exit of this state")
                .with_secondary(f.span, "declared here")
                .with_help(format!("declare it in the state's header: `exits {{ {}, }}`", name.name));
            if home != scope.f {
                diagnostic = diagnostic.with_note(format!(
                    "an `exit` in an arm is an exit of `{here}`, the state it's written in"
                ));
            }
            self.resolve_args_for_errors(scope, args);
            self.error(diagnostic);
            return None;
        };
        if home != scope.f {
            for frame in &self.frames {
                self.fns[frame.arm].arm.as_mut().expect("a frame is an arm's").keeps_return = true;
            }
        }
        let f = &self.fns[home];
        let exit = hir::ExitIdx::new(exit);
        let def = &f.exits[exit];
        let defined = def.span;
        let names: Vec<Symbol> = def.values.iter().map(|v| v.name).collect();
        let (matched, reported) = self.match_args(scope, &name.name, Some(defined), &names, args, Some(span));
        let args = matched
            .into_iter()
            .map(|(value, arg)| Arg {
                param: ParamIdx::new(value),
                value: self.resolve_expr(scope, &arg.value),
            })
            .collect();
        reported.is_none().then_some(StmtKind::Exit { exit, args })
    }

    /// `goto abort(alarm: code)` or `goto restart(alarm: code)`, into a state the runtime
    /// provides (semantics 6.6). Its one parameter is an alarm code, as `alarm`'s is.
    #[expect(clippy::too_many_arguments, reason = "the parts of one `goto`")]
    fn resolve_runtime_goto(
        &mut self,
        scope: &Scope,
        state: RuntimeState,
        args: &[ast::Arg],
        rest: Option<Span>,
        else_span: Option<Span>,
        then: Option<&ast::Then>,
        span: Span,
    ) -> Option<StmtKind> {
        let name = state.name();
        let params = [self.interner.intern("alarm")];
        let (matched, unmatched) = self.match_args(scope, name, None, &params, args, Some(span));
        let alarm = match matched.first() {
            Some((_, arg)) => self.alarm_code(scope, &arg.value).ok(),
            None => None,
        };
        let extra = self.nothing_after_end(scope, name, &format!("goto {name}(alarm: code)"), rest, else_span, then);
        match (alarm, unmatched.or(extra)) {
            (Some(alarm), None) => Some(StmtKind::GotoRuntime { state, alarm }),
            _ => None,
        }
    }

    /// `goto $tests::pass` or `goto $tests::fail(code: n)`, the states a test ends in (proposal
    /// state-exits, 9). `n` is a constant from 1 up, so that the harness says which `fail` it was.
    #[expect(clippy::too_many_arguments, reason = "the parts of one `goto`")]
    fn resolve_test_goto(
        &mut self,
        scope: &Scope,
        test: TestState,
        args: &[ast::Arg],
        rest: Option<Span>,
        else_span: Option<Span>,
        then: Option<&ast::Then>,
        span: Span,
    ) -> Option<StmtKind> {
        let name = test.name();
        let params: Vec<Symbol> = test.params().iter().map(|p| self.interner.intern(p)).collect();
        let (matched, unmatched) = self.match_args(scope, name, None, &params, args, Some(span));
        let end = match test {
            TestState::Pass => Some(TestEnd::Pass),
            TestState::Fail => matched.first().and_then(|(_, arg)| {
                let code = self
                    .constant(
                        &arg.value,
                        "a test's fail code",
                        "the compiler checks each code is one a run can report",
                    )
                    .ok()?;
                match u16::try_from(code).ok().filter(|c| (1..=TestEnd::MAX_CODE).contains(c)) {
                    Some(code) => Some(TestEnd::Fail { code }),
                    None => {
                        self.error(Diagnostic::error(
                            Code::LiteralOutOfRange,
                            format!("`{code}` isn't a fail code"),
                            arg.value.span,
                            format!("a fail code is 1 to {}", TestEnd::MAX_CODE),
                        ));
                        None
                    }
                }
            }),
        };
        let extra = self.nothing_after_end(scope, name, test.written(), rest, else_span, then);
        match (end, unmatched.or(extra)) {
            (Some(end), None) => Some(StmtKind::GotoTest(end)),
            _ => None,
        }
    }

    /// The errors in what a `goto` into a state that ends things can't have: `..`, for it isn't
    /// the state the goto is in; `else`, for it has no `requires`; and `then`, for it has no
    /// exits. `written` is how the goto is written without them.
    fn nothing_after_end(
        &mut self,
        scope: &Scope,
        name: &str,
        written: &str,
        rest: Option<Span>,
        else_span: Option<Span>,
        then: Option<&ast::Then>,
    ) -> Option<ErrorReported> {
        let mut reported = None;
        if let Some(rest) = rest {
            let here = self.fn_name(scope.f);
            reported = Some(
                self.error(
                    Diagnostic::error(
                        Code::GotoRestOtherState,
                        format!("`..` keeps the parameters of `{here}`, and this goes to `{name}`"),
                        rest,
                        "only in a `goto` to the same state",
                    )
                    .with_help(format!("leave out the `..`: `{written}`")),
                ),
            );
        }
        if let Some(else_span) = else_span {
            reported = Some(
                self.error(
                    Diagnostic::error(
                        Code::GotoElseNoRequires,
                        format!("`{name}` has no `requires`, so this `else` never runs"),
                        else_span,
                        "nothing to check",
                    )
                    .with_help("leave out the `else`"),
                ),
            );
        }
        if let Some(then) = then {
            let at = match then {
                ast::Then::Arms(_, at) => *at,
                ast::Then::Goto(stmt) => stmt.span,
            };
            reported = Some(
                self.error(
                    Diagnostic::error(
                        Code::ThenMissing,
                        format!("`{name}` has no exits, so this `then` never runs"),
                        at,
                        "nothing to handle",
                    )
                    .with_help("leave out the `then`"),
                ),
            );
        }
        reported
    }

    /// The arguments of a call that failed before them, resolved only for the errors in them.
    fn resolve_args_for_errors(&mut self, scope: &Scope, args: &[ast::Arg]) {
        for arg in args {
            self.resolve_expr(scope, &arg.value);
        }
    }

    /// `[x, y, z]`: a `vec` has exactly three components, each resolved by `value`.
    fn resolve_vector(
        &mut self,
        components: &[ast::Expr],
        span: Span,
        value: &mut impl FnMut(&mut Self, &ast::Expr) -> Expr,
    ) -> ExprKind {
        let resolved: Vec<Expr> = components.iter().map(|c| value(self, c)).collect();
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

    /// `R { f: e, … }`: every field of the record type `R`, each once, in any order, each value
    /// resolved by `value`. The values are resolved whatever is wrong with the fields, for the
    /// errors in them.
    fn resolve_record(
        &mut self,
        module: ModuleId,
        name: &ast::Ident,
        inits: &[ast::FieldInit],
        value: &mut impl FnMut(&mut Self, &ast::Expr) -> Expr,
    ) -> ExprKind {
        let ty = self.resolve_type(
            module,
            &ast::TypeRef {
                module: None,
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
                value(self, &init.value);
            }
            return ExprKind::Error(self.reported());
        };
        let field_count = self.types.record_def(of).fields.len();
        let mut given: IndexVec<FieldIdx, Option<Span>> = (0..field_count).map(|_| None).collect();
        let mut fields = Vec::with_capacity(inits.len());
        let mut reported = None;
        for init in inits {
            let value = value(self, &init.value);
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
    /// `whole` is the call, where a parameter with no argument is an error, or `None` when
    /// parameters may go without one (`goto S(a: x, ..)`).
    fn match_args<'e>(
        &mut self,
        scope: &Scope,
        callee: &str,
        defined: Option<Span>,
        params: &[Symbol],
        args: &'e [ast::Arg],
        whole: Option<Span>,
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
        if let Some(span) = whole
            && !missing.is_empty()
        {
            let (s, list) = if missing.len() == 1 {
                ("", missing[0].clone())
            } else {
                ("s", missing.join(", "))
            };
            let mut d = Diagnostic::error(
                Code::MissingArgument,
                format!("call to `{callee}` is missing parameter{s} {list}"),
                span,
                format!("missing {list}"),
            );
            if self.bare_gotos.contains(&span) {
                let written: Vec<String> = missing.iter().map(|p| format!("{}: …", p.trim_matches('`'))).collect();
                d = d.with_help(format!(
                    "`goto {callee}` with no parentheses gives no arguments: write them, `goto {callee}({})`",
                    written.join(", ")
                ));
            }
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
            Intrinsic::Unit => match self.only_arg(scope, "unit", "v", args, span) {
                Ok(operand) => ExprKind::Unary {
                    op: UnOp::Unit,
                    operand: Box::new(operand),
                },
                Err(reported) => ExprKind::Error(reported),
            },
            Intrinsic::Trig(op) => match self.only_arg(scope, op.symbol(), "x", args, span) {
                Ok(operand) => ExprKind::Unary {
                    op,
                    operand: Box::new(operand),
                },
                Err(reported) => ExprKind::Error(reported),
            },
            Intrinsic::Transpose => match self.only_arg(scope, "transpose", "m", args, span) {
                Ok(operand) => ExprKind::Unary {
                    op: UnOp::Transpose,
                    operand: Box::new(operand),
                },
                Err(reported) => ExprKind::Error(reported),
            },
            Intrinsic::VecProduct(op) => {
                let name = op.name();
                let wrong = match args {
                    [
                        ast::Arg {
                            name: None, value: a, ..
                        },
                        ast::Arg {
                            name: None, value: b, ..
                        },
                    ] => {
                        let lhs = Box::new(self.resolve_expr(scope, a));
                        let rhs = Box::new(self.resolve_expr(scope, b));
                        return ExprKind::VecProduct { op, lhs, rhs };
                    }
                    [_, _] => {
                        let param = args.iter().find_map(|a| a.name.as_ref()).expect("one is named");
                        Diagnostic::error(
                            Code::UnknownArgument,
                            format!("`{name}` has no parameter `{}`", param.name),
                            param.span,
                            format!("write `{name}(a, b)`, with no names"),
                        )
                    }
                    _ => Diagnostic::error(
                        Code::MissingArgument,
                        format!("`{name}` takes two arguments, but this gives it {}", args.len()),
                        span,
                        format!("expected `{name}(a, b)`"),
                    ),
                };
                self.resolve_args_for_errors(scope, args);
                ExprKind::Error(self.error(wrong))
            }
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
            Intrinsic::Request(request) => {
                let handle = match request.handle() {
                    TyId::TASK => "T",
                    TyId::PROGRAM => "P",
                    _ => "J",
                };
                match self.only_arg(scope, request.written(), handle, args, span) {
                    Ok(_) if let Some(state) = self.in_requires => {
                        ExprKind::Error(self.action_in_requires(state, span, "makes a request".to_string()))
                    }
                    Ok(target) => {
                        self.requests.entry(scope.f).or_insert(span);
                        ExprKind::Request {
                            request,
                            target: Box::new(target),
                        }
                    }
                    Err(reported) => ExprKind::Error(reported),
                }
            }
            Intrinsic::Arm => {
                let params = [self.interner.intern("at")];
                let (task, named) = self.first_and_named(scope, "$core::arm", "$core::arm(T, at: t)", &params, args, span);
                let at = named[0].map(|a| self.resolve_expr(scope, &a.value));
                match (task, at) {
                    (Ok(_), Some(_)) if let Some(state) = self.in_requires => {
                        ExprKind::Error(self.action_in_requires(state, span, "makes a request".to_string()))
                    }
                    (Ok(task), Some(at)) => {
                        self.requests.entry(scope.f).or_insert(span);
                        ExprKind::Arm {
                            task: Box::new(task),
                            at: Box::new(at),
                        }
                    }
                    (Err(reported), _) => ExprKind::Error(reported),
                    (Ok(_), None) => unreachable!("a missing argument is reported"),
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
                let (matched, reported) = self.match_args(scope, "set_raw", None, &params, args, Some(span));
                let arg = |i: usize| matched.iter().find(|(p, _)| *p == i).map(|&(_, a)| a);
                let (slot_arg, value_arg) = (arg(0), arg(1));
                let slot = slot_arg.map(|a| self.constant(&a.value, "a test word's slot", "the compiler picks the word"));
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

    /// E0908, for a `$task::schedule_at` whose first argument names a task with `every`: the
    /// scheduler re-arms a periodic task itself, so a second arming would move its grid.
    fn schedule_periodic(&mut self, scope: &Scope, args: &[ast::Arg]) -> Option<ErrorReported> {
        let arg = args.first()?;
        let ast::ExprKind::Name(path) = &arg.value.kind else {
            return None;
        };
        let symbol = self.interner.intern(&path.name.name);
        if path.module.is_some() || self.is_local(scope, &path.name) {
            return None;
        }
        let Some(Def::Task(task)) = self.lookup(scope, symbol) else {
            return None;
        };
        let decl = &self.tasks[task];
        let every = decl
            .header
            .iter()
            .find(|a| a.name.as_ref().is_some_and(|n| n.name == "every"))?;
        let (name, every) = (decl.name.name.clone(), every.span);
        Some(
            self.error(
                Diagnostic::error(
                    Code::ScheduleAtPeriodic,
                    format!("`{name}` is periodic, so the scheduler arms it itself"),
                    arg.value.span,
                    "a task with `every`",
                )
                .with_secondary(every, "its period")
                .with_note("arming it here would move its grid")
                .with_help("arm a periodic task to start it, with `$core::arm(T, at: $clock::now())`, and disarm it to stop it"),
            ),
        )
    }

    /// The one unnamed argument of the intrinsic `name`, resolved: `name(x)`, with `x` its
    /// argument's name in the message.
    fn only_arg(&mut self, scope: &Scope, name: &str, x: &str, args: &[ast::Arg], span: Span) -> Result<Expr, ErrorReported> {
        self.only_arg_by(name, x, args, span, &mut |r, e| r.resolve_expr(scope, e))
    }

    /// As [`Self::only_arg`], with an argument resolved by `value`. When there isn't one
    /// unnamed argument, every argument is resolved, to report what's wrong in it too.
    fn only_arg_by(
        &mut self,
        name: &str,
        x: &str,
        args: &[ast::Arg],
        span: Span,
        value: &mut impl FnMut(&mut Self, &ast::Expr) -> Expr,
    ) -> Result<Expr, ErrorReported> {
        let wrong = match args {
            [
                ast::Arg {
                    name: None, value: arg, ..
                },
            ] => return Ok(value(self, arg)),
            [ast::Arg { name: Some(param), .. }] => Diagnostic::error(
                Code::UnknownArgument,
                format!("`{name}` has no parameter `{}`", param.name),
                param.span,
                format!("write `{name}({x})`, with no name"),
            ),
            _ => Diagnostic::error(
                Code::MissingArgument,
                format!("`{name}` takes one argument, but this gives it {}", args.len()),
                span,
                format!("expected `{name}({x})`"),
            ),
        };
        for arg in args {
            value(self, &arg.value);
        }
        Err(self.error(wrong))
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
        let (matched, reported) = self.match_args(scope, name, None, params, rest, Some(span));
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
    /// failing (semantics 3.2). `saturate` applies to `+`, `-`, `/` and `as`, and to `*`, whose
    /// product saturates into its place; `wrap` to `+` and `-`, which are the operations that wrap
    /// in ones' complement.
    fn handle_overflow(&mut self, mut e: Expr, mode: ArithMode) -> ExprKind {
        let name = mode.intrinsic().expect("saturate or wrap");
        // A product can't fail, but converting it into its place can: that saturates.
        if mode == ArithMode::Saturate && matches!(e.kind, ExprKind::Mul { .. }) {
            return ExprKind::SaturateProduct(Box::new(e));
        }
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
            _ => ("saturate", "a `+`, `-`, `*`, `/` or `as`"),
        };
        let outermost = match &e.kind {
            ExprKind::Div {
                guard: Guard::Checked, ..
            }
            | ExprKind::As {
                guard: Guard::Checked, ..
            } => "this can saturate, but not wrap",
            ExprKind::Binary { .. } | ExprKind::Div { .. } | ExprKind::As { .. } => "this already saturates or wraps",
            ExprKind::VecProduct { .. } => "`dot` and `cross` can fail, but don't saturate",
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

/// The states a test program ends in, `$tests::pass` and `$tests::fail` (proposal state-exits,
/// 9). They come from `$tests`, as its subs do, but aren't written in it: each records how the
/// test ended, then ends the program as `done` does.
#[derive(Debug, Clone, Copy)]
enum TestState {
    Pass,
    Fail,
}

impl TestState {
    fn from_name(name: &str) -> Option<Self> {
        match name {
            "pass" => Some(TestState::Pass),
            "fail" => Some(TestState::Fail),
            _ => None,
        }
    }

    const fn name(self) -> &'static str {
        match self {
            TestState::Pass => "$tests::pass",
            TestState::Fail => "$tests::fail",
        }
    }

    const fn params(self) -> &'static [&'static str] {
        match self {
            TestState::Pass => &[],
            TestState::Fail => &["code"],
        }
    }

    /// How a `goto` into it is written.
    const fn written(self) -> &'static str {
        match self {
            TestState::Pass => "goto $tests::pass",
            TestState::Fail => "goto $tests::fail(code: n)",
        }
    }
}

#[derive(Debug, Clone, Copy)]
enum Intrinsic {
    /// `abs(x)`.
    Abs,
    /// `unit(v)`.
    Unit,
    /// `transpose(m)`.
    Transpose,
    /// `sin(x)` or `cos(x)`.
    Trig(UnOp),
    /// `dot(a, b)` or `cross(a, b)`.
    VecProduct(VecProduct),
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
    /// `$core::start(J)`, `$core::stop(J)` or `$core::disarm(T)`.
    Request(Request),
    /// `$core::arm(T, at: t)`.
    Arm,
}

/// The due time `goto wait(for: d)` saves, `$clock::now() + d`, from its argument `for: d`. It's
/// wrapped as the mission clock wraps (at 2^28 cs, about 31 days), so that it can't fail: it may
/// come after a `once` call.
fn due(arg: &ast::Arg, d: Expr) -> Expr {
    let now = Expr {
        kind: ExprKind::Now,
        ty: TyId::UNKNOWN,
        span: arg.name.as_ref().map_or(d.span, |name| name.span),
    };
    Expr {
        kind: ExprKind::Binary {
            op: ArithOp::Add,
            mode: ArithMode::Wrap,
            lhs: Box::new(now),
            rhs: Box::new(d),
        },
        ty: TyId::UNKNOWN,
        span: arg.span,
    }
}

/// E0903: a handle, `handle` a `Job`, `Task` or `Program`, in `place`, which can't hold one.
pub(crate) fn handle_held(span: Span, place: &str, handle: TyId) -> Diagnostic {
    let handle = match handle {
        TyId::TASK => "Task",
        TyId::PROGRAM => "Program",
        _ => "Job",
    };
    Diagnostic::error(
        Code::Handle,
        format!("{place} can't hold a `{handle}`"),
        span,
        format!("a `{handle}` here"),
    )
    .with_note(
        "a handle is a constant, a `let`, a parameter or an argument, so the roots code can name are known when it's compiled",
    )
}

/// `n` words, in words: "1 word", "6 words".
fn counted(n: u32) -> String {
    if n == 1 { "1 word".to_owned() } else { format!("{n} words") }
}
