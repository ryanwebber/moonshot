//! The Moonshot compiler. `compile` runs the whole pipeline, top to bottom:
//!
//! ```text
//! source ─lex/parse─► AST ─resolve─► HIR ─build─► MIR ─analysis─► ─lower─► LIR ─layout/emit─► yaYUL
//! ```
//!
//! Each layer is verified as it's built (in debug builds and tests). Errors are collected within a
//! phase and stop the pipeline at the end of it.

pub mod analysis;
pub mod codes;
pub mod emit;
pub mod hir;
pub mod layout;
pub mod lir;
pub mod lower;
pub mod mir;
pub mod mir_build;
pub mod resolve;
pub mod symbol;
pub mod types;

use syntax::{Diagnostic, FileId, SourceMap, diagnostic::render_all};

use crate::{hir::Hir, layout::Layout, lir::Lir, mir::Mir, resolve::ParsedModule, symbol::Interner, types::Types};

/// The standard library: each module's name, file name and source.
const STDLIB: &[(&str, &str, &str)] = &[("$tests", "<stdlib>/tests.moon", include_str!("stdlib/tests.moon"))];

/// A layer `--dump` can print.
#[derive(Debug, Clone, Copy, PartialEq, Eq)]
pub enum Stage {
    Hir,
    Mir,
    Lir,
}

impl Stage {
    pub fn from_name(name: &str) -> Option<Stage> {
        match name {
            "hir" => Some(Stage::Hir),
            "mir" => Some(Stage::Mir),
            "lir" => Some(Stage::Lir),
            _ => None,
        }
    }
}

/// Everything one run of the compiler made: the sources, the diagnostics, and each layer it got
/// as far as building.
pub struct Compilation {
    sources: SourceMap,
    interner: Interner,
    types: Types,
    diagnostics: Vec<Diagnostic>,
    hir: Option<Hir>,
    mir: Option<Mir>,
    lir: Option<Lir>,
    assembly: Option<String>,
}

impl Compilation {
    pub fn sources(&self) -> &SourceMap {
        &self.sources
    }

    pub fn diagnostics(&self) -> &[Diagnostic] {
        &self.diagnostics
    }

    pub fn has_errors(&self) -> bool {
        self.diagnostics.iter().any(Diagnostic::is_error)
    }

    /// The diagnostics as the CLI prints them.
    pub fn render_diagnostics(&self) -> String {
        render_all(&self.diagnostics, &self.sources)
    }

    /// The yaYUL assembly, if the program compiled.
    pub fn assembly(&self) -> Option<&str> {
        self.assembly.as_deref()
    }

    /// The text form of a layer, if the compiler got as far as building it.
    pub fn dump(&self, stage: Stage) -> Option<String> {
        match stage {
            Stage::Hir => self.hir.as_ref().map(|h| h.dump(&self.interner, &self.types)),
            Stage::Mir => self.mir.as_ref().map(|m| m.dump(&self.interner, &self.types)),
            Stage::Lir => self.lir.as_ref().map(Lir::dump),
        }
    }
}

/// Compiles the program whose entry point is `entry`, one of `sources`' files. The standard
/// library is added to the source map.
pub fn compile(sources: SourceMap, entry: FileId) -> Compilation {
    let mut c = Compilation {
        sources,
        interner: Interner::default(),
        types: Types::default(),
        diagnostics: Vec::new(),
        hir: None,
        mir: None,
        lir: None,
        assembly: None,
    };
    run(&mut c, entry);
    // In source order, whichever pass found them.
    c.diagnostics.sort_by_key(|d| (d.primary.span.file, d.primary.span.lo));
    c
}

/// A broken invariant is a compiler bug, caught at the pass that broke it.
fn verified(what: Result<(), String>) {
    if cfg!(debug_assertions)
        && let Err(e) = what
    {
        panic!("compiler bug: {e}");
    }
}

fn run(c: &mut Compilation, entry: FileId) {
    // Parse. Every file is parsed, whatever the errors in the others.
    let mut files = vec![(None, entry)];
    for (module, name, text) in STDLIB {
        files.push((Some(*module), c.sources.add(*name, *text)));
    }
    let asts: Vec<_> = files
        .iter()
        .map(|&(_, file)| {
            let (ast, diagnostics) = syntax::parser::parse(&c.sources, file);
            c.diagnostics.extend(diagnostics);
            ast
        })
        .collect();
    if c.has_errors() {
        return;
    }

    // Resolve names and check types.
    let modules: Vec<ParsedModule> = files
        .iter()
        .zip(&asts)
        .map(|(&(module, file), ast)| ParsedModule { module, file, ast })
        .collect();
    let hir = resolve::resolve(&modules, &mut c.interner, &mut c.types, &mut c.diagnostics);
    if c.has_errors() {
        return;
    }
    let hir = hir.expect("resolve makes HIR when there are no errors");
    verified(hir.verify());

    // MIR, and the analyses over it.
    let mir = mir_build::build(&hir, &c.interner);
    c.hir = Some(hir);
    verified(mir.verify());
    let calls = analysis::CallGraph::build(&mir);
    analysis::check_recursion(&mir, &calls, &mut c.diagnostics);
    c.mir = Some(mir);
    if c.has_errors() {
        return;
    }
    let mir = c.mir.as_ref().expect("just built");

    // The backend.
    let lir = lower::lower(mir, &c.types, &c.interner);
    verified(lir.verify());
    let layout = Layout::new(&lir);
    c.assembly = Some(emit::emit(&lir, &layout, &c.sources));
    c.lir = Some(lir);
}
