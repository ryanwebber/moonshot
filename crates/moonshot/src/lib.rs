use std::{fmt, path::Path};

use anyhow::Context;
pub use compiler::{Compilation, Stage};
use syntax::SourceMap;

/// Compiles a single-file program held in memory. `name` names the source in diagnostics and
/// in comments in the output.
#[must_use]
pub fn compile_source(name: &str, text: &str) -> Compilation {
    let mut sources = SourceMap::new();
    let entry = sources.add(name, text);
    compiler::compile(sources, entry)
}

/// Compiles the program whose entry point is `path`. Diagnostics name the file as `path` is
/// written.
pub fn compile_path(path: &Path) -> anyhow::Result<Compilation> {
    let text = std::fs::read_to_string(path).with_context(|| format!("reading {}", path.display()))?;
    Ok(compile_source(&path.display().to_string(), &text))
}

/// Compiles a single-file program held in memory to yaYUL assembly.
pub fn compile_str(name: &str, text: &str) -> anyhow::Result<String> {
    assembly(compile_source(name, text))
}

/// Compiles the program whose entry point is `path` to yaYUL assembly.
pub fn compile_file(path: &Path) -> anyhow::Result<String> {
    assembly(compile_path(path)?)
}

/// The assembly, or the diagnostics as an error whose text is exactly what the CLI prints.
pub fn assembly(compilation: Compilation) -> anyhow::Result<String> {
    match compilation.assembly() {
        Some(assembly) if !compilation.has_errors() => Ok(assembly.to_string()),
        _ => Err(CompileFailed(compilation.render_diagnostics()).into()),
    }
}

/// A program that didn't compile, with its rendered diagnostics.
#[derive(Debug)]
pub struct CompileFailed(pub String);

impl fmt::Display for CompileFailed {
    fn fmt(&self, f: &mut fmt::Formatter<'_>) -> fmt::Result {
        f.write_str(self.0.trim_end())
    }
}

impl std::error::Error for CompileFailed {}
