pub mod scenario;
pub mod timing;

use std::{fmt, path::Path};

use anyhow::Context;
pub use compiler::{Compilation, Options, Stage, TimingNotes, report::Report};
use syntax::SourceMap;

/// Compiles a single-file program held in memory. `name` names the source in diagnostics and
/// in comments in the output.
#[must_use]
pub fn compile_source(name: &str, text: &str, options: Options) -> Compilation {
    let mut sources = SourceMap::new();
    let entry = sources.add(name, text);
    compiler::compile(sources, entry, options)
}

/// Compiles the test build of a program held in memory: `text`, named `name`, with the test side
/// `test`, a name and its text (docs/testing.md). The program's code is what [`compile_source`]
/// of `text` alone builds for flight.
#[must_use]
pub fn compile_test_source(name: &str, text: &str, test: (&str, &str), options: Options) -> Compilation {
    let mut sources = SourceMap::new();
    let entry = sources.add(name, text);
    let test = sources.add(test.0, test.1);
    compiler::compile_test(sources, entry, test, options)
}

/// Compiles the program whose entry point is `path`, with the test side `test` if it's given.
/// Diagnostics name the files as the paths are written.
pub fn compile_file(path: &Path, test: Option<&Path>, options: Options) -> anyhow::Result<Compilation> {
    let read = |path: &Path| std::fs::read_to_string(path).with_context(|| format!("reading {}", path.display()));
    let text = read(path)?;
    let name = path.display().to_string();
    Ok(match test {
        Some(test) => compile_test_source(&name, &text, (&test.display().to_string(), &read(test)?), options),
        None => compile_source(&name, &text, options),
    })
}

/// The assembly of a compiled program, or its diagnostics as an error whose text is exactly what the CLI prints.
/// A program that compiles with warnings has them printed to stderr.
pub fn assembly(compilation: &Compilation) -> anyhow::Result<String> {
    match compilation.assembly() {
        Some(assembly) if !compilation.has_errors() => {
            if !compilation.diagnostics().is_empty() {
                eprint!("{}", compilation.render_diagnostics());
            }
            Ok(assembly.to_string())
        }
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

/// The build report of a compiled program, or its diagnostics as an error, as for `assembly`.
/// Warnings are printed to stderr.
pub fn report(compilation: &Compilation) -> anyhow::Result<Report> {
    match compilation.report() {
        Some(report) if !compilation.has_errors() => {
            if !compilation.diagnostics().is_empty() {
                eprint!("{}", compilation.render_diagnostics());
            }
            Ok(report)
        }
        _ => Err(CompileFailed(compilation.render_diagnostics()).into()),
    }
}
