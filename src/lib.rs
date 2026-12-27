pub mod agc;
pub mod ast;
pub mod compiler;
pub mod generator;
pub mod loader;
pub mod parser;
pub mod toolchain;
pub mod types;

use std::path::Path;

use loader::{FileSystemSourceReader, Program, SourceLoader};

/// Compiles a single-file program held in memory to yaYUL assembly. `label` names the source in
/// error messages and in comments in the output.
pub fn compile_str(label: &str, source: &str) -> anyhow::Result<String> {
    let program = Program::from_source(label, source)?;
    let output = compiler::Compiler::new().compile(program)?;
    Ok(output.to_yul_assembly())
}

/// Compiles the program whose entry point is `path` to yaYUL assembly.
pub fn compile_file(path: &Path) -> anyhow::Result<String> {
    let program = SourceLoader::new().parse_and_load(FileSystemSourceReader::new_with_cwd()?, path)?;
    let output = compiler::Compiler::new().compile(program)?;
    Ok(output.to_yul_assembly())
}
