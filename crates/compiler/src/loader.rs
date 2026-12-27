use std::{
    collections::{BTreeMap, HashMap},
    path::{Path, PathBuf},
};

use syntax::ast::{Directive, ProgramFragment};

#[derive(Debug, Clone, PartialEq, Eq, Hash, PartialOrd, Ord)]
pub struct ModuleIdentifier(String);

impl ModuleIdentifier {
    pub fn from(s: impl Into<String>) -> Self {
        Self(s.into())
    }
}

/// Every compilation unit in a program, keyed (and so iterated) in a stable order so that the
/// compiler's output doesn't depend on hash order.
#[derive(Default)]
pub struct Program {
    pub compilation_units: BTreeMap<ModuleIdentifier, CompilationUnit>,
}

impl Program {
    pub fn new() -> Self {
        Self::default()
    }

    pub fn new_with_units(units: impl IntoIterator<Item = CompilationUnit>) -> Self {
        Self {
            compilation_units: units.into_iter().map(|unit| (unit.identifier.clone(), unit)).collect(),
        }
    }

    pub fn new_with_source(source: SourceReference, fragment: ProgramFragment) -> Self {
        let identifier = ModuleIdentifier(source.to_string());
        Self::new_with_units([CompilationUnit {
            identifier,
            reference: source,
            aliases: HashMap::new(),
            fragment,
        }])
    }

    /// Parses `source` as a single-file program. `label` names it in comments and errors.
    pub fn from_source(label: &str, source: &str) -> anyhow::Result<Self> {
        let fragment = syntax::parser::parse(source).map_err(|e| anyhow::anyhow!("{label}:{e}"))?;
        ensure_no_includes(&fragment)?;
        Ok(Self::new_with_source(SourceReference::Labelled(label.to_string()), fragment))
    }
}

pub struct CompilationUnit {
    pub identifier: ModuleIdentifier,
    pub reference: SourceReference,
    pub fragment: ProgramFragment,
    pub aliases: HashMap<String, ModuleIdentifier>,
}

#[derive(Debug, Clone, PartialEq, Eq)]
pub enum SourceReference {
    Path(PathBuf),
    Labelled(String),
}

impl std::fmt::Display for SourceReference {
    fn fmt(&self, f: &mut std::fmt::Formatter<'_>) -> std::fmt::Result {
        use SourceReference::*;
        match self {
            Path(path) => write!(f, "{}", path.display()),
            Labelled(label) => write!(f, "{}", label),
        }
    }
}

#[derive(Default)]
pub struct SourceLoader;

impl SourceLoader {
    pub fn new() -> Self {
        Self
    }

    pub fn parse_and_load<R: SourceReader>(&self, reader: R, entry_point: &Path) -> anyhow::Result<Program> {
        let source = reader.read(entry_point)?;
        let fragment = syntax::parser::parse(&source).map_err(|e| anyhow::anyhow!("{}:{e}", entry_point.display()))?;
        ensure_no_includes(&fragment)?;

        Ok(Program::new_with_units([CompilationUnit {
            identifier: ModuleIdentifier::from("main"),
            reference: SourceReference::Path(entry_point.to_path_buf()),
            aliases: HashMap::new(),
            fragment,
        }]))
    }
}

// TODO: Multiple file support!
fn ensure_no_includes(fragment: &ProgramFragment) -> anyhow::Result<()> {
    if let Some(Directive::Include { path, .. }) = fragment.directives.iter().find(|d| matches!(d, Directive::Include { .. })) {
        anyhow::bail!("`inc \"{path}\"`: including other files isn't supported yet");
    }

    Ok(())
}

pub trait SourceReader {
    fn read(&self, path: &Path) -> anyhow::Result<String>;
}

pub struct FileSystemSourceReader {
    root: PathBuf,
}

impl FileSystemSourceReader {
    pub fn new(root: PathBuf) -> Self {
        Self { root }
    }

    pub fn new_with_cwd() -> anyhow::Result<Self> {
        Ok(Self::new(std::env::current_dir()?))
    }
}

impl SourceReader for FileSystemSourceReader {
    fn read(&self, path: &Path) -> anyhow::Result<String> {
        let full_path = self.root.join(path);
        std::fs::read_to_string(&full_path).map_err(|e| anyhow::anyhow!("reading {}: {e}", full_path.display()))
    }
}
