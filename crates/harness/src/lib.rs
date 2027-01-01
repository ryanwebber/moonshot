//! The test harness: finds and drives the Virtual AGC tools (the yaYUL assembler and the yaAGC
//! emulator), and checks programs against what their headers expect.
//!
//! - [`Toolchain`] finds the tools and assembles a program into a [`Rope`].
//! - [`oracle`] runs a rope under a [`Script`] and returns an [`Observation`].
//! - [`plan`] reads a test program's header into a [`TestPlan`] and checks the compile result
//!   and the observation against it.
//!
//! The harness doesn't depend on the compiler: callers turn its output into a
//! [`CompileOutcome`].

pub mod debugger;
pub mod downlist;
pub mod dsky;
pub mod generate;
pub mod oracle;
pub mod plan;
pub mod rng;
pub mod sweep;
pub mod world;

pub use oracle::{Action, Mark, Marks, Observation, Oracle, Place, Script, Step, When, YaAgc};
pub use plan::{CompileOutcome, Diagnostic, RestartAt, Severity, TestPlan};

use std::{
    collections::HashSet,
    path::{Path, PathBuf},
    process::Command,
    sync::{
        Arc, OnceLock,
        atomic::{AtomicUsize, Ordering},
    },
};

use anyhow::{Context, bail};

/// Environment variable naming the yaYUL binary.
pub const YAYUL_ENV: &str = "MOONSHOT_YAYUL";
/// Environment variable naming the yaAGC binary.
pub const YAAGC_ENV: &str = "MOONSHOT_YAAGC";
/// Environment variable naming a directory that holds both binaries.
pub const TOOLS_DIR_ENV: &str = "MOONSHOT_AGC_TOOLS";

/// Where `scripts/install-agc-tools.sh` puts the binaries, relative to the repository root.
const REPO_TOOLS_DIR: &str = ".agc-tools/bin";

/// Environment variable naming the yaYUL listing of Luminary099.
pub const LUMINARY_ENV: &str = "MOONSHOT_LUMINARY";
/// The listing's name beside the tools.
const LUMINARY_LISTING: &str = "Luminary099.lst";

#[derive(Debug, Clone)]
pub struct Toolchain {
    pub yayul: PathBuf,
    pub yaagc: PathBuf,
}

impl Toolchain {
    /// Finds yaYUL and yaAGC. In order: the `MOONSHOT_YAYUL`/`MOONSHOT_YAAGC` variables, a
    /// `MOONSHOT_AGC_TOOLS` directory, this repository's `.agc-tools/bin`, then `PATH`.
    pub fn locate() -> anyhow::Result<Self> {
        let yayul = locate_tool("yaYUL", YAYUL_ENV)?;
        let yaagc = locate_tool("yaAGC", YAAGC_ENV)?;
        Ok(Self { yayul, yaagc })
    }

    /// Finds the yaYUL listing of Luminary099 that `moonshot scenario` reads symbols from, as
    /// the tools are found, through `MOONSHOT_LUMINARY` first: `scripts/install-agc-tools.sh`
    /// assembles it beside them.
    pub fn luminary_listing() -> anyhow::Result<PathBuf> {
        locate_tool(LUMINARY_LISTING, LUMINARY_ENV)
    }

    /// Assembles `source` with yaYUL in `dir`, producing a rope. The runtime is linked into `dir`
    /// first, so `source` may include `$runtime/runtime.agc`, as every compiled program does.
    pub fn assemble(&self, source: &str, dir: &WorkDir, name: &str) -> anyhow::Result<Rope> {
        if !dir.path().join("runtime").exists() {
            dir.link("runtime", &runtime_dir())?;
        }
        let source_name = format!("{name}.agc");
        let source_path = dir.path().join(&source_name);
        std::fs::write(&source_path, source).with_context(|| format!("writing {}", source_path.display()))?;

        let output = Command::new(&self.yayul)
            .current_dir(dir.path())
            .arg(&source_name)
            .output()
            .with_context(|| format!("running {}", self.yayul.display()))?;

        let listing = String::from_utf8_lossy(&output.stdout).into_owned();
        let listing_path = dir.path().join(format!("{name}.lst"));
        std::fs::write(&listing_path, &listing).with_context(|| format!("writing {}", listing_path.display()))?;

        if !output.status.success() {
            let errors: Vec<&str> = listing.lines().filter(|line| line.contains("Error")).collect();
            bail!(
                "yaYUL failed ({}):\n{}\nfull listing: {}",
                output.status,
                errors.join("\n"),
                listing_path.display()
            );
        }

        // yaYUL counts a duplicated symbol as neither a fatal error nor a warning, but then writes a
        // symbol table with no line table, and yaAGC can no longer set breakpoints in it.
        let duplicated: Vec<&str> = listing.lines().filter(|line| line.ends_with("is duplicated.")).collect();
        if !duplicated.is_empty() {
            bail!(
                "yaYUL found duplicated symbols:\n{}\nfull listing: {}",
                duplicated.join("\n"),
                listing_path.display()
            );
        }

        // Code that fills a bank runs on into the next address without a word from yaYUL (bank 02's
        // end into bank 03's start, both fixed-fixed), and the later word wins in the rope. The
        // listing's one sign is the addresses it lists after this line.
        if let Some(overlap) = listing
            .lines()
            .find_map(|line| line.strip_prefix("Removing the duplicated lines..."))
            .map(str::trim)
            .filter(|addresses| !addresses.is_empty())
        {
            bail!(
                "yaYUL put two words at {overlap} (a bank overflowed)\nfull listing: {}",
                listing_path.display()
            );
        }

        let path = dir.path().join(format!("{source_name}.bin"));
        anyhow::ensure!(path.exists(), "yaYUL succeeded but wrote no rope at {}", path.display());
        Ok(Rope {
            path,
            listing,
            symbols: Arc::default(),
            idle: oracle::Idle::default(),
        })
    }
}

fn locate_tool(name: &str, env: &str) -> anyhow::Result<PathBuf> {
    if let Some(path) = std::env::var_os(env) {
        let path = PathBuf::from(path);
        anyhow::ensure!(path.is_file(), "{env} is set to {}, which isn't a file", path.display());
        return Ok(path);
    }

    let mut candidates = Vec::new();
    if let Some(dir) = std::env::var_os(TOOLS_DIR_ENV) {
        candidates.push(PathBuf::from(dir).join(name));
    }
    candidates.push(
        Path::new(env!("CARGO_MANIFEST_DIR"))
            .join("../..")
            .join(REPO_TOOLS_DIR)
            .join(name),
    );
    if let Some(path) = std::env::var_os("PATH") {
        candidates.extend(std::env::split_paths(&path).map(|dir| dir.join(name)));
    }

    candidates.into_iter().find(|path| path.is_file()).ok_or_else(|| {
        anyhow::anyhow!(
            "{name} not found. Run `scripts/install-agc-tools.sh` to build it into {REPO_TOOLS_DIR}, \
             or set {env} (or {TOOLS_DIR_ENV}) to point at it."
        )
    })
}

/// An assembled program: the `.bin` image yaAGC loads.
#[derive(Debug, Clone)]
pub struct Rope {
    pub path: PathBuf,
    pub listing: String,
    /// The names the listing's symbol table defines, read from it the first time they're asked
    /// for: a sweep asks on every run.
    symbols: Arc<OnceLock<HashSet<String>>>,
    /// yaAGCs that have run this rope and wait, reset, for the next run. Dropping the last
    /// clone of the rope stops them.
    idle: oracle::Idle,
}

impl Rope {
    /// Whether the listing's symbol table defines `symbol`.
    #[must_use]
    pub fn defines(&self, symbol: &str) -> bool {
        self.symbols
            .get_or_init(|| {
                let Some(at) = self.listing.find("Symbol Table") else {
                    return HashSet::new();
                };
                let words: Vec<&str> = self.listing[at..].split_whitespace().collect();
                words
                    .windows(2)
                    .filter(|pair| pair[0].ends_with(':'))
                    .map(|pair| pair[1].to_owned())
                    .collect()
            })
            .contains(symbol)
    }

    /// The address the listing's symbol table gives `symbol`, if it's an unswitched erasable or
    /// fixed-fixed one, written as a plain octal number there.
    #[must_use]
    pub fn address(&self, symbol: &str) -> Option<u16> {
        let at = self.listing.find("Symbol Table")?;
        let words: Vec<&str> = self.listing[at..].split_whitespace().collect();
        let pair = words.windows(3).find(|w| w[0].ends_with(':') && w[1] == symbol)?;
        u16::from_str_radix(pair[2], 8).ok()
    }

    /// The words of each fixed bank in use, from the listing's "Usage Table for Fixed-Memory
    /// Banks": every bank, in order, the bugger word yaYUL adds after a bank's last word counted.
    #[must_use]
    pub fn fixed_usage(&self) -> Vec<(u8, u32)> {
        let Some(at) = self.listing.find("Usage Table for Fixed-Memory Banks") else {
            return Vec::new();
        };
        self.listing[at..]
            .lines()
            .filter_map(|line| {
                let rest = line.strip_prefix("Bank ")?;
                let (bank, rest) = rest.split_once(':')?;
                let (used, _) = rest.trim().split_once('/')?;
                Some((u8::from_str_radix(bank, 8).ok()?, u32::from_str_radix(used, 8).ok()?))
            })
            .collect()
    }
}

/// A fresh scratch directory for one assemble-and-run. Deleted on drop unless `keep` was called,
/// so a failing run leaves its source, listing and rope behind for inspection.
#[derive(Debug)]
pub struct WorkDir {
    path: PathBuf,
    keep: bool,
}

impl WorkDir {
    pub fn new(name: &str) -> anyhow::Result<Self> {
        static COUNTER: AtomicUsize = AtomicUsize::new(0);
        let unique = format!(
            "moonshot-{}-{}-{}",
            sanitize(name),
            std::process::id(),
            COUNTER.fetch_add(1, Ordering::Relaxed)
        );

        let path = std::env::temp_dir().join(unique);
        std::fs::create_dir_all(&path).with_context(|| format!("creating {}", path.display()))?;
        Ok(Self { path, keep: false })
    }

    #[must_use]
    pub fn path(&self) -> &Path {
        &self.path
    }

    pub fn keep(&mut self) -> &Path {
        self.keep = true;
        &self.path
    }

    /// Makes `dir` visible in the work directory as `name`, so a program assembled here can
    /// include `$name/…`. yaYUL resolves includes against its working directory.
    pub fn link(&self, name: &str, dir: &Path) -> anyhow::Result<()> {
        let link = self.path.join(name);
        std::os::unix::fs::symlink(dir, &link).with_context(|| format!("linking {} to {}", link.display(), dir.display()))
    }
}

/// The runtime's assembly sources (`runtime/` at the repository root), which a program includes
/// as `$runtime/runtime.agc`. [`Toolchain::assemble`] links it into its work directory.
pub fn runtime_dir() -> PathBuf {
    Path::new(env!("CARGO_MANIFEST_DIR")).join("../../runtime")
}

impl Drop for WorkDir {
    fn drop(&mut self) {
        if !self.keep {
            _ = std::fs::remove_dir_all(&self.path);
        }
    }
}

fn sanitize(name: &str) -> String {
    name.chars()
        .map(|c| if c.is_ascii_alphanumeric() { c } else { '_' })
        .collect()
}
