//! Locating and driving the Virtual AGC tools: the yaYUL assembler and the yaAGC emulator.
//!
//! Both the integration tests and the `moonshot run` command go through this module, so there is
//! one place that knows how the tools are found, how they are invoked and how their output is read.

use std::{
    fmt,
    io::{Read, Write},
    path::{Path, PathBuf},
    process::{Command, Stdio},
    sync::{
        atomic::{AtomicUsize, Ordering},
        mpsc::{self, RecvTimeoutError},
    },
    time::{Duration, Instant},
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

/// The label the program jumps to when it is finished (see `embed.agc.in`).
pub const EXIT_LABEL: &str = "EXIT";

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

    /// Assembles `source` with yaYUL in `dir`, producing a rope.
    pub fn assemble(&self, source: &str, dir: &WorkDir, name: &str) -> anyhow::Result<Rope> {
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

        let path = dir.path().join(format!("{source_name}.bin"));
        anyhow::ensure!(path.exists(), "yaYUL succeeded but wrote no rope at {}", path.display());
        Ok(Rope { path, listing })
    }

    /// Runs `rope` under yaAGC's debugger until it reaches `EXIT`, then reads `symbols`.
    ///
    /// The `print` commands are only sent once the breakpoint has been hit: yaAGC reads stdin
    /// while the program runs, and commands that arrive early get lost. Fails if the program
    /// doesn't reach `EXIT` within `timeout` of wall-clock time.
    pub fn run_to_exit(&self, rope: &Rope, symbols: &[&str], timeout: Duration) -> anyhow::Result<RunResult> {
        let dir = rope.path.parent().expect("rope has a parent directory");
        let mut child = Command::new(&self.yaagc)
            .current_dir(dir)
            .arg(&rope.path)
            .stdin(Stdio::piped())
            .stdout(Stdio::piped())
            .stderr(Stdio::null())
            .spawn()
            .context("spawning yaAGC")?;

        let mut stdin = child.stdin.take().expect("stdin is piped");
        stdin.write_all(format!("break {EXIT_LABEL}\nrun\n").as_bytes())?;
        let mut stdin = Some(stdin);

        let mut stdout = child.stdout.take().expect("stdout is piped");
        let (chunks, received) = mpsc::channel();
        std::thread::spawn(move || {
            let mut buffer = [0; 4096];
            while let Ok(n @ 1..) = stdout.read(&mut buffer) {
                if chunks.send(buffer[..n].to_vec()).is_err() {
                    break;
                }
            }
        });

        let breakpoint = format!("Breakpoint 1, {EXIT_LABEL} ");
        let deadline = Instant::now() + timeout;
        let mut output = Vec::new();
        loop {
            match received.recv_timeout(deadline.saturating_duration_since(Instant::now())) {
                Ok(chunk) => output.extend(chunk),
                Err(RecvTimeoutError::Disconnected) => break,
                Err(RecvTimeoutError::Timeout) => {
                    child.kill()?;
                    child.wait()?;
                    bail!(
                        "yaAGC did not reach {EXIT_LABEL} within {:.1}s (rope: {})",
                        timeout.as_secs_f32(),
                        rope.path.display()
                    );
                }
            }

            if stdin.is_some() && String::from_utf8_lossy(&output).contains(&breakpoint) {
                let mut stdin = stdin.take().expect("checked above");
                let mut script = String::new();
                for symbol in symbols {
                    script.push_str(&format!("print {symbol}\n"));
                }
                script.push_str("quit\n");
                stdin.write_all(script.as_bytes())?;
            }
        }
        child.wait()?;

        RunResult::parse(String::from_utf8_lossy(&output).into_owned(), symbols)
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
    candidates.push(Path::new(env!("CARGO_MANIFEST_DIR")).join(REPO_TOOLS_DIR).join(name));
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
}

/// What a run printed, with each requested symbol's value.
#[derive(Debug, Clone)]
pub struct RunResult {
    pub values: Vec<(String, AgcWord)>,
    pub transcript: String,
}

impl RunResult {
    fn parse(transcript: String, symbols: &[&str]) -> anyhow::Result<Self> {
        anyhow::ensure!(
            transcript.contains(&format!("Breakpoint 1, {EXIT_LABEL} ")),
            "yaAGC exited without reaching {EXIT_LABEL}. Transcript:\n{transcript}"
        );

        // The debugger answers every `print` with `$1 = <octal>`.
        let printed: Vec<&str> = transcript
            .split("(agc) ")
            .filter_map(|chunk| chunk.strip_prefix("$1 = "))
            .map(|rest| rest.lines().next().unwrap_or("").trim())
            .collect();

        anyhow::ensure!(
            printed.len() == symbols.len(),
            "expected {} values from yaAGC, got {}. Transcript:\n{transcript}",
            symbols.len(),
            printed.len()
        );

        let values = symbols
            .iter()
            .zip(printed)
            .map(|(symbol, text)| {
                AgcWord::parse_octal(text)
                    .map(|word| (symbol.to_string(), word))
                    .with_context(|| format!("reading {symbol} from yaAGC output {text:?}"))
            })
            .collect::<anyhow::Result<_>>()?;

        Ok(Self { values, transcript })
    }

    pub fn value(&self, symbol: &str) -> Option<AgcWord> {
        self.values.iter().find(|(name, _)| name == symbol).map(|(_, word)| *word)
    }
}

/// One 15-bit AGC word. Signed values are ones' complement, so there are two zeros.
#[derive(Debug, Clone, Copy, PartialEq, Eq)]
pub struct AgcWord(u16);

impl AgcWord {
    pub const MASK: u16 = 0o77777;
    const SIGN: u16 = 0o40000;

    pub fn from_bits(bits: u16) -> Self {
        Self(bits & Self::MASK)
    }

    pub fn bits(self) -> u16 {
        self.0
    }

    pub fn parse_octal(text: &str) -> anyhow::Result<Self> {
        let bits = u16::from_str_radix(text, 8).with_context(|| format!("{text:?} isn't an octal number"))?;
        anyhow::ensure!(bits <= Self::MASK, "{text:?} doesn't fit in 15 bits");
        Ok(Self(bits))
    }

    /// The word as a ones'-complement integer. Both zeros read as 0; use `is_negative_zero` to
    /// tell them apart.
    pub fn as_i16(self) -> i16 {
        if self.0 & Self::SIGN == 0 {
            self.0 as i16
        } else {
            -((!self.0 & Self::MASK) as i16)
        }
    }

    pub fn is_negative_zero(self) -> bool {
        self.0 == Self::MASK
    }
}

impl fmt::Display for AgcWord {
    fn fmt(&self, f: &mut fmt::Formatter<'_>) -> fmt::Result {
        if self.is_negative_zero() {
            write!(f, "-0 (octal {:05o})", self.0)
        } else {
            write!(f, "{} (octal {:05o})", self.as_i16(), self.0)
        }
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

    pub fn path(&self) -> &Path {
        &self.path
    }

    pub fn keep(&mut self) -> &Path {
        self.keep = true;
        &self.path
    }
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

#[cfg(test)]
mod tests {
    use super::*;

    #[test]
    fn ones_complement_decoding() {
        assert_eq!(AgcWord::parse_octal("02322").unwrap().as_i16(), 1234);
        assert_eq!(AgcWord::parse_octal("0").unwrap().as_i16(), 0);
        assert_eq!(AgcWord::parse_octal("077776").unwrap().as_i16(), -1);
        assert_eq!(AgcWord::parse_octal("037777").unwrap().as_i16(), 16383);
        assert_eq!(AgcWord::parse_octal("040000").unwrap().as_i16(), -16383);

        let negative_zero = AgcWord::parse_octal("077777").unwrap();
        assert_eq!(negative_zero.as_i16(), 0);
        assert!(negative_zero.is_negative_zero());

        assert!(AgcWord::parse_octal("0100000").is_err());
        assert!(AgcWord::parse_octal("9").is_err());
    }

    #[test]
    fn parses_debugger_transcript() {
        let transcript = "(agc) Breakpoint 1 at 0x0836: file t.agc, line 122.\n\
            Breakpoint 1, EXIT () at t.agc:122\n\
            (agc) $1 = 02322\n(agc) $1 = 077776\n(agc) "
            .to_string();

        let result = RunResult::parse(transcript, &["ASSRTVAL", "OTHER"]).unwrap();
        assert_eq!(result.value("ASSRTVAL").unwrap().as_i16(), 1234);
        assert_eq!(result.value("OTHER").unwrap().as_i16(), -1);
    }

    #[test]
    fn rejects_transcript_that_never_reached_exit() {
        let transcript = "(agc) $1 = 02322\n".to_string();
        assert!(RunResult::parse(transcript, &["ASSRTVAL"]).is_err());
    }
}
