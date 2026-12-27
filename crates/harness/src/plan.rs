//! What a test program expects, read from its header, and the checks against it.
//!
//! A program's leading `//` comments say what should happen:
//!
//! - `// expect: SYMBOL = N`: it compiles, runs to `EXIT`, and the erasable `SYMBOL` then holds
//!   `N` as a signed single-precision word. Repeat the line for several symbols.
//! - `// expect-error: TEXT`: compiling fails, and the rendered diagnostics contain `TEXT`.
//!   `// expect-error: LINE:COL TEXT`: compiling fails with an error whose primary span starts at
//!   `LINE:COL` and whose headline (`error[E0201]: message`) contains `TEXT`. Repeat the line for
//!   several errors; each must match. A line that names a diagnostic (it has a location, or
//!   contains `error[`) stands for one: there must be as many errors as there are such lines, so
//!   a spurious extra error fails the test.
//! - `// expect-timeout: SECONDS`: it runs, and doesn't reach `EXIT` within `SECONDS` of AGC
//!   time.
//!
//! A program that fails to compile can also have a snapshot of its rendered diagnostics beside
//! it, `<name>.stderr`. `MOONSHOT_BLESS=1` writes or rewrites the snapshots.

use std::path::{Path, PathBuf};

use crate::oracle::{Observation, Script, cycles};

pub const BLESS_ENV: &str = "MOONSHOT_BLESS";

#[derive(Debug, Clone, PartialEq)]
pub enum Expectation {
    Values(Vec<(String, i16)>),
    Errors(Vec<ExpectedError>),
    Timeout { seconds: f64 },
}

#[derive(Debug, Clone, PartialEq, Eq)]
pub struct ExpectedError {
    /// 1-based line and column of the error's primary span.
    pub at: Option<(u32, u32)>,
    pub text: String,
}

/// The compiler's output, as the harness needs it. The test crate builds this from `compile()`,
/// so the harness doesn't depend on the compiler.
#[derive(Debug, Clone)]
pub enum CompileOutcome {
    Compiled { assembly: String },
    Failed { diagnostics: Vec<Diagnostic>, rendered: String },
}

#[derive(Debug, Clone, PartialEq, Eq)]
pub struct Diagnostic {
    pub severity: Severity,
    /// The stable code, such as `E0201`.
    pub code: String,
    /// 1-based line and column of the primary span, when the diagnostic has one.
    pub at: Option<(u32, u32)>,
    pub message: String,
}

#[derive(Debug, Clone, Copy, PartialEq, Eq)]
pub enum Severity {
    Error,
    Warning,
    Note,
}

impl Diagnostic {
    /// The first line the renderer prints for it: `error[E0201]: message`.
    #[must_use]
    pub fn headline(&self) -> String {
        let severity = match self.severity {
            Severity::Error => "error",
            Severity::Warning => "warning",
            Severity::Note => "note",
        };
        format!("{severity}[{}]: {}", self.code, self.message)
    }
}

#[derive(Debug, Clone)]
pub struct TestPlan {
    pub path: PathBuf,
    pub expectation: Expectation,
}

impl TestPlan {
    pub fn parse(path: &Path, source: &str) -> Result<Self, String> {
        let mut values = Vec::new();
        let mut errors = Vec::new();
        let mut timeout = None;
        for line in source.lines().map_while(|line| line.trim().strip_prefix("//")) {
            let line = line.trim();
            if let Some(rest) = line.strip_prefix("expect:") {
                let (symbol, value) = rest.split_once('=').ok_or_else(|| format!("bad `expect:` line: {line}"))?;
                let value = value.trim().parse().map_err(|e| format!("bad value in `{line}`: {e}"))?;
                values.push((symbol.trim().to_string(), value));
            } else if let Some(rest) = line.strip_prefix("expect-error:") {
                errors.push(parse_expected_error(rest.trim()));
            } else if let Some(rest) = line.strip_prefix("expect-timeout:") {
                let seconds: f64 = rest.trim().parse().map_err(|e| format!("bad timeout in `{line}`: {e}"))?;
                timeout = Some(seconds);
            }
        }

        let expectation = match (values.is_empty(), errors.is_empty(), timeout) {
            (false, true, None) => Expectation::Values(values),
            (true, false, None) => Expectation::Errors(errors),
            (true, true, Some(seconds)) => Expectation::Timeout { seconds },
            _ => {
                return Err(
                    "needs exactly one kind of expectation: `expect:` lines, `expect-error:` lines or `expect-timeout:`".into(),
                );
            }
        };
        Ok(Self {
            path: path.to_path_buf(),
            expectation,
        })
    }

    /// Whether the program has to run, which needs yaYUL and yaAGC.
    #[must_use]
    pub fn runs(&self) -> bool {
        !matches!(self.expectation, Expectation::Errors(_))
    }

    /// The script that runs it, or `None` if it shouldn't compile.
    #[must_use]
    pub fn script(&self) -> Option<Script> {
        match &self.expectation {
            Expectation::Errors(_) => None,
            Expectation::Values(values) => Some(
                values
                    .iter()
                    .fold(Script::to_exit(), |script, (symbol, _)| script.read(symbol)),
            ),
            Expectation::Timeout { seconds } => Some(Script::to_exit().max_seconds(*seconds)),
        }
    }

    /// Checks the compile result. Returns the assembly when the program is meant to run.
    pub fn check_compile<'a>(&self, outcome: &'a CompileOutcome) -> Result<Option<&'a str>, String> {
        match (&self.expectation, outcome) {
            (Expectation::Errors(expected), CompileOutcome::Compiled { .. }) => Err(format!(
                "compiled, but should have failed with: {}",
                expected.iter().map(|e| e.text.as_str()).collect::<Vec<_>>().join("; ")
            )),
            (Expectation::Errors(expected), CompileOutcome::Failed { diagnostics, rendered }) => {
                let missing: Vec<String> = expected
                    .iter()
                    .filter(|want| !want.matches(diagnostics, rendered))
                    .map(|want| match want.at {
                        Some((line, col)) => format!("{line}:{col} {}", want.text),
                        None => want.text.clone(),
                    })
                    .collect();
                if !missing.is_empty() {
                    return Err(format!(
                        "didn't fail with the expected errors.\n  missing: {}\n  got:\n{rendered}",
                        missing.join("\n           ")
                    ));
                }
                let named = expected.iter().filter(|want| want.names_a_diagnostic()).count();
                let errors = diagnostics.iter().filter(|d| d.severity == Severity::Error).count();
                if named > 0 && named != errors {
                    return Err(format!(
                        "expected {named} errors, but got {errors}. Add an `expect-error:` line for each.\n  got:\n{rendered}"
                    ));
                }
                self.check_snapshot(rendered).map(|()| None)
            }
            (_, CompileOutcome::Failed { rendered, .. }) => Err(format!("failed to compile:\n{rendered}")),
            (_, CompileOutcome::Compiled { assembly }) => Ok(Some(assembly)),
        }
    }

    /// Checks a run against `expect:` or `expect-timeout:`.
    pub fn check_run(&self, observation: &Observation) -> Result<(), String> {
        match &self.expectation {
            Expectation::Errors(_) => unreachable!("programs that shouldn't compile don't run"),
            Expectation::Timeout { seconds } => match observation.exit {
                Some(cycle) => Err(format!("reached EXIT at cycle {cycle}, but shouldn't have within {seconds}s")),
                None if observation.cycles >= cycles(*seconds) => Ok(()),
                None => Err(format!("stopped at cycle {} without reaching EXIT", observation.cycles)),
            },
            Expectation::Values(expected) => {
                if observation.exit.is_none() {
                    return Err(format!("didn't reach EXIT in {} cycles", observation.cycles));
                }
                let mismatches: Vec<String> = expected
                    .iter()
                    .filter_map(|(symbol, want)| match observation.value(symbol) {
                        Some(got) if got.as_i16() == *want => None,
                        Some(got) => Some(format!("{symbol} = {got}, expected {want}")),
                        None => Some(format!("{symbol} wasn't read")),
                    })
                    .collect();
                if mismatches.is_empty() {
                    Ok(())
                } else {
                    Err(mismatches.join("\n  "))
                }
            }
        }
    }

    #[must_use]
    pub fn snapshot_path(&self) -> PathBuf {
        self.path.with_extension("stderr")
    }

    fn check_snapshot(&self, rendered: &str) -> Result<(), String> {
        let path = self.snapshot_path();
        if std::env::var_os(BLESS_ENV).is_some_and(|v| v == "1") {
            return std::fs::write(&path, rendered).map_err(|e| format!("writing {}: {e}", path.display()));
        }
        match std::fs::read_to_string(&path) {
            Ok(snapshot) if snapshot == rendered => Ok(()),
            Ok(snapshot) => Err(format!(
                "diagnostics differ from {}.\n--- snapshot\n{snapshot}\n--- now\n{rendered}\n\
                 Run with {BLESS_ENV}=1 to accept the new output.",
                path.display()
            )),
            Err(_) => Err(format!(
                "no snapshot at {}. Run with {BLESS_ENV}=1 to write it.",
                path.display()
            )),
        }
    }
}

impl ExpectedError {
    /// Whether this line stands for one diagnostic, rather than for text such as the summary.
    fn names_a_diagnostic(&self) -> bool {
        self.at.is_some() || self.text.contains("error[")
    }

    fn matches(&self, diagnostics: &[Diagnostic], rendered: &str) -> bool {
        match self.at {
            None => rendered.contains(&self.text),
            Some(at) => diagnostics
                .iter()
                .any(|d| d.severity == Severity::Error && d.at == Some(at) && d.headline().contains(&self.text)),
        }
    }
}

/// `4:12 message`, or just `message`.
fn parse_expected_error(text: &str) -> ExpectedError {
    let located = text.split_once(' ').and_then(|(at, rest)| {
        let (line, col) = at.split_once(':')?;
        Some(((line.parse().ok()?, col.parse().ok()?), rest.trim()))
    });
    match located {
        Some((at, rest)) => ExpectedError {
            at: Some(at),
            text: rest.to_string(),
        },
        None => ExpectedError {
            at: None,
            text: text.to_string(),
        },
    }
}

#[cfg(test)]
mod tests {
    use super::*;

    fn plan(source: &str) -> Result<TestPlan, String> {
        TestPlan::parse(Path::new("t.moon"), source)
    }

    fn error(at: Option<(u32, u32)>, message: &str) -> Diagnostic {
        Diagnostic {
            severity: Severity::Error,
            code: "E0002".to_string(),
            at,
            message: message.to_string(),
        }
    }

    #[test]
    fn parses_headers() {
        let p = plan("// expect: A = 3\n// expect: B = -1\nfn main() {}\n// expect: C = 9\n").unwrap();
        assert_eq!(p.expectation, Expectation::Values(vec![("A".into(), 3), ("B".into(), -1)]));

        let p = plan("// expect-error: 4:12 unexpected `goto`\n// expect-error: Unknown type\n").unwrap();
        assert_eq!(
            p.expectation,
            Expectation::Errors(vec![
                ExpectedError {
                    at: Some((4, 12)),
                    text: "unexpected `goto`".into()
                },
                ExpectedError {
                    at: None,
                    text: "Unknown type".into()
                },
            ])
        );

        let p = plan("// expect-timeout: 2\n").unwrap();
        assert_eq!(p.expectation, Expectation::Timeout { seconds: 2.0 });

        assert!(plan("// expect: A = 1\n// expect-timeout: 2\n").is_err());
        assert!(plan("fn main() {}\n").is_err());
    }

    #[test]
    fn a_located_error_must_be_at_its_line_and_column() {
        let p = plan("// expect-error: 4:12 error[E0002]: unexpected\n").unwrap();
        let failed = |at| CompileOutcome::Failed {
            diagnostics: vec![error(at, "unexpected `goto`")],
            rendered: "error[E0002]: unexpected `goto`\n".to_string(),
        };
        assert!(p.check_compile(&failed(Some((4, 13)))).unwrap_err().contains("missing: 4:12"));
        assert!(p.check_compile(&failed(None)).is_err());
    }

    #[test]
    fn an_extra_error_fails() {
        let p = plan("// expect-error: 1:1 error[E0002]: x\n// expect-error: could not compile\n").unwrap();
        let failed = |diagnostics| CompileOutcome::Failed {
            diagnostics,
            rendered: "error[E0002]: x\nerror: could not compile\n".to_string(),
        };
        let one = vec![error(Some((1, 1)), "x")];
        let two = vec![error(Some((1, 1)), "x"), error(Some((2, 1)), "y")];
        assert!(p.check_compile(&failed(one)).unwrap_err().contains("no snapshot"));
        assert!(
            p.check_compile(&failed(two))
                .unwrap_err()
                .contains("expected 1 errors, but got 2")
        );
    }

    #[test]
    fn an_unlocated_error_matches_the_rendered_text() {
        let p = plan("// expect-error: could not compile: 1 error\n").unwrap();
        let failed = |rendered: &str| CompileOutcome::Failed {
            diagnostics: vec![error(Some((1, 1)), "x")],
            rendered: rendered.to_string(),
        };
        assert!(p.check_compile(&failed("error: could not compile: 2 errors\n")).is_err());
    }
}
