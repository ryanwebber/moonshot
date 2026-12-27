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
//! - `// expect-alarm: CODE...`: up to three octal alarm codes, what `FAILREG` holds when the run
//!   reaches `EXIT`: the first failed check, the second, and the most recent. It may stand alone
//!   or go with `expect:` lines. Without it, a run that reaches `EXIT` must leave `FAILREG`
//!   clear, so a check that fails unexpectedly fails the test, except for a FAILREG word an
//!   `expect:` line names.
//! - `// on-error: abort` or `// on-error: continue`: what a failed check does, the compiler's
//!   `--on-error` option. Abort without it.
//!
//! A program that fails to compile can also have a snapshot of its rendered diagnostics beside
//! it, `<name>.stderr`, and one that compiles with warnings must: so a warning that comes or goes
//! shows in the diff. `MOONSHOT_BLESS=1` writes or rewrites the snapshots.

use std::path::{Path, PathBuf};

use agc::runtime::{FAILREG_WORDS, OnError};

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
    /// `warnings` is how its warnings render, if it has any.
    Compiled {
        assembly: String,
        warnings: Option<String>,
    },
    Failed {
        diagnostics: Vec<Diagnostic>,
        rendered: String,
    },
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
    /// What `FAILREG`'s words hold at `EXIT`: the alarm codes, then +0s.
    pub alarms: [u16; 3],
    /// The error policy to compile it under.
    pub on_error: OnError,
}

impl TestPlan {
    pub fn parse(path: &Path, source: &str) -> Result<Self, String> {
        let mut values = Vec::new();
        let mut errors = Vec::new();
        let mut timeout = None;
        let mut alarms = None;
        let mut on_error = None;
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
            } else if let Some(rest) = line.strip_prefix("expect-alarm:") {
                alarms = Some(parse_alarms(rest).map_err(|e| format!("bad `{line}`: {e}"))?);
            } else if let Some(rest) = line.strip_prefix("on-error:") {
                let policy =
                    OnError::from_name(rest.trim()).ok_or_else(|| format!("bad `{line}`: the policy is abort or continue"))?;
                if on_error.replace(policy).is_some() {
                    return Err("more than one `on-error:` line".into());
                }
            }
        }

        if alarms.is_some() && values.iter().any(|(s, _)| FAILREG_WORDS.contains(&s.as_str())) {
            return Err("`expect-alarm:` and an `expect:` of a FAILREG word can't go together".into());
        }
        let expectation = match (values.is_empty() && alarms.is_none(), errors.is_empty(), timeout) {
            (false, true, None) => Expectation::Values(values),
            (true, false, None) => Expectation::Errors(errors),
            (true, true, Some(seconds)) => Expectation::Timeout { seconds },
            _ => {
                return Err(
                    "needs exactly one kind of expectation: `expect:` and `expect-alarm:` lines, `expect-error:` lines or `expect-timeout:`".into(),
                );
            }
        };
        Ok(Self {
            path: path.to_path_buf(),
            expectation,
            alarms: alarms.unwrap_or_default(),
            on_error: on_error.unwrap_or_default(),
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
                    .map(|(symbol, _)| symbol.as_str())
                    .chain(FAILREG_WORDS)
                    .fold(Script::to_exit(), Script::read),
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
            (_, CompileOutcome::Compiled { assembly, warnings }) => match warnings {
                Some(rendered) => self.check_snapshot(rendered).map(|()| Some(assembly.as_str())),
                None => Ok(Some(assembly)),
            },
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
                    .chain(
                        FAILREG_WORDS
                            .iter()
                            .zip(self.alarms)
                            .filter(|(word, _)| !expected.iter().any(|(s, _)| s == *word))
                            .filter_map(|(&symbol, want)| match observation.value(symbol) {
                                Some(got) if got.bits() == want => None,
                                Some(got) => Some(format!("{symbol} = {:05o}, expected {want:05o}", got.bits())),
                                None => Some(format!("{symbol} wasn't read")),
                            }),
                    )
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

/// Up to three octal alarm codes, separated by spaces.
fn parse_alarms(text: &str) -> Result<[u16; 3], String> {
    let mut alarms = [0; 3];
    let codes: Vec<&str> = text.split_whitespace().collect();
    if codes.is_empty() || codes.len() > alarms.len() {
        return Err("needs one to three alarm codes".into());
    }
    for (slot, code) in alarms.iter_mut().zip(codes) {
        *slot = u16::from_str_radix(code, 8).map_err(|e| format!("{code}: {e}"))?;
    }
    Ok(alarms)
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
    use agc::Word;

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
    fn parses_the_policy() {
        assert_eq!(plan("// expect: A = 1\n").unwrap().on_error, OnError::Abort);
        let p = plan("// on-error: continue\n// expect: A = 1\n").unwrap();
        assert_eq!(p.on_error, OnError::Continue);
        assert_eq!(
            plan("// on-error: abort\n// expect: A = 1\n").unwrap().on_error,
            OnError::Abort
        );
        assert!(
            plan("// on-error: restart\n// expect: A = 1\n")
                .unwrap_err()
                .contains("abort or continue")
        );
        assert!(plan("// on-error: Continue\n// expect: A = 1\n").is_err());
        assert!(plan("// on-error: abort\n// on-error: continue\n// expect: A = 1\n").is_err());
    }

    #[test]
    fn parses_alarms() {
        let p = plan("// expect-alarm: 3005 3001\n").unwrap();
        assert_eq!(p.expectation, Expectation::Values(Vec::new()));
        assert_eq!(p.alarms, [0o3005, 0o3001, 0]);
        let p = plan("// expect: A = 1\n// expect-alarm: 03002\n").unwrap();
        assert_eq!(p.expectation, Expectation::Values(vec![("A".into(), 1)]));
        assert_eq!(p.alarms, [0o3002, 0, 0]);
        assert_eq!(plan("// expect: A = 1\n").unwrap().alarms, [0; 3]);
        assert!(plan("// expect-alarm:\n").is_err());
        assert!(plan("// expect-alarm: 1 2 3 4\n").is_err());
        assert!(plan("// expect-alarm: 9\n").is_err());
        assert!(plan("// expect-alarm: 3001\n// expect-timeout: 2\n").is_err());
    }

    #[test]
    fn a_run_leaves_failreg_as_expected() {
        let observe = |words: [u16; 3]| Observation {
            exit: Some(100),
            symbols: FAILREG_WORDS
                .iter()
                .zip(words)
                .map(|(s, w)| (s.to_string(), Word::from_bits(w)))
                .collect(),
            ..Observation::default()
        };
        let quiet = plan("// expect-alarm: 3005\n").unwrap();
        assert_eq!(quiet.check_run(&observe([0o3005, 0, 0])), Ok(()));
        let err = quiet.check_run(&observe([0o3005, 0o3001, 0])).unwrap_err();
        assert!(err.contains("FAILREG1 = 03001, expected 00000"), "{err}");
        // With no `expect-alarm:`, an alarm fails the run.
        let none = plan("// expect: A = 0\n").unwrap();
        let mut o = observe([0o3001, 0, 0]);
        o.symbols.push(("A".into(), Word::from_bits(0)));
        assert!(none.check_run(&o).unwrap_err().contains("FAILREG = 03001"));
        // An `expect:` of a FAILREG word checks that word instead.
        let named = plan("// expect: FAILREG = 63\n").unwrap();
        assert_eq!(named.check_run(&observe([0o77, 0, 0])), Ok(()));
        assert!(plan("// expect: FAILREG = 63\n// expect-alarm: 77\n").is_err());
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
