//! Every diagnostic code is documented and tested: `docs/diagnostics.md` has a row for it, and
//! each test that row names exists and reports it: a program in tests/programs, or, written
//! `file::name`, a test in crates/compiler/tests whose program is too large to keep as a file.

use std::{fs, path::Path};

use syntax::Code;

const REPO_ROOT: &str = concat!(env!("CARGO_MANIFEST_DIR"), "/../..");

/// The rows of the code table: each code, and the tests its row names.
fn documented() -> Vec<(String, Vec<String>)> {
    let doc = fs::read_to_string(Path::new(REPO_ROOT).join("docs/diagnostics.md")).expect("docs/diagnostics.md");
    doc.lines()
        .filter_map(|line| {
            let cells: Vec<&str> = line.split('|').map(str::trim).collect();
            // "| E0201 | rule | `test`, `test` |" splits into ["", code, rule, tests, ""].
            let code = cells
                .get(1)
                .filter(|c| (c.starts_with('E') || c.starts_with('W')) && c.len() == 5)?;
            let tests = cells.get(3).map_or(Vec::new(), |t| {
                t.split(',').map(|name| name.trim().trim_matches('`').to_string()).collect()
            });
            Some((code.to_string(), tests))
        })
        .collect()
}

#[test]
fn every_code_is_documented_and_tested() {
    let rows = documented();
    let programs = Path::new(REPO_ROOT).join("tests/programs");
    for code in Code::ALL {
        let code = code.as_str();
        let Some((_, tests)) = rows.iter().find(|(c, _)| c == code) else {
            panic!("{code} has no row in docs/diagnostics.md");
        };
        assert!(!tests.is_empty(), "{code}'s row in docs/diagnostics.md names no test");
        let tag = format!("[{code}]");
        for test in tests {
            let reports = if let Some((file, name)) = test.split_once("::") {
                let path = Path::new(REPO_ROOT).join(format!("crates/compiler/tests/{file}.rs"));
                let source = fs::read_to_string(&path).unwrap_or_else(|_| panic!("{code}'s test {test}: no {}", path.display()));
                let start = source
                    .find(&format!("fn {name}()"))
                    .unwrap_or_else(|| panic!("{code}'s test {test} isn't in {}", path.display()));
                let body = &source[start..];
                let end = body.find("\n}\n").map_or(body.len(), |end| end + 2);
                body[..end].contains(&tag)
            } else {
                let source = fs::read_to_string(programs.join(format!("{test}.moon")))
                    .unwrap_or_else(|_| panic!("{code}'s test {test} isn't in tests/programs"));
                let stderr = fs::read_to_string(programs.join(format!("{test}.stderr"))).unwrap_or_default();
                source.contains(&tag) || stderr.contains(&tag)
            };
            assert!(reports, "{code}'s test {test} doesn't report {code}");
        }
    }
}

#[test]
fn every_documented_code_exists() {
    for (code, _) in documented() {
        assert!(
            Code::ALL.iter().any(|c| c.as_str() == code),
            "docs/diagnostics.md lists {code}, which the compiler doesn't have"
        );
    }
}

#[test]
fn codes_are_unique_and_in_order() {
    let texts: Vec<&str> = Code::ALL.iter().map(|c| c.as_str()).collect();
    let mut sorted = texts.clone();
    sorted.sort_unstable();
    sorted.dedup();
    assert_eq!(texts, sorted);
}
