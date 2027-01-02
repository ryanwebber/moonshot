//! The LIR peephole (lir::peephole) on small programs: the code each rewrite leaves, in the LIR
//! dump of one body.

use compiler::{Options, Stage, compile};
use syntax::SourceMap;

/// The instructions of the body whose header line names `body`, one a line, trimmed.
fn lir_of(source: &str, body: &str) -> Vec<String> {
    let mut sources = SourceMap::new();
    let entry = sources.add("main.moon", source);
    let c = compile(sources, entry, Options::default());
    assert!(!c.has_errors(), "{}", c.render_diagnostics());
    let dump = c.dump(Stage::Lir).expect("compiled");
    let header = format!(" {body}  //");
    let lines: Vec<&str> = dump.lines().collect();
    let start = lines
        .iter()
        .position(|l| l.contains(&header))
        .unwrap_or_else(|| panic!("no {body}:\n{dump}"));
    lines[start + 1..]
        .iter()
        .take_while(|l| l.starts_with("  "))
        .map(|l| l.trim().to_string())
        .filter(|l| !l.ends_with(':'))
        .collect()
}

/// `b`'s constant is stored straight into `r`, which `ADS` adds `a` to: no copy of `b`.
#[test]
fn a_temporary_copied_once_is_written_where_the_copy_goes() {
    let code = lir_of(
        "state main () {\n    var a: int = 5;\n    var b: int = 7;\n    let r: int = wrap(a + b);\n    done;\n}\n",
        "state main",
    );
    let sum: Vec<&str> = code
        .iter()
        .map(String::as_str)
        .skip_while(|l| !l.starts_with("CAF k1"))
        .collect();
    assert_eq!(sum[..4], ["CAF k1", "XCH i0.s2", "CAE i0.s0", "ADS i0.s2"], "{code:#?}");
}

/// A value stored and loaded straight back stays in A: no `XCH t` `CAE t` left anywhere.
#[test]
fn a_store_and_its_load_back_go() {
    let code = lir_of(
        "state main () {\n    var a: int = 5;\n    var b: int = 7;\n    let c: int = a + b;\n    let d: int = c + a;\n    \
         $tests::set_raw(slot: 0, value: d);\n    done;\n}\n",
        "state main",
    );
    for pair in code.windows(2) {
        let (x, y) = (&pair[0], &pair[1]);
        let stored = x.strip_prefix("XCH ").or_else(|| x.strip_prefix("TS "));
        assert!(
            stored.is_none_or(|t| y.strip_prefix("CAE ") != Some(t)),
            "{x} then {y}:\n{code:#?}"
        );
    }
}

/// A body with `@asm` in it is the programmer's: the peephole leaves its copies.
#[test]
fn a_body_with_asm_is_left_as_it_is() {
    let source = "state main () {\n    var a: int = 5;\n    var b: int = 7;\n    let r: int = wrap(a + b);\n    \
                  commit {\n        @asm CA (r);\n    }\n    done;\n}\n";
    let code = lir_of(source, "state main");
    let copies = code
        .windows(2)
        .filter(|w| w[0].starts_with("XCH ") && w[1].starts_with("CAE "))
        .count()
        + code
            .windows(2)
            .filter(|w| w[0].starts_with("CAE ") && w[1].starts_with("XCH "))
            .count();
    assert!(copies > 0, "the copies lowering leaves are gone:\n{code:#?}");
}
