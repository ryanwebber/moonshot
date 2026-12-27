//! Parsing: lex a file, run the LALRPOP grammar over the tokens, and turn its errors into
//! diagnostics.

use lalrpop_util::{ParseError, lalrpop_mod};

use crate::{
    ast,
    diagnostic::{Code, Diagnostic, Diagnostics},
    index::to_u32,
    lexer::{self, Tok},
    source::{FileId, SourceMap, Span},
};

lalrpop_mod!(
    #[allow(clippy::all, clippy::pedantic, unused)]
    grammar,
    "/moonshot.rs"
);

/// Parses one file. The module is usable even when there are errors: statements that didn't
/// parse are `StmtKind::Error`.
pub fn parse(sources: &SourceMap, file: FileId) -> (ast::Module, Diagnostics) {
    let text = &sources.file(file).text;
    let (tokens, mut diagnostics) = lexer::lex(file, text);
    let end = to_u32(text.len());

    let mut recovered = Vec::new();
    let result = grammar::ModuleParser::new().parse(file, &mut recovered, tokens.into_iter().map(Ok::<_, ()>));
    for r in recovered {
        diagnostics.emit(syntax_error(file, end, r.error));
    }
    let module = match result {
        Ok(module) => module,
        Err(error) => {
            diagnostics.emit(syntax_error(file, end, error));
            ast::Module { items: Vec::new() }
        }
    };
    (module, diagnostics)
}

fn syntax_error(file: FileId, end: u32, error: ParseError<u32, Tok<'_>, ()>) -> Diagnostic {
    match error {
        ParseError::UnrecognizedToken {
            token: (lo, tok, hi),
            expected,
        } => Diagnostic::error(
            Code::Syntax,
            format!("unexpected `{tok}`"),
            Span::new(file, lo, hi),
            expected_text(&expected),
        ),
        ParseError::UnrecognizedEof { location, expected } => Diagnostic::error(
            Code::Syntax,
            "unexpected end of file",
            Span::new(file, location.min(end), location.min(end)),
            expected_text(&expected),
        ),
        ParseError::ExtraToken { token: (lo, tok, hi) } => Diagnostic::error(
            Code::Syntax,
            format!("unexpected `{tok}`"),
            Span::new(file, lo, hi),
            "expected nothing more",
        ),
        // Our lexer reports its own errors and never hands the parser an invalid token.
        ParseError::InvalidToken { location } => {
            Diagnostic::unlabelled(Code::Syntax, "invalid token", Span::new(file, location, location))
        }
        ParseError::User { error: () } => unreachable!("the grammar raises no errors of its own"),
    }
}

/// "expected `;`", "expected `)` or `,`", "expected one of `a`, `b` or `c`".
fn expected_text(expected: &[String]) -> String {
    let names: Vec<String> = expected
        .iter()
        .map(|name| match name.trim_matches('"') {
            "identifier" => "a name".to_string(),
            "number" => "a number".to_string(),
            other => format!("`{other}`"),
        })
        .collect();
    match names.as_slice() {
        [] => String::new(),
        [one] => format!("expected {one}"),
        [init @ .., last] if init.len() == 1 => format!("expected {} or {last}", init[0]),
        [init @ .., last] => format!("expected one of {} or {last}", init.join(", ")),
    }
}

#[cfg(test)]
mod tests {
    use super::*;

    fn parse_text(text: &str) -> (ast::Module, Vec<String>) {
        let mut sources = SourceMap::new();
        let file = sources.add("test.moon", text);
        let (module, diagnostics) = parse(&sources, file);
        let messages = diagnostics
            .iter()
            .map(|d| {
                format!(
                    "{}: {} ({})",
                    sources.location(d.primary.span),
                    d.message,
                    d.primary.text.as_deref().unwrap_or_default()
                )
            })
            .collect();
        (module, messages)
    }

    #[test]
    fn parses_states_and_subs() {
        let (module, errors) = parse_text(indoc::indoc! {"
            state main (x: WORD) [ y: WORD = 2; ] {
                let z: WORD = x + y + f(a: 1, b: (2 + 3));
                @asm CAE (z);
                @asm TC EXIT;
                $tests::exit_with(value: z);
                return;
            }

            sub f(a: WORD, b: WORD,) -> WORD {
                return a + b;
            }
        "});
        assert!(errors.is_empty(), "{errors:?}");
        assert_eq!(module.items.len(), 2);
        let ast::ItemKind::State { body, values, .. } = &module.items[0].kind else {
            panic!("not a state")
        };
        assert_eq!(values.len(), 1);
        assert_eq!(body.stmts.len(), 5);
        assert!(matches!(module.items[1].kind, ast::ItemKind::Sub { ret: Some(_), .. }));
    }

    #[test]
    fn every_node_has_a_span() {
        let (module, _) = parse_text("sub f() -> WORD {\n    return a + 12;\n}\n");
        let ast::ItemKind::Sub { body, .. } = &module.items[0].kind else {
            panic!()
        };
        let ast::StmtKind::Return(Some(expr)) = &body.stmts[0].kind else {
            panic!()
        };
        assert_eq!((expr.span.lo, expr.span.hi), (29, 35)); // `a + 12`
        assert_eq!((body.stmts[0].span.lo, body.stmts[0].span.hi), (22, 35)); // `return a + 12`
        assert_eq!((module.items[0].span.lo, module.items[0].span.hi), (0, 38));
    }

    #[test]
    fn addition_is_left_associative() {
        let (module, _) = parse_text("sub f() { 1 + 2 + 3; }");
        let ast::ItemKind::Sub { body, .. } = &module.items[0].kind else {
            panic!()
        };
        let ast::StmtKind::Expr(expr) = &body.stmts[0].kind else {
            panic!()
        };
        let ast::ExprKind::Binary { lhs, rhs, .. } = &expr.kind else {
            panic!()
        };
        assert!(matches!(lhs.kind, ast::ExprKind::Binary { .. }));
        assert!(matches!(rhs.kind, ast::ExprKind::Number(ref n) if n == "3"));
    }

    #[test]
    fn reports_several_errors() {
        let (_, errors) = parse_text("state main () [] {\n    goto x;\n    let = 3;\n    f(a: 1);\n}\n");
        assert_eq!(
            errors,
            vec![
                "test.moon:2:5: unexpected `goto` (expected one of `let`, `return`, `@asm`, `(`, `}`, a name or a number)",
                "test.moon:3:9: unexpected `=` (expected a name)",
            ]
        );
    }

    #[test]
    fn reports_unexpected_end_of_file() {
        let (_, errors) = parse_text("sub f() {");
        assert_eq!(
            errors,
            vec![
                "test.moon:1:10: unexpected end of file (expected one of `let`, `return`, `@asm`, `(`, `}`, a name or a number)"
            ]
        );
    }

    #[test]
    fn prog_and_inc_are_gone() {
        let (_, errors) = parse_text("inc \"x\" as y\n");
        assert_eq!(errors[0], "test.moon:1:5: unexpected character `\"` (not part of any token)");
        let (_, errors) = parse_text("prog { }\n");
        assert_eq!(errors, vec!["test.moon:1:1: unexpected `prog` (expected `state` or `sub`)"]);
    }
}
