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

/// "expected `;`", "expected `)` or `,`", "expected one of `a`, `b` or `c`". When every token
/// that can start a statement (or an expression) is expected, they're named as one.
fn expected_text(expected: &[String]) -> String {
    const EXPRESSION: &[&str] = &["identifier", "number", "(", "[", "-", "~", "not", "true", "false", "commit"];
    const STATEMENT: &[&str] = &[
        "let", "var", "return", "done", "goto", "exit", "@asm", "if", "for", "while", "match",
    ];
    let tokens: Vec<&str> = expected.iter().map(|name| name.trim_matches('"')).collect();
    let has_all = |group: &[&str]| group.iter().all(|t| tokens.contains(t));
    let (group, members): (Option<&str>, Vec<&str>) = if has_all(EXPRESSION) && has_all(STATEMENT) {
        (Some("a statement"), [EXPRESSION, STATEMENT].concat())
    } else if has_all(EXPRESSION) {
        (Some("an expression"), EXPRESSION.to_vec())
    } else {
        (None, Vec::new())
    };
    let names: Vec<String> = group
        .map(str::to_string)
        .into_iter()
        .chain(tokens.iter().filter(|t| !members.contains(t)).map(|name| match *name {
            "identifier" => "a name".to_string(),
            "number" => "a number".to_string(),
            other => format!("`{other}`"),
        }))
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
            state main (x: int, y: int,) {
                let z: int = x + y + f(a: 1, b: (2 + 3));
                @asm CAE (z);
                @asm TC EXIT;
                $tests::exit_with(value: z);
                return;
            }

            sub f(a: int, b: int,) -> int {
                return a + b;
            }
        "});
        assert!(errors.is_empty(), "{errors:?}");
        assert_eq!(module.items.len(), 2);
        let ast::ItemKind::State { body, params, .. } = &module.items[0].kind else {
            panic!("not a state")
        };
        assert_eq!(params.len(), 2);
        assert_eq!(body.stmts.len(), 5);
        assert!(matches!(module.items[1].kind, ast::ItemKind::Sub { ret: Some(_), .. }));
    }

    #[test]
    fn parses_jobs() {
        let (module, errors) = parse_text(indoc::indoc! {"
            job ROD(priority: 12, on_error: OnError::Restart) {
                state start () { goto hold; }
                sub f() {}
            }
        "});
        assert!(errors.is_empty(), "{errors:?}");
        let ast::ItemKind::Job { header, items, .. } = &module.items[0].kind else {
            panic!("not a job")
        };
        assert_eq!(header.len(), 2);
        assert!(matches!(
            items[..],
            [
                ast::Item {
                    kind: ast::ItemKind::State { .. },
                    ..
                },
                ast::Item {
                    kind: ast::ItemKind::Sub { .. },
                    ..
                },
            ]
        ));
    }

    #[test]
    fn parses_tasks() {
        let (module, errors) = parse_text(indoc::indoc! {"
            task TICK(every: 2cs, on_error: OnError::Continue) {
                sub run() {}
            }
            task STAMP {
                sub run() {}
                sub helper() {}
            }
        "});
        assert!(errors.is_empty(), "{errors:?}");
        let [tick, stamp] = &module.items[..] else {
            panic!("not two items")
        };
        let ast::ItemKind::Task { header, items, .. } = &tick.kind else {
            panic!("not a task")
        };
        assert_eq!((header.len(), items.len()), (2, 1));
        let ast::ItemKind::Task { header, items, .. } = &stamp.kind else {
            panic!("not a task")
        };
        assert_eq!((header.len(), items.len()), (0, 2));
    }

    #[test]
    fn parses_programs() {
        let (module, errors) = parse_text(indoc::indoc! {"
            program P63(number: 63, abort: SAFE) { SERVICER, BRAKING, }
            program P00(number: 0) {}
        "});
        assert!(errors.is_empty(), "{errors:?}");
        let [p63, p00] = &module.items[..] else {
            panic!("not two items")
        };
        let ast::ItemKind::Program { header, roots, .. } = &p63.kind else {
            panic!("not a program")
        };
        let roots: Vec<_> = roots.iter().map(|r| r.name.as_str()).collect();
        assert_eq!((header.len(), roots), (2, vec!["SERVICER", "BRAKING"]));
        let ast::ItemKind::Program { header, roots, .. } = &p00.kind else {
            panic!("not a program")
        };
        assert_eq!((header.len(), roots.len()), (1, 0));
    }

    #[test]
    fn parses_gotos() {
        let (module, errors) = parse_text(indoc::indoc! {"
            state main () {
                goto s(a: 1, b: 2);
                goto s(a: 1, ..);
                goto s(..);
            }
        "});
        assert!(errors.is_empty(), "{errors:?}");
        let ast::ItemKind::State { body, .. } = &module.items[0].kind else {
            panic!("not a state")
        };
        let gotos: Vec<_> = body
            .stmts
            .iter()
            .map(|s| match &s.kind {
                ast::StmtKind::Goto { args, rest, .. } => (args.len(), rest.is_some()),
                _ => panic!("not a goto"),
            })
            .collect();
        assert_eq!(gotos, [(2, false), (1, true), (0, true)]);
    }

    #[test]
    fn every_node_has_a_span() {
        let (module, _) = parse_text("sub f() -> int {\n    return a + 12;\n}\n");
        let ast::ItemKind::Sub { body, .. } = &module.items[0].kind else {
            panic!()
        };
        let ast::StmtKind::Return(Some(expr)) = &body.stmts[0].kind else {
            panic!()
        };
        assert_eq!((expr.span.lo, expr.span.hi), (28, 34)); // `a + 12`
        assert_eq!((body.stmts[0].span.lo, body.stmts[0].span.hi), (21, 34)); // `return a + 12`
        assert_eq!((module.items[0].span.lo, module.items[0].span.hi), (0, 37));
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
        assert!(matches!(rhs.kind, ast::ExprKind::Number(ref n) if n.value.digits == 3));
    }

    #[test]
    fn reports_several_errors() {
        let (_, errors) = parse_text("state main () {\n    goto 5;\n    let = 3;\n    f(a: 1);\n}\n");
        assert_eq!(
            errors,
            vec![
                "test.moon:2:10: unexpected `5` (expected a name)",
                "test.moon:3:9: unexpected `=` (expected a name)",
            ]
        );
    }

    #[test]
    fn reports_unexpected_end_of_file() {
        let (_, errors) = parse_text("sub f() {");
        assert_eq!(
            errors,
            vec!["test.moon:1:10: unexpected end of file (expected a statement or `}`)"]
        );
    }

    fn only_stmt(text: &str) -> ast::StmtKind {
        let (module, errors) = parse_text(&format!("sub f() {{ {text} }}"));
        assert!(errors.is_empty(), "{errors:?}");
        let ast::ItemKind::Sub { body, .. } = &module.items[0].kind else {
            panic!()
        };
        assert_eq!(body.stmts.len(), 1, "{text}");
        body.stmts[0].kind.clone()
    }

    /// A path as written.
    fn path_shape(p: &ast::Path) -> String {
        let parts = [&p.enum_module, &p.module].into_iter().flatten().chain([&p.name]);
        parts.map(|i| i.name.as_str()).collect::<Vec<_>>().join("::")
    }

    /// The pattern as written.
    fn pattern_shape(p: &ast::Pattern) -> String {
        match &p.kind {
            ast::PatternKind::Wild => "_".to_string(),
            ast::PatternKind::Bool(b) => b.to_string(),
            ast::PatternKind::Path(p) => path_shape(p),
            ast::PatternKind::Apply { path: p, inner } => format!("{}({})", path_shape(p), pattern_shape(inner)),
        }
    }

    fn shape(expr: &ast::Expr) -> String {
        match &expr.kind {
            ast::ExprKind::Number(n) => format!("{}{}", if n.approx { "~" } else { "" }, n.value.digits),
            ast::ExprKind::Bool(b) => b.to_string(),
            ast::ExprKind::Name(p) => path_shape(p),
            ast::ExprKind::Call { callee, args } => {
                let args: Vec<String> = args.iter().map(|a| shape(&a.value)).collect();
                format!("{}({})", callee.name.name, args.join(", "))
            }
            ast::ExprKind::Commit { callee, args } => {
                let args: Vec<String> = args.iter().map(|a| shape(&a.value)).collect();
                format!("(commit {}({}))", callee.name.name, args.join(", "))
            }
            ast::ExprKind::Unary { op, operand } => {
                let op = if *op == ast::UnOp::Neg { "-" } else { "not " };
                format!("({op}{})", shape(operand))
            }
            ast::ExprKind::Binary { op, lhs, rhs } => format!("({} {} {})", shape(lhs), op.as_str(), shape(rhs)),
            ast::ExprKind::Match { scrutinee, arms } => {
                let arms: Vec<String> = arms
                    .iter()
                    .map(|a| {
                        let pattern = pattern_shape(&a.pattern);
                        let body = match &a.body {
                            ast::ArmBody::Expr(e) => shape(e),
                            ast::ArmBody::Block(b) => format!("{{{}}}", b.stmts.len()),
                        };
                        format!("{pattern} => {body}")
                    })
                    .collect();
                format!("match {} {{ {} }}", shape(scrutinee), arms.join(", "))
            }
            ast::ExprKind::Field { base, field } => format!("{}.{}", shape(base), field.name),
            ast::ExprKind::Record { ty, fields } => {
                let fields: Vec<String> = fields
                    .iter()
                    .map(|f| format!("{}: {}", f.name.name, shape(&f.value)))
                    .collect();
                format!("{} {{ {} }}", ty.name, fields.join(", "))
            }
            ast::ExprKind::Cast { expr, ty } => format!("({} as {})", shape(expr), type_shape(ty)),
            ast::ExprKind::Index { base, index } => format!("{}[{}]", shape(base), shape(index)),
            ast::ExprKind::Vector(components) => {
                let components: Vec<String> = components.iter().map(shape).collect();
                format!("[{}]", components.join(", "))
            }
        }
    }

    fn type_shape(ty: &ast::TypeRef) -> String {
        let args: Vec<String> = ty
            .args
            .iter()
            .map(|a| match a {
                ast::TypeArg::Name(n) => n.name.clone(),
                ast::TypeArg::Minus { name, number } => format!("{}-{}", name.name, number.value.digits),
                ast::TypeArg::Unit(unit) => unit.to_string(),
                ast::TypeArg::Type(ty) => type_shape(ty),
            })
            .collect();
        let base = match &ty.module {
            Some(m) => format!("{}::{}", m.name, ty.name.name),
            None => ty.name.name.clone(),
        };
        let name = if args.is_empty() {
            base
        } else {
            format!("{base}<{}>", args.join(", "))
        };
        match &ty.range {
            Some(range) => format!("{name} in {}..{}", shape(&range.lo), shape(&range.hi)),
            None => name,
        }
    }

    fn expr_shape(text: &str) -> String {
        match only_stmt(&format!("{text};")) {
            ast::StmtKind::Expr(e) => shape(&e),
            other => panic!("not an expression: {other:?}"),
        }
    }

    #[test]
    fn parses_another_modules_types_and_variants() {
        assert_eq!(expr_shape("$pinball::Key::Enter"), "$pinball::Key::Enter");
        assert_eq!(expr_shape("Key::Enter == $pinball::key()"), "(Key::Enter == key())");
        assert_eq!(expr_shape("x as $m::T"), "(x as $m::T)");
        assert_eq!(
            expr_shape("(match k { $pinball::Key::Enter => 1, _ => 2 })"),
            "match k { $pinball::Key::Enter => 1, _ => 2 }"
        );
        let ast::StmtKind::Let { ty: Some(ty), .. } = only_stmt("let k: Option<$pinball::Key> = None;") else {
            panic!("not a typed let")
        };
        assert_eq!(type_shape(&ty), "Option<$pinball::Key>");
        let (module, errors) = parse_text("sub f(k: $pinball::Key) -> $pinball::Key { return k; }");
        assert!(errors.is_empty(), "{errors:?}");
        let ast::ItemKind::Sub {
            params, ret: Some(ret), ..
        } = &module.items[0].kind
        else {
            panic!()
        };
        assert_eq!(
            (type_shape(&params[0].ty), type_shape(ret)),
            ("$pinball::Key".to_string(), "$pinball::Key".to_string())
        );
        // A call or a goto names a module's sub or state, never an enum's.
        assert!(!parse_text("sub f() { $m::E::g(); }").1.is_empty());
    }

    #[test]
    fn parses_commit_and_effects() {
        assert_eq!(expr_shape("commit f(a) + 1"), "((commit f(a)) + 1)");
        assert_eq!(expr_shape("x + commit f()"), "(x + (commit f()))");
        let ast::StmtKind::Commit(block) = only_stmt("commit { f(); g(); }") else {
            panic!("not a commit block")
        };
        assert_eq!(block.stmts.len(), 2);
        let (module, errors) = parse_text("sub f(x: int) once -> int { return x; }\nsub g() once {}\nsub h() {}");
        assert!(errors.is_empty(), "{errors:?}");
        let effects: Vec<Vec<String>> = module
            .items
            .iter()
            .map(|item| match &item.kind {
                ast::ItemKind::Sub { effects, .. } => effects.iter().map(|e| e.name.clone()).collect(),
                _ => panic!(),
            })
            .collect();
        assert_eq!(effects, vec![vec!["once".to_string()], vec!["once".to_string()], vec![]]);
    }

    #[test]
    fn precedence_follows_rust_with_word_operators() {
        assert_eq!(expr_shape("a + b * c - d / e"), "((a + (b * c)) - (d / e))");
        assert_eq!(expr_shape("-a * b"), "((-a) * b)");
        assert_eq!(expr_shape("- -a"), "(-(-a))");
        assert_eq!(expr_shape("-a as int"), "((-a) as int)");
        assert_eq!(expr_shape("a * b as sp<B3>"), "(a * (b as sp<B3>))");
        assert_eq!(expr_shape("a as dp<B-6> as sp<B1>"), "((a as dp<B-6>) as sp<B1>)");
        assert_eq!(expr_shape("a + 1 < b - 2"), "((a + 1) < (b - 2))");
        assert_eq!(
            expr_shape("not a < b and c or d == e and true"),
            "(((not (a < b)) and c) or ((d == e) and true))"
        );
        assert_eq!(expr_shape("(a as sp<B3>) < b"), "((a as sp<B3>) < b)");
        assert_eq!(expr_shape("a as sp<B3> > b"), "((a as sp<B3>) > b)");
        assert_eq!(expr_shape("f(1, x: 2 + 3)"), "f(1, (2 + 3))");
    }

    #[test]
    fn match_arms_take_values_and_blocks() {
        // A block arm needs no comma; an expression arm needs one unless it's last.
        assert_eq!(
            expr_shape("f(x: match p { E::A => { g(); } E::B => 1 + 2, _ => match q { true => a, false => b } })"),
            "f(match p { E::A => {1}, E::B => (1 + 2), _ => match q { true => a, false => b } })"
        );
        assert_eq!(
            expr_shape("f(x: match r { Some(Phase::A) => 1, Some(v) => v, None => 0 })"),
            "f(match r { Some(Phase::A) => 1, Some(v) => v, None => 0 })"
        );
        assert!(matches!(
            only_stmt("let x = match p { _ => 1, };"),
            ast::StmtKind::Let {
                init: ast::Expr {
                    kind: ast::ExprKind::Match { .. },
                    ..
                },
                ..
            }
        ));
        // A `match` statement needs no `;`, and `_` alone is the wildcard, not a name.
        let (module, errors) = parse_text("sub f() { match p { _a => { } } return match p { _ => 1 }; }");
        assert!(errors.is_empty(), "{errors:?}");
        let ast::ItemKind::Sub { body, .. } = &module.items[0].kind else {
            panic!()
        };
        let ast::StmtKind::Expr(ast::Expr {
            kind: ast::ExprKind::Match { arms, .. },
            ..
        }) = &body.stmts[0].kind
        else {
            panic!()
        };
        assert!(matches!(&arms[0].pattern.kind, ast::PatternKind::Path(p) if p.name.name == "_a"));
        assert!(matches!(body.stmts[1].kind, ast::StmtKind::Return(Some(_))));
        let (_, errors) = parse_text("sub f() { match p { _ => 1 _ => 2 } }");
        assert_eq!(errors.len(), 1, "{errors:?}");
    }

    #[test]
    fn consts_have_a_type_and_a_value() {
        let (module, errors) = parse_text("const A: sp<B3, m/s> = -1.5m/s; const B: int = A;");
        assert!(errors.is_empty(), "{errors:?}");
        let ast::ItemKind::Const { name, ty, value } = &module.items[0].kind else {
            panic!()
        };
        assert_eq!((name.name.as_str(), ty.name.name.as_str()), ("A", "sp"));
        assert!(matches!(value.kind, ast::ExprKind::Unary { op: ast::UnOp::Neg, .. }));
        assert!(matches!(
            &module.items[1].kind,
            ast::ItemKind::Const {
                value: ast::Expr {
                    kind: ast::ExprKind::Name(_),
                    ..
                },
                ..
            }
        ));
        let (_, errors) = parse_text("const A = 1;");
        assert_eq!(errors, vec!["test.moon:1:9: unexpected `=` (expected `:`)"]);
    }

    #[test]
    fn records_have_fields_read_with_a_dot() {
        let (module, errors) = parse_text("type V = { x: int, y: sp<B3>, };");
        assert!(errors.is_empty(), "{errors:?}");
        let ast::ItemKind::Type {
            def: ast::TypeDef::Record(fields),
            ..
        } = &module.items[0].kind
        else {
            panic!()
        };
        let names: Vec<&str> = fields.iter().map(|f| f.name.name.as_str()).collect();
        assert_eq!(names, ["x", "y"]);
        assert_eq!(expr_shape("a.b.c + V { x: 1, y: a.y }.x"), "(a.b.c + V { x: 1, y: a.y }.x)");
        assert_eq!(expr_shape("-a.b"), "(-a.b)");
        let ast::StmtKind::Assign { target, value } = only_stmt("a.b = c;") else {
            panic!()
        };
        assert_eq!((shape(&target), shape(&value)), ("a.b".to_string(), "c".to_string()));
    }

    #[test]
    fn comparisons_do_not_chain() {
        let (_, errors) = parse_text("sub f() { a < b < c; }");
        assert_eq!(
            errors,
            vec!["test.moon:1:17: unexpected `<` (expected one of `and`, `or`, `+`, `-` or `;`)"]
        );
    }

    #[test]
    fn statements_with_blocks_need_no_semicolon() {
        let (module, errors) = parse_text(indoc::indoc! {"
            state main () {
                var i: int = 0;
                let n = 3;
                i = i + 1;
                if i < n { i = 0; } else if i == n { done; } else { i = 1; }
                for k in 1..n + 1 { i = i + k; }
                while i > 0 bound 10 { i = i - 1; } else { done; }
                while true bound 2 { }
                goto main();
                goto count(from: n - 1);
                done;
            }
        "});
        assert!(errors.is_empty(), "{errors:?}");
        let ast::ItemKind::State { body, .. } = &module.items[0].kind else {
            panic!()
        };
        let kinds: Vec<&ast::StmtKind> = body.stmts.iter().map(|s| &s.kind).collect();
        assert!(matches!(
            kinds.as_slice(),
            [
                ast::StmtKind::Let {
                    binding: ast::Binding::Var,
                    ty: Some(_),
                    ..
                },
                ast::StmtKind::Let {
                    binding: ast::Binding::Let,
                    ty: None,
                    ..
                },
                ast::StmtKind::Assign { .. },
                ast::StmtKind::If { else_: Some(_), .. },
                ast::StmtKind::For { .. },
                ast::StmtKind::While { else_: Some(_), .. },
                ast::StmtKind::While { else_: None, .. },
                ast::StmtKind::Goto { .. },
                ast::StmtKind::Goto { .. },
                ast::StmtKind::Done,
            ]
        ));
        // `else if` is an `else` block holding one `if`.
        let ast::StmtKind::If { else_: Some(else_), .. } = kinds[3] else {
            panic!()
        };
        assert!(matches!(
            else_.stmts.as_slice(),
            [ast::Stmt {
                kind: ast::StmtKind::If { else_: Some(_), .. },
                ..
            }]
        ));
    }

    #[test]
    fn numbers_keep_their_unit() {
        let ast::StmtKind::Expr(e) = only_stmt("2.50m/s;") else {
            panic!()
        };
        let ast::ExprKind::Number(n) = e.kind else { panic!() };
        assert_eq!(
            n.value,
            ast::Decimal {
                digits: 250,
                frac_digits: 2
            }
        );
        let unit = n.unit.unwrap();
        assert_eq!((unit.to_string().as_str(), unit.span.lo, unit.span.hi), ("m/s", 14, 17));
        let names: Vec<_> = unit
            .terms
            .iter()
            .map(|t| (t.op, t.name.name.as_str(), t.name.span.lo))
            .collect();
        assert_eq!(names, [(ast::UnitOp::Mul, "m", 14), (ast::UnitOp::Div, "s", 16)]);
    }

    #[test]
    fn a_tilde_marks_a_number_approximate() {
        // `sub f() { ` is 10 bytes: the `~` is at 10, the unit at 14.
        let ast::StmtKind::Expr(e) = only_stmt("~0.1m/s;") else {
            panic!()
        };
        let ast::ExprKind::Number(n) = e.kind else { panic!() };
        assert!(n.approx);
        assert_eq!((n.span.lo, n.span.hi), (10, 17));
        assert_eq!(n.unit.unwrap().span.lo, 14);
        assert_eq!(expr_shape("~0.1 * a"), "(~1 * a)");
        // Before or after the minus.
        assert_eq!(expr_shape("~-0.1"), "(-~1)");
        assert_eq!(expr_shape("-~0.1"), "(-~1)");
    }

    #[test]
    fn types_take_a_unit_after_the_scale() {
        assert_eq!(expr_shape("a as sp<B9, m/s2>"), "(a as sp<B9, m/s2>)");
        assert_eq!(expr_shape("a as dp<B24, m>"), "(a as dp<B24, m>)");
        assert_eq!(expr_shape("a as sp<B4, kg*m/s2>"), "(a as sp<B4, kg*m/s2>)");
        assert_eq!(expr_shape("a as sp<B0, 1/s>"), "(a as sp<B0, 1/s>)");
    }

    #[test]
    fn a_cast_type_can_be_ranged() {
        assert_eq!(expr_shape("a as int in 0..7"), "(a as int in 0..7)");
        assert_eq!(
            expr_shape("a as sp<B9, m/s> in -10.0m/s .. 1.0m/s"),
            "(a as sp<B9, m/s> in (-100)..10)"
        );
        // The range's ends are prefix expressions: what follows them applies to the cast.
        assert_eq!(expr_shape("a as int in 0..7 * b"), "((a as int in 0..7) * b)");
        assert_eq!(expr_shape("a as int in 0..7 as sp<B3>"), "((a as int in 0..7) as sp<B3>)");
        assert_eq!(expr_shape("a as int in 0..7 < b"), "((a as int in 0..7) < b)");
    }

    #[test]
    fn vecs_have_literals_and_components() {
        assert_eq!(expr_shape("[a, -1, b.c[2]] [0]"), "[a, (-1), b.c[2]][0]");
        assert_eq!(expr_shape("-v[i + 1] * 2"), "((-v[(i + 1)]) * 2)");
        assert_eq!(expr_shape("a as vec<sp<B9, m/s>>"), "(a as vec<sp<B9, m/s>>)");
        assert_eq!(expr_shape("a as Option<vec<dp<B-3>>>"), "(a as Option<vec<dp<B-3>>>)");
        let ast::StmtKind::Assign { target, .. } = only_stmt("v[1] = c;") else {
            panic!()
        };
        assert_eq!(shape(&target), "v[1]");
    }
}
