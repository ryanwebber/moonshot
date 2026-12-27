//! How errors render. The wording and the carets are reviewed here until the harness's
//! `.stderr` snapshots (phase 0c) take over.

use compiler::{Options, compile};
use indoc::indoc;
use syntax::SourceMap;

fn render(text: &str) -> String {
    let mut sources = SourceMap::new();
    let entry = sources.add("main.moon", text);
    compile(sources, entry, Options::default()).render_diagnostics()
}

#[test]
fn errors_in_several_functions_are_all_reported() {
    let text = indoc! {"
        state main () [] {
            $tests::exit_with(value: missing);
        }

        sub f() -> int {
            return g();
        }
    "};
    assert_eq!(
        render(text),
        indoc! {"
            error[E0104]: unknown name `missing`
             --> main.moon:2:30
              |
            2 |     $tests::exit_with(value: missing);
              |                              ^^^^^^^ not a parameter or a `let` in scope

            error[E0105]: unknown sub `g`
             --> main.moon:6:12
              |
            6 |     return g();
              |            ^ nothing by this name to call

            error: could not compile: 2 errors
        "}
    );
}

#[test]
fn recursion_points_at_every_call_in_the_cycle() {
    let text = indoc! {"
        state main () [] {
            $tests::exit_with(value: even(n: 1)); done;
        }

        sub even(n: int) -> int {
            return odd(n: n);
        }

        sub odd(n: int) -> int {
            return even(n: n);
        }
    "};
    assert_eq!(
        render(text),
        indoc! {"
            error[E0401]: recursion isn't supported: even -> odd -> even
              --> main.moon:10:12
               |
             6 |     return odd(n: n);
               |            --------- `even` calls `odd` here
            ...
            10 |     return even(n: n);
               |            ^^^^^^^^^^ `odd` calls `even` here
               |
               = note: each sub has one static workspace, so it can't be called again while it's running

            error: could not compile: 1 error
        "}
    );
}

#[test]
fn a_syntax_error_stops_before_resolution() {
    let text = indoc! {"
        state main () [] {
            goto other;
            $tests::exit_with(value: missing);
        }
    "};
    let rendered = render(text);
    assert!(rendered.starts_with("error[E0002]: unexpected `goto`"), "{rendered}");
    assert!(!rendered.contains("E0104"), "{rendered}");
}
