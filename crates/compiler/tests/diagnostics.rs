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
        state main () {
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
        state main () {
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
        state main () {
            let x = ;
            $tests::exit_with(value: missing);
        }
    "};
    let rendered = render(text);
    assert!(rendered.starts_with("error[E0002]: unexpected `;`"), "{rendered}");
    assert!(!rendered.contains("E0104"), "{rendered}");
}

/// A chain of `states` states after `main`, each going to the next, the last `done`.
fn chain(states: usize) -> String {
    let mut text = String::from("state main () { goto s1; }\n");
    for i in 1..states {
        text.push_str(&format!("state s{i} () {{ goto s{}; }}\n", i + 1));
    }
    text.push_str(&format!("state s{states} () {{ done; }}\n"));
    text
}

/// A job's resume word holds its restart point's number, which stays below `JSNEW`: 8191 points
/// compile, `MAIN.start` and `main` among them, and the 8192nd is an error at the state that has
/// it, never a word that wraps.
#[test]
fn a_job_has_at_most_8191_restart_points() {
    assert_eq!(render(&chain(8189)), "");
    let rendered = render(&chain(8190));
    assert_eq!(
        rendered,
        indoc! {"
            error[E0817]: the job `MAIN` has 8192 restart points, and a job has at most 8191
                --> main.moon:8191:7
                 |
            8191 | state s8190 () { done; }
                 |       ^^^^^ `s8190` is the first state past them
                 |
                 = note: a restart point is each state's entry, arms and waits too: its number is the job's resume word, which stays below `JSNEW`, 8192

            error: could not compile: 1 error
        "}
    );
}
