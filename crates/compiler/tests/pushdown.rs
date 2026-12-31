//! The push-down depth check (analysis::pushdown, E0923) on a compiled program's regions. No
//! interpretive code the compiler emits today pushes, so the regions past and at the limit are
//! the program's own region with its depth set.

use compiler::{Options, analysis::pushdown, compile, report::json};
use indoc::indoc;
use syntax::SourceMap;

const PROGRAM: &str = indoc! {"
    state main () {
        let a: dp<B1> = 0.5;
        let b: dp<B1> = 0.25;
        let c = a * b;
        if c != 0.125 {
            alarm(0o1);
        }
        done;
    }
"};

fn compiled() -> (compiler::Compilation, Vec<pushdown::RegionDepth>) {
    let mut sources = SourceMap::new();
    let entry = sources.add("main.moon", PROGRAM);
    let c = compile(sources, entry, Options::default());
    assert!(!c.has_errors(), "{}", c.render_diagnostics());
    let regions = pushdown::regions(c.lir().expect("compiled"));
    (c, regions)
}

#[test]
fn a_product_pushes_nothing() {
    let (c, regions) = compiled();
    assert_eq!(regions.len(), 1);
    assert_eq!(regions[0].deepest, 0);
    let json = json::parse(&c.report().expect("compiled").json()).expect("the report's JSON");
    let i = &json["interpreter"];
    assert_eq!(
        (i["regions"].as_u64(), i["deepest"].as_u64(), i["limit"].as_u64()),
        (Some(1), Some(0), Some(34))
    );
    assert_eq!((i["at"]["line"].as_u64(), i["at"]["body"].as_str()), (Some(4), Some("main")));
}

#[test]
fn a_region_at_the_limit_fits() {
    let (_, mut regions) = compiled();
    regions[0].deepest = pushdown::LIMIT;
    assert!(pushdown::diagnostic(&regions[0]).is_none());
}

#[test]
fn a_region_past_the_limit_is_refused() {
    let (c, mut regions) = compiled();
    regions[0].deepest = 36;
    let error = pushdown::diagnostic(&regions[0]).expect("past the limit");
    assert_eq!(
        error.render(c.sources()),
        indoc! {"
            error[E0923]: this expression needs 36 words of push-down; 34 fit in the job's interpreter area
             --> main.moon:4:13
              |
            4 |     let c = a * b;
              |             ^^^^^ 36 words deep
              |
              = note: the interpreter keeps its own registers in the area's words past 33D, and a deeper push would overwrite them
              = help: split a subexpression out with a `let` above
        "}
    );
}
