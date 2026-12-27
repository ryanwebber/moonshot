//! The text form of each layer for one small program. These are the few snapshot tests: when a
//! change to a pass changes its output on purpose, update the expected text here.

use compiler::{Stage, compile};
use indoc::indoc;
use syntax::SourceMap;

const PROGRAM: &str = indoc! {"
    state main () [] {
        let a: WORD = 1;
        $tests::exit_with(value: twice(n: a + 2));
    }

    sub twice(n: WORD) -> WORD {
        return n + n;
    }
"};

fn dump(stage: Stage) -> String {
    let mut sources = SourceMap::new();
    let entry = sources.add("main.moon", PROGRAM);
    let c = compile(sources, entry);
    assert!(!c.has_errors(), "{}", c.render_diagnostics());
    c.dump(stage).expect("every layer is built")
}

#[test]
fn hir() {
    assert_eq!(
        dump(Stage::Hir),
        indoc! {"
            fn0: state main()  // main
                let l0 a: WORD = 1
                fn2 $tests::exit_with(value: fn1 twice(n: (l0 + 2)))
            fn1: sub twice(l0 n: WORD) -> WORD
                return (l0 + l0)
            fn2: sub $tests::exit_with(l0 value: WORD)
                @asm CAE (l0)
                @asm XCH ASSRTVAL
                @asm TC EXIT
        "}
    );
}

#[test]
fn mir() {
    assert_eq!(
        dump(Stage::Mir),
        indoc! {"
            fn0: state main()  // main
                s0: WORD  // let a
                s1: WORD  // temp
                s2: WORD  // temp
              bb0:
                s0 = 1
                s1 = add.wrap s0, 2
                s2 = call fn1 twice(s1)
                call fn2 $tests::exit_with(s2)
                return
            fn1: sub twice(s0) -> WORD
                s0: WORD  // param n
                s1: WORD  // temp
              bb0:
                s1 = add.wrap s0, s0
                return s1
              bb1:
                unreachable
            fn2: sub $tests::exit_with(s0)
                s0: WORD  // param value
              bb0:
                asm CAE (s0)
                asm XCH ASSRTVAL
                asm TC EXIT
                return
        "}
    );
}

#[test]
fn lir() {
    assert_eq!(
        dump(Stage::Lir),
        indoc! {"
            fn0: state main  // slots: 3, straight through: 33 MCT
              fn0:
                EXTEND QXCH fn0.ra
                CAF k0
                XCH fn0.s0
                CAF k1
                XCH fn0.s1
                CAE fn0.s0
                ADS fn0.s1
                CAE fn0.s1
                XCH fn1.s0
                TC fn1
                CAE fn1.rv
                XCH fn0.s2
                CAE fn0.s2
                XCH fn2.s0
                TC fn2
                EXTEND QXCH fn0.ra
                RETURN
            fn1: sub twice  // slots: 2, straight through: 19 MCT
              fn1:
                EXTEND QXCH fn1.ra
                CAE fn1.s0
                XCH fn1.s1
                CAE fn1.s0
                ADS fn1.s1
                CAE fn1.s1
                XCH fn1.rv
                EXTEND QXCH fn1.ra
                RETURN
            fn2: sub $tests::exit_with  // slots: 1, straight through: 12 MCT
              fn2:
                EXTEND QXCH fn2.ra
                CAE fn2.s0
                XCH ASSRTVAL
                TC EXIT
                EXTEND QXCH fn2.ra
                RETURN
            start:
              SYSMAIN:
                TC fn0
              SYSEXIT:
                TC EXIT
            consts:
              k0 = 1
              k1 = 2
        "}
    );
}

#[test]
fn errors_stop_the_pipeline_at_their_phase() {
    let mut sources = SourceMap::new();
    let entry = sources.add("main.moon", "state main () [] { f(); }\nsub f() { f(); }\n");
    let c = compile(sources, entry);
    // Recursion is found in the analyses over MIR, so MIR is built but LIR isn't.
    assert!(c.has_errors());
    assert!(c.dump(Stage::Mir).is_some());
    assert!(c.dump(Stage::Lir).is_none());
    assert!(c.assembly().is_none());
}
