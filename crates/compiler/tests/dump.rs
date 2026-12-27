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
            body0: state main()  // main
                s0: WORD  // let a
                s1: WORD  // temp
                s2: WORD  // temp
              bb0:
                s0 = 1
                s1 = add.wrap s0, 2
                s2 = call body1 twice(s1)
                call body2 $tests::exit_with(s2)
                done
            body1: sub twice(s0) -> WORD
                s0: WORD  // param n
                s1: WORD  // temp
              bb0:
                s1 = add.wrap s0, s0
                return s1
              bb1:
                unreachable
            body2: sub $tests::exit_with(s0)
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
            i0: state main  // body0, frame: 3 words, straight through: 27 MCT
              i0:
                CAF k0
                XCH i0.s0
                CAF k1
                XCH i0.s1
                CAE i0.s0
                ADS i0.s1
                CAE i0.s1
                XCH i1.s0
                TC i1
                CAE i1.rv
                XCH i0.s2
                CAE i0.s2
                XCH i2.s0
                TC i2
                TC SYSEXIT
            i1: sub twice  // body1, frame: 4 words, straight through: 19 MCT
              i1:
                EXTEND QXCH i1.ra
                CAE i1.s0
                XCH i1.s1
                CAE i1.s0
                ADS i1.s1
                CAE i1.s1
                XCH i1.rv
                EXTEND QXCH i1.ra
                RETURN
            i2: sub $tests::exit_with  // body2, frame: 2 words, straight through: 12 MCT
              i2:
                EXTEND QXCH i2.ra
                CAE i2.s0
                XCH ASSRTVAL
                TC EXIT
                EXTEND QXCH i2.ra
                RETURN
            start:
              SYSMAIN:
                TC i0
              SYSEXIT:
                TC EXIT
            consts:
              k0 = 1
              k1 = 2
        "}
    );
}

/// The code the compiler generates: the two `CODE GENERATION` sections of the output, which hold
/// the workspace (erasable) and the code, start code and constants (fixed). The runtime around
/// them is `runtime/embed.agc.in`, copied as it is.
#[test]
fn assembly() {
    const BEGIN: &str = "# ***************** BEGIN CODE GENERATION *****************";
    const END: &str = "# ****************** END CODE GENERATION ******************";
    let mut sources = SourceMap::new();
    let entry = sources.add("main.moon", PROGRAM);
    let c = compile(sources, entry);
    let assembly = c.assembly().expect("it compiles");
    let sections: Vec<&str> = assembly
        .split(BEGIN)
        .skip(1)
        .map(|section| section.split(END).next().unwrap().trim_matches('\n'))
        .collect();
    assert_eq!(sections.len(), 2, "{assembly}");
    assert_eq!(
        sections.join("\n\n# ...\n\n") + "\n",
        indoc! {"
            # WORKSPACE :: STATE main (main.moon:1:7)
            W0000000	ERASE		# LOCAL 'a' (+0)
            		ERASE		# TEMPORARY (+1)
            		ERASE		# TEMPORARY (+2)

            # WORKSPACE :: SUB twice (main.moon:6:5)
            W0000001	ERASE		# RETURN ADDRESS (+0)
            		ERASE		# RETURN VALUE (+1)
            		ERASE		# PARAMETER 'n' (+2)
            		ERASE		# TEMPORARY (+3)

            # WORKSPACE :: SUB $tests::exit_with (<stdlib>/tests.moon:1:5)
            W0000002	ERASE		# RETURN ADDRESS (+0)
            		ERASE		# PARAMETER 'value' (+1)

            # ...

            # STATE main (main.moon:1:7)
            		# let a: WORD = 1;
            S0000000	CAF	CONSTS + 0
            		XCH	W0000000 + 0
            		# $tests::exit_with(value: twice(n: a + 2));
            		CAF	CONSTS + 1
            		XCH	W0000000 + 1
            		CAE	W0000000 + 0
            		ADS	W0000000 + 1
            		CAE	W0000000 + 1
            		XCH	W0000001 + 2
            		TC	F0000001
            		CAE	W0000001 + 1
            		XCH	W0000000 + 2
            		CAE	W0000000 + 2
            		XCH	W0000002 + 1
            		TC	F0000002
            		# }
            		TC	SYSEXIT

            # SUB twice (main.moon:6:5)
            		# sub twice(n: WORD) -> WORD {
            F0000001	EXTEND
            		QXCH	W0000001 + 0
            		# return n + n;
            		CAE	W0000001 + 2
            		XCH	W0000001 + 3
            		CAE	W0000001 + 2
            		ADS	W0000001 + 3
            		CAE	W0000001 + 3
            		XCH	W0000001 + 1
            		EXTEND
            		QXCH	W0000001 + 0
            		RETURN

            # SUB $tests::exit_with (<stdlib>/tests.moon:1:5)
            		# sub exit_with (value: WORD) {
            F0000002	EXTEND
            		QXCH	W0000002 + 0
            		# @asm CAE (value);
            		CAE	W0000002 + 1
            		# @asm XCH ASSRTVAL;
            		XCH	ASSRTVAL
            		# @asm TC EXIT;
            		TC	EXIT
            		# }
            		EXTEND
            		QXCH	W0000002 + 0
            		RETURN

            SYSMAIN		TC	S0000000
            SYSEXIT		TC	EXIT

            # CONSTANT POOL
            CONSTS		DEC	1
            		DEC	2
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
