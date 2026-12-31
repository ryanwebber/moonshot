//! The text form of each layer for one small program. These are the few snapshot tests: when a
//! change to a pass changes its output on purpose, update the expected text here.

use compiler::{Options, Stage, compile};
use indoc::indoc;
use syntax::SourceMap;

const PROGRAM: &str = indoc! {"
    state main () {
        let a: int = 1;
        $tests::exit_with(value: twice(n: a + 2));
        done;
    }

    sub twice(n: int) -> int {
        return n + n;
    }
"};

fn dump(stage: Stage) -> String {
    let mut sources = SourceMap::new();
    let entry = sources.add("main.moon", PROGRAM);
    let c = compile(sources, entry, Options::default());
    assert!(!c.has_errors(), "{}", c.render_diagnostics());
    c.dump(stage).expect("every layer is built")
}

#[test]
fn hir() {
    assert_eq!(
        dump(Stage::Hir),
        indoc! {"
            const0: const BITPERF: sp<B-3> = 0.07979583740234375 sp<B-3>
            const1: const LSB: sp<B-1, rev> = 0.000030517578125 sp<B-1>
            job0: job MAIN(priority: 20) start fn13  // a fresh start starts it
            job1: job DSKY(priority: 24, on_error: OnError::Continue) start fn14
            fn0: state main()
                let l0 a: int = 1
                fn2 $tests::exit_with(value: fn1 twice(n: (l0 + 2)))
                done
            fn1: sub twice(l0 n: int) -> int
                return (l0 + l0)
            fn2: sub $tests::exit_with(l0 value: int)
                @asm(effect: repeatable) CAE (l0)
                @asm(effect: repeatable) XCH ASSRTVAL
                @asm(effect: repeatable) TC EXIT
            fn3: sub $task::schedule_at(l0 which: Task, l1 time: dp<B28, cs>)
                $core::disarm(l0)
                $core::arm(l0, at: l1)
            fn4: state $program::select(l0 next: Program)
                $core::select(l0)
                done
            fn5: sub $dps::engine_on()
                @asm(effect: repeatable) INHINT
                @asm(effect: repeatable) TC ENGINEON
                @asm(effect: repeatable) RELINT
            fn6: sub $dps::engine_off()
                @asm(effect: repeatable) INHINT
                @asm(effect: repeatable) TC ENGINOFF
                @asm(effect: repeatable) RELINT
            fn7: sub $dps::set_thrust(l0 value: sp<B16, m*kg/s2> in 0..43400)
                var l1 pulses: int = widen<int>(as<sp<B12, m*kg/s2>>((l0 * 0.07979583740234375 sp<B-3>)))
                @asm(effect: repeatable) CA (l1)
                @asm(effect: repeatable) INHINT
                @asm(effect: repeatable) TC SETTHRST
                @asm(effect: repeatable) RELINT
            fn8: sub $pipa::read() -> Reading
                var l0 x: int = 0
                var l1 y: int = 0
                var l2 z: int = 0
                var l3 at: dp<B28, cs> = 0.0 dp<B28>
                @asm(effect: repeatable) INHINT
                @asm(effect: repeatable) CA PIPAX
                @asm(effect: repeatable) TS (l0)
                @asm(effect: repeatable) CA PIPAY
                @asm(effect: repeatable) TS (l1)
                @asm(effect: repeatable) CA PIPAZ
                @asm(effect: repeatable) TS (l2)
                @asm(effect: repeatable) DCA TIME2
                @asm(effect: repeatable) DXCH (l3)
                @asm(effect: repeatable) RELINT
                return Reading { x: l0, y: l1, z: l2, at: l3 }
            fn9: sub $imu::ones(l0 raw: sp<B-1, rev>) -> sp<B-1, rev>
                if (l0 < 0.0 sp<B-1>) {
                    return wrap(l0 - 0.000030517578125 sp<B-1>)
                }
                return l0
            fn10: sub $imu::cdus() -> Cdus
                var l0 x: sp<B-1, rev> = 0.0 sp<B-1>
                var l1 y: sp<B-1, rev> = 0.0 sp<B-1>
                var l2 z: sp<B-1, rev> = 0.0 sp<B-1>
                @asm(effect: repeatable) INHINT
                @asm(effect: repeatable) CA CDUX
                @asm(effect: repeatable) TS (l0)
                @asm(effect: repeatable) CA CDUY
                @asm(effect: repeatable) TS (l1)
                @asm(effect: repeatable) CA CDUZ
                @asm(effect: repeatable) TS (l2)
                @asm(effect: repeatable) RELINT
                return Cdus { x: fn9 $imu::ones(raw: l0), y: fn9 $imu::ones(raw: l1), z: fn9 $imu::ones(raw: l2) }
            fn11: sub $lm::rod_clicks() -> int
                var l0 n: int = 0
                @asm(effect: repeatable) CA RODCOUNT
                @asm(effect: repeatable) TS (l0)
                return l0
            fn12: sub $lm::att_hold() -> bool
                var l0 bits: int = 0
                @asm(effect: repeatable) TC ATTHOLD
                @asm(effect: repeatable) TS (l0)
                return (l0 == 0)
            fn13: state MAIN.start()
                goto fn0 main()
            fn14: state DSKY.start()
                @asm(effect: repeatable) TC PINJKEY
                goto fn14 DSKY.start()
        "}
    );
}

#[test]
fn mir() {
    assert_eq!(
        dump(Stage::Mir),
        indoc! {"
            body0: state main()
                s0: int  // local a
                s1: int  // temp
                s2: int  // temp
              bb0:
                s0 = 1
                s2 = add.checked s0, 2
                s1 = call body1 twice(s2)
                call body2 $tests::exit_with(s1)
                done
              bb1:
                unreachable
            body1: sub twice(s0) -> int
                s0: int  // param n
                s1: int  // temp
              bb0:
                s1 = add.checked s0, s0
                return s1
              bb1:
                unreachable
            body2: sub $tests::exit_with(s0)
                s0: int  // param value
              bb0:
                asm(repeatable) CAE (s0)
                asm(repeatable) XCH ASSRTVAL
                asm(repeatable) TC EXIT
                return
            body3: sub $task::schedule_at(s0, s1)
                s0: Task  // param which
                s1: dp<B28, cs>  // param time
              bb0:
                $core::disarm(s0)
                $core::arm(s0, at: s1)
                return
            body4: state $program::select(s0)
                s0: Program  // param next
              bb0:
                $core::select(s0)
                done
              bb1:
                unreachable
            body5: sub $dps::engine_on()
              bb0:
                asm(repeatable) INHINT
                asm(repeatable) TC ENGINEON
                asm(repeatable) RELINT
                return
            body6: sub $dps::engine_off()
              bb0:
                asm(repeatable) INHINT
                asm(repeatable) TC ENGINOFF
                asm(repeatable) RELINT
                return
            body7: sub $dps::set_thrust(s0)
                s0: sp<B16, m*kg/s2> in 0..43400  // param value
                s1: int  // var pulses
                s2: sp<B12, m*kg/s2>  // temp
                s3: dp<B13, m*kg/s2>  // temp
              bb0:
                s3 = mul s0, 0.07979583740234375 sp<B-3>
                s2 = convert.checked s3
                s1 = convert s2
                asm(repeatable) CA (s1)
                asm(repeatable) INHINT
                asm(repeatable) TC SETTHRST
                asm(repeatable) RELINT
                return
            body8: sub $pipa::read() -> Reading
                s0: int  // var x
                s1: int  // var y
                s2: int  // var z
                s3: dp<B28, cs>  // var at
                s4: Reading  // temp
              bb0:
                s0 = 0
                s1 = 0
                s2 = 0
                s3 = 0.0 dp<B28>
                asm(repeatable) INHINT
                asm(repeatable) CA PIPAX
                asm(repeatable) TS (s0)
                asm(repeatable) CA PIPAY
                asm(repeatable) TS (s1)
                asm(repeatable) CA PIPAZ
                asm(repeatable) TS (s2)
                asm(repeatable) DCA TIME2
                asm(repeatable) DXCH (s3)
                asm(repeatable) RELINT
                s4[0] = s0
                s4[1] = s1
                s4[2] = s2
                s4[3] = s3
                return s4
              bb1:
                unreachable
            body9: sub $imu::ones(s0) -> sp<B-1, rev>
                s0: sp<B-1, rev>  // param raw
                s1: sp<B-1, rev>  // temp
              bb0:
                if s0 < 0.0 sp<B-1> goto bb1 else bb2
              bb1:
                s1 = sub.wrap s0, 0.000030517578125 sp<B-1>
                return s1
              bb2:
                return s0
              bb3:
                goto bb2
              bb4:
                unreachable
            body10: sub $imu::cdus() -> Cdus
                s0: sp<B-1, rev>  // var x
                s1: sp<B-1, rev>  // var y
                s2: sp<B-1, rev>  // var z
                s3: Cdus  // temp
                s4: sp<B-1, rev>  // temp
                s5: sp<B-1, rev>  // temp
                s6: sp<B-1, rev>  // temp
              bb0:
                s0 = 0.0 sp<B-1>
                s1 = 0.0 sp<B-1>
                s2 = 0.0 sp<B-1>
                asm(repeatable) INHINT
                asm(repeatable) CA CDUX
                asm(repeatable) TS (s0)
                asm(repeatable) CA CDUY
                asm(repeatable) TS (s1)
                asm(repeatable) CA CDUZ
                asm(repeatable) TS (s2)
                asm(repeatable) RELINT
                s4 = call body9 $imu::ones(s0)
                s5 = call body9 $imu::ones(s1)
                s6 = call body9 $imu::ones(s2)
                s3[0] = s4
                s3[1] = s5
                s3[2] = s6
                return s3
              bb1:
                unreachable
            body11: sub $lm::rod_clicks() -> int
                s0: int  // var n
              bb0:
                s0 = 0
                asm(repeatable) CA RODCOUNT
                asm(repeatable) TS (s0)
                return s0
              bb1:
                unreachable
            body12: sub $lm::att_hold() -> bool
                s0: int  // var bits
                s1: bool  // temp
              bb0:
                s0 = 0
                asm(repeatable) TC ATTHOLD
                asm(repeatable) TS (s0)
                if s0 == 0 goto bb1 else bb2
              bb1:
                s1 = true
                goto bb3
              bb2:
                s1 = false
                goto bb3
              bb3:
                return s1
              bb4:
                unreachable
            body13: state MAIN.start()  // start of job MAIN
              bb0:
                goto state body0()
              bb1:
                unreachable
            body14: state DSKY.start()  // start of job DSKY
              bb0:
                asm(repeatable) TC PINJKEY
                goto state body14()
              bb1:
                unreachable
        "}
    );
}

#[test]
fn lir() {
    assert_eq!(
        dump(Stage::Lir),
        indoc! {"
            i0: state main  // body0, frame: 3 words, every instruction once: 20 MCT
              i0:
                CCS NEWJOB
                TC CHANG1
                CAF k0
                XCH i0.s0
                CAE i0.s0
                AD k1
                ; fits
                TS i0.s2
                TC i1
                CAE i1.rv
                XCH i0.s1
                TC i2
              i0.bb0.checkpoint:
                TCF ENDOFJOB
            i1: sub twice  // body1, frame: 3 words, every instruction once: 23 MCT
              i1:
                EXTEND QXCH i1.ra
                CAE i0.s2
                AD i0.s2
                TS i1.s1
                TCF i1.l0
                TC LIMIT
                XCH i1.s1
                TC CHKFAIL
                OCT 03001
              i1.l0:
                CAE i1.s1
                XCH i1.rv
                EXTEND QXCH i1.ra
                RETURN
            i2: sub $tests::exit_with  // body2, frame: 1 words, every instruction once: 13 MCT
              i2:
                EXTEND QXCH i2.ra
                CAE i0.s1
                XCH ASSRTVAL
                TC EXIT
                EXTEND QXCH i2.ra
                RETURN
            i3: state MAIN.start  // body13, frame: 0 words, every instruction once: 16 MCT
              i3:
                CCS NEWJOB
                TC CHANG1
              i3.bb0.checkpoint:
                INHINT
                TC OWNWORD
                OCT 00001
                CAF CADR(i3.bb0.save)
                TC SAVE
                OCT 00001
                TC OWNWORD
                OCT 00001
                RELINT
                TCF i0
              i3.bb0.save:
                CAF k1
                TS JWORD(1)
                TCF SWRETURN
            i4: state DSKY.start  // body14, row 2, frame: 0 words, every instruction once: 17 MCT
              i4:
                CCS NEWJOB
                TC CHANG1
                TC PINJKEY
              i4.bb0.checkpoint:
                INHINT
                TC OWNWORD
                OCT 00002
                CAF CADR(i4.bb0.save)
                TC SAVE
                OCT 00002
                TC OWNWORD
                OCT 00002
                RELINT
                TCF i4
              i4.bb0.save:
                CAF k0
                TS JWORD(2)
                TCF SWRETURN
            jobs:
              row 1 MAIN, priority 20:
                1 -> i3
                2 -> i0
              row 2 DSKY, priority 24, on_error Continue:
                1 -> i4
            consts:
              k0 = 1
              k1 = 2
        "}
    );
}

/// The code the compiler generates: the three `CODE GENERATION` sections of the output, which hold
/// the workspace (erasable) and the code, start code and constants (fixed). The runtime around
/// them is `crates/compiler/src/program.agc.in`, copied as it is.
#[test]
fn assembly() {
    const BEGIN: &str = "# ***************** BEGIN CODE GENERATION *****************";
    const END: &str = "# ****************** END CODE GENERATION ******************";
    let mut sources = SourceMap::new();
    let entry = sources.add("main.moon", PROGRAM);
    let c = compile(sources, entry, Options::default());
    let assembly = c.assembly().expect("it compiles");
    let sections: Vec<&str> = assembly
        .split(BEGIN)
        .skip(1)
        .map(|section| section.split(END).next().unwrap().trim_matches('\n'))
        .collect();
    assert_eq!(sections.len(), 3, "{assembly}");
    assert_eq!(
        sections.join("\n\n# ...\n\n") + "\n",
        indoc! {"
            JWORD		ERASE	+1D
            J0001		EQUALS	JWORD
            J0002		EQUALS	JWORD +1D
            JSAVE		ERASE	+2D
            JCOUNT		ERASE	+1D
            SLOT0001	ERASE	+5D		# MAIN'S SLOT
            SLOT0002	ERASE	+5D		# DSKY'S SLOT
            SELTODO		ERASE		# ROWS A SELECT HAS STILL TO STEP
            SELSTOP		ERASE		# ROWS TO STOP FIRST

            FRAMES		ERASE	+5D		# EVERY WORKSPACE: 6 WORDS

            # WORKSPACE :: STATE main (main.moon:1:7)
            		# LOCAL 'a': FRAMES +0
            		# TEMPORARY: FRAMES +1
            		# TEMPORARY: FRAMES +2

            # WORKSPACE :: SUB twice (main.moon:7:5)
            		# RETURN ADDRESS: FRAMES +3
            		# RETURN VALUE: FRAMES +4
            		# PARAMETER 'n', READ IN PLACE
            		# TEMPORARY: FRAMES +5

            # WORKSPACE :: SUB $tests::exit_with (<stdlib>/tests.moon:1:5)
            		# RETURN ADDRESS: FRAMES +3
            		# PARAMETER 'value', READ IN PLACE

            # WORKSPACE :: STATE MAIN.start (<stdlib>/job.moon:8:11)

            # WORKSPACE :: STATE DSKY.start (<stdlib>/job.moon:17:11)

            # ...

            DSKYROW		DEC	2		# DSKY'S ROW
            JOBTAB		EQUALS
            		DEC	20		# ROW 1: MAIN
            		ADRES	SLOT0001
            		DEC	2
            		CADR	R0001
            		DEC	6
            		DEC	24		# ROW 2: DSKY
            		ADRES	SLOT0002
            		DEC	1
            		CADR	R0002
            		DEC	6
            JOBPOL		DEC	0		# ROW 1: ABORT
            		DEC	1		# ROW 2: CONTINUE
            TASKTAB		EQUALS
            TASKPOL		EQUALS
            PROGNUM		DEC	0		# PROGRAM ROW 0: P00
            PROGBIT		OCT	00000		# PROGRAM ROW 0: P00
            PROGABT		DEC	0		# PROGRAM ROW 0: P00
            JOBPRGS		OCT	00000		# ROW 1
            		OCT	00000		# ROW 2
            TASKPRGS	EQUALS
            SELALL		OCT	00000
            LISTED		OCT	00000		# PROGRAM ROW 0, WORD 0
            TASKPER		EQUALS

            # ...

            		BANK	05
            		COUNT*	$$/PROG

            # THE FRESH START: EACH MODULE-LEVEL VAR TAKES ITS FIRST VALUE. THE RUNTIME STARTS MAIN AFTER
            # THIS.
            PROGINIT	TCF	SWRETURN

            # STATE main (main.moon:1:7)
            		# state main () {
            M0000000	EQUALS
            S0000000	CCS	NEWJOB
            M0000001	EQUALS
            		TC	CHANG1
            		# let a: int = 1;
            M0000002	EQUALS
            		CAF	BIT1
            		XCH	FRAMES +0
            		# $tests::exit_with(value: twice(n: a + 2));
            		CAE	FRAMES +0
            		AD	BIT2
            		TS	FRAMES +2
            		TC	F0000001
            		CAE	FRAMES +4
            		XCH	FRAMES +1
            		TC	F0000002
            		# done;
            M0000003	EQUALS
            P0000000	TCF	ENDOFJOB

            # STATE MAIN.start (<stdlib>/job.moon:8:11)
            		# state start () {
            M0000009	EQUALS
            S0000003	CCS	NEWJOB
            M000000A	EQUALS
            		TC	CHANG1
            		# goto main;
            M000000B	EQUALS
            P0000001	INHINT
            M000000C	EQUALS
            		TC	OWNWORD
            		OCT	00001
            M000000D	EQUALS
            		CAF	CADRS05 +0
            M000000E	EQUALS
            		TC	SAVE
            		OCT	00001
            M000000F	EQUALS
            		TC	OWNWORD
            		OCT	00001
            M0000010	EQUALS
            		RELINT
            		TCF	S0000000
            V0000000	CAF	BIT2
            		TS	J0001
            M0000011	EQUALS
            		TCF	SWRETURN

            # MAIN'S RESUME TABLE: WHERE EACH RESTART POINT RESUMES IT
            		EBANK=	LST1
            R0001		2CADR	S0000003	# POINT 1
            		EBANK=	LST1
            		2CADR	S0000000	# POINT 2

            # SUB twice (main.moon:7:5)
            		# sub twice(n: int) -> int {
            F0000001	EXTEND
            		QXCH	FRAMES +3
            		# return n + n;
            		CAE	FRAMES +2
            		AD	FRAMES +2
            		TS	FRAMES +5
            		TCF	L0000000
            M0000004	EQUALS
            		TC	LIMIT
            M0000005	EQUALS
            		XCH	FRAMES +5
            M0000006	EQUALS
            		TC	CHKFAIL
            		OCT	03001
            M0000007	EQUALS
            L0000000	CAE	FRAMES +5
            		XCH	FRAMES +4
            		EXTEND
            		QXCH	FRAMES +3
            		RETURN

            # SUB $tests::exit_with (<stdlib>/tests.moon:1:5)
            		# sub exit_with (value: int) {
            F0000002	EXTEND
            		QXCH	FRAMES +3
            		# @asm(effect: repeatable) CAE (value);
            		CAE	FRAMES +1
            		# @asm(effect: repeatable) XCH ASSRTVAL;
            		XCH	ASSRTVAL
            		# @asm(effect: repeatable) TC EXIT;
            M0000008	EQUALS
            		TC	EXIT
            		# }
            		EXTEND
            		QXCH	FRAMES +3
            		RETURN

            # STATE DSKY.start (<stdlib>/job.moon:17:11)
            		# state start () {
            M0000012	EQUALS
            S0000004	CCS	NEWJOB
            M0000013	EQUALS
            		TC	CHANG1
            		# @asm(effect: repeatable) TC PINJKEY;
            M0000014	EQUALS
            		TC	PINJKEY
            		# goto start;
            M0000015	EQUALS
            P0000002	INHINT
            M0000016	EQUALS
            		TC	OWNWORD
            		OCT	00002
            M0000017	EQUALS
            		CAF	CADRS05 +1
            M0000018	EQUALS
            		TC	SAVE
            		OCT	00002
            M0000019	EQUALS
            		TC	OWNWORD
            		OCT	00002
            M000001A	EQUALS
            		RELINT
            		TCF	S0000004
            V0000001	CAF	BIT1
            		TS	J0002
            M000001B	EQUALS
            		TCF	SWRETURN

            # DSKY'S RESUME TABLE: WHERE EACH RESTART POINT RESUMES IT
            		EBANK=	LST1
            R0002		2CADR	S0000004	# POINT 1

            # THE SAVE ROUTINES, FOR SAVE
            CADRS05		CADR	V0000000
            		CADR	V0000001
        "}
    );
}

#[test]
fn errors_stop_the_pipeline_at_their_phase() {
    let mut sources = SourceMap::new();
    let entry = sources.add("main.moon", "state main () { f(); }\nsub f() { f(); }\n");
    let c = compile(sources, entry, Options::default());
    // Recursion is found in the analyses over MIR, so MIR is built but LIR isn't.
    assert!(c.has_errors());
    assert!(c.dump(Stage::Mir).is_some());
    assert!(c.dump(Stage::Lir).is_none());
    assert!(c.assembly().is_none());
}

/// Semantics 8.2: a task never yields. Jobs yield at each state's entry and each loop's head when
/// there's another job to give way to, but a task runs in T3RUPT, which a yield can't leave, so
/// its `run` has no `CHANG1`, loop or not, while the job beside it has one at its loop. A sub
/// both call has an instance for each context, and only the job's yields at its loop.
#[test]
fn a_task_never_yields() {
    const PROGRAM: &str = indoc! {"
        var n: int = 0;

        sub sum(from: int) -> int {
            var m: int = from;
            for i in 1..3 {
                m = wrap(m + i);
            }
            return m;
        }

        task TICK (every: 2cs) {
            sub run() {
                for i in 1..3 {
                    n = wrap(n + i);
                }
                n = sum(from: n);
            }
        }

        job OTHER (priority: 5) {
            state start () {
                var m: int = 0;
                for i in 1..3 {
                    m = wrap(m + i);
                }
                m = sum(from: m);
                done;
            }
        }

        state main () {
            $core::start(OTHER);
            $core::arm(TICK, at: $clock::now());
            done;
        }
    "};
    let mut sources = SourceMap::new();
    let entry = sources.add("main.moon", PROGRAM);
    let c = compile(sources, entry, Options::default());
    assert!(!c.has_errors(), "{}", c.render_diagnostics());
    let lir = c.dump(Stage::Lir).expect("every layer is built");
    // Each instance's code, from its `iN:` line to the next, for the first whose line has `name`
    // and `context`.
    let instance = |name: &str, context: &str| -> String {
        let start = lir
            .match_indices("\ni")
            .map(|(at, _)| at + 1)
            .find(|&at| {
                lir[at..]
                    .lines()
                    .next()
                    .is_some_and(|line| line.contains(name) && line.contains(context))
            })
            .unwrap_or_else(|| panic!("no `{name}` in {context} in\n{lir}"));
        let rest = &lir[start..];
        let end = rest[1..].find("\ni").map_or(rest.len(), |at| at + 1);
        rest[..end].to_string()
    };
    let run = instance("run TICK.run", "interrupt");
    assert!(!run.contains("CHANG1"), "a task's run yields:\n{run}");
    assert_eq!(
        instance("state OTHER.start", "row 3").matches("TC CHANG1").count(),
        2,
        "{lir}"
    );
    let sum = instance("sub sum", "interrupt");
    assert!(!sum.contains("CHANG1"), "a task's sub yields:\n{sum}");
    assert_eq!(instance("sub sum", "row 3").matches("TC CHANG1").count(), 1, "{lir}");
}

/// Each loop's bound (proposal timing, 2.3): MIR building records it, innermost first, and
/// lowering carries it to the loop's head label.
#[test]
fn loops() {
    let source = indoc! {"
        state main () {
            var total: int = 0;
            for i in 0..3 {
                var n: int = 0;
                while n < i bound 4 {
                    n = n + 1;
                }
                total = total + n;
            }
            $tests::exit_with(value: total);
            done;
        }
    "};
    let mut sources = SourceMap::new();
    let entry = sources.add("main.moon", source);
    let c = compile(sources, entry, Options::default());
    assert!(!c.has_errors(), "{}", c.render_diagnostics());
    let loops = |stage| {
        let dump = c.dump(stage).expect("every layer is built");
        dump.lines()
            .filter(|line| line.starts_with("  loop "))
            .collect::<Vec<_>>()
            .join("\n")
    };
    assert_eq!(
        loops(Stage::Mir),
        "  loop bb5: while, s3 from 4, 4 back edges from bb7\n  loop bb1: for s1 in 0..3, 3 back edges from bb3"
    );
    assert_eq!(loops(Stage::Lir), "  loop i0.bb5: 4 back edges\n  loop i0.bb1: 3 back edges");
}

/// A task's end save tests only the request rows its own run reaches (load.md 4, fix 1): tasks
/// share the interrupt context's request words, but each task's run zeroes them at its entry.
#[test]
fn a_task_save_tests_only_its_own_rows() {
    const PROGRAM: &str = indoc! {"
        task BLINK (every: 4cs) {
            sub run() {}
        }

        task KICK (every: 2cs) {
            sub run() {
                $core::arm(BLINK, at: $clock::now());
            }
        }

        task QUIET (every: 3cs) {
            sub run() {}
        }

        state main () {
            $core::arm(KICK, at: $clock::now());
            $core::arm(QUIET, at: $clock::now());
            done;
        }
    "};
    let mut sources = SourceMap::new();
    let entry = sources.add("main.moon", PROGRAM);
    let c = compile(sources, entry, Options::default());
    assert!(!c.has_errors(), "{}", c.render_diagnostics());
    let lir = c.dump(Stage::Lir).expect("every layer is built");
    let instance = |name: &str| -> String {
        let start = lir
            .match_indices("\ni")
            .map(|(at, _)| at + 1)
            .find(|&at| lir[at..].lines().next().is_some_and(|line| line.contains(name)))
            .unwrap_or_else(|| panic!("no `{name}` in\n{lir}"));
        let rest = &lir[start..];
        let end = rest[1..].find("\ni").map_or(rest.len(), |at| at + 1);
        rest[..end].to_string()
    };
    assert_eq!(instance("run KICK.run").matches("TASKARM").count(), 1, "{lir}");
    let quiet = instance("run QUIET.run");
    assert!(!quiet.contains("TASKARM"), "QUIET tests KICK's arm:\n{quiet}");
}
