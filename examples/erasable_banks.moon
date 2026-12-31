// expect: TESTW0 = 940
// expect: TESTW1 = 280
// expect: TESTW2 = -45
//
// Erasable banks: when the program's unswitched erasable is full, jobs' workspaces go in the
// switched erasable banks.
//
// The AGC has 2048 words of erasable. The first 768 (banks E0 to E2) are always there; the rest
// are five banks of 256 at one address, 01400, and EBANK says which one is there. The runtime and
// the scheduler's words take most of E0 to E2, and LST1 the first word of E3: a program has 592
// words unswitched, and 1228 in E3 to E7 (pinball takes the last 51 of E7).
//
// Nothing in the language says where a workspace goes. While the unswitched words are too few, the
// compiler moves a job's own workspaces, its states' and its subs', into one switched bank,
// the job that takes the most words first, and that job's code runs with EBANK set to it: the
// dispatcher sets it from the job's resume table, interrupts keep it, and a restart redoes a save
// in the bank its job had. A job that names another context's words, or whose words another
// context names, stays unswitched, and so do tasks, the scheduler's words and module-level `var`s,
// which every context reaches. `moonshot build --spread-ebanks` puts every job that can go in a
// switched bank in one, and the tests run every program that way too.
//
// Here three jobs each keep a log of 40 positions, 120 words, across a wait, and pass it on to
// the next state: they run at the same time, so the words their logs hold can't be shared, and
// their 720 don't fit in 592 beside the rest. The compiler moves the first one, TRACKER, to E3.
// `moonshot report examples/erasable_banks.moon` shows where each job's workspaces went: the
// first line counts unswitched erasable, the next the switched banks' words.
//
//     Checks remaining: 0 (0 removed)
//     Returns: 1 state with exits; a `goto … then` saves only its site, 1 word
//       wait:
//         examples/erasable_banks.moon:61:9 in TRACKER.start, reads `log` in place
//         examples/erasable_banks.moon:76:9 in RECORDER.start, reads `log` in place
//         examples/erasable_banks.moon:91:9 in SURVEYOR.start, reads `log` in place
//     Erasable: 532 of 592 words, 892 before overlay (−13%): 480 in workspaces, 49 for the scheduler, 0 for vars and their working copies, 3 for tests
//     Switched erasable, for jobs' workspaces: E3 240 of 255 words
//       MAIN: 10 words: 0 in workspaces, 10 for the scheduler, 0 for working copies
//       DSKY: 9 words: 0 in workspaces, 9 for the scheduler, 0 for working copies
//       TRACKER: 249 words: 240 in workspaces in E3 (states 240 of 280), 9 for the scheduler, 0 for working copies
//       RECORDER: 249 words: 240 in workspaces (states 240 of 280), 9 for the scheduler, 0 for working copies
//       SURVEYOR: 249 words: 240 in workspaces (states 240 of 280), 9 for the scheduler, 0 for working copies
//     Fixed: 1616 of 28053 words of code, in 2 banks (05 904, 06 712); 41 in bank 03 for the tables, 38 in bank 02
//       bank 05: 904 of 1023: the fresh start 1, MAIN 68 (2 states), DSKY 18 (1 state), TRACKER 500 (4 states), RECORDER 299 (3 states), constants 8, CADRs 8, far pairs 2
//       bank 06: 712 of 1023: RECORDER 205 (1 state), SURVEYOR 496 (4 states), constants 5, CADRs 4, far pairs 2
//       far transfers: 0 calls, 2 gotos
//
// The examples test checks this report is still what the compiler says.

type Position = vec<sp<B14, m>>;
type Block = {
    p0: Position, p1: Position, p2: Position, p3: Position, p4: Position,
    p5: Position, p6: Position, p7: Position, p8: Position, p9: Position,
};
type Log = { b0: Block, b1: Block, b2: Block, b3: Block };

job TRACKER (priority: 25) {
    state start () {
        let r: Position = [0.0m, 0.0m, 0.0m];
        let b = Block { p0: r, p1: r, p2: r, p3: r, p4: r, p5: r, p6: r, p7: r, p8: r, p9: r };
        var log = Log { b0: b, b1: b, b2: b, b3: b };
        log.b1.p9 = [940.0m, -45.0m, 280.0m];
        goto wait(for: 2cs) then goto report(log: log);
    }

    state report (log: Log) {
        $tests::set_raw(slot: 0, value: log.b1.p9[0] as int);
        done;
    }
}

job RECORDER (priority: 20) {
    state start () {
        let r: Position = [1.0m, 2.0m, 3.0m];
        let b = Block { p0: r, p1: r, p2: r, p3: r, p4: r, p5: r, p6: r, p7: r, p8: r, p9: r };
        var log = Log { b0: b, b1: b, b2: b, b3: b };
        log.b0.p0 = [0.0m, 0.0m, 280.0m];
        goto wait(for: 1cs) then goto report(log: log);
    }

    state report (log: Log) {
        $tests::set_raw(slot: 1, value: log.b0.p0[2] as int);
        done;
    }
}

job SURVEYOR (priority: 15) {
    state start () {
        let r: Position = [5.0m, 6.0m, 7.0m];
        let b = Block { p0: r, p1: r, p2: r, p3: r, p4: r, p5: r, p6: r, p7: r, p8: r, p9: r };
        var log = Log { b0: b, b1: b, b2: b, b3: b };
        log.b1.p0[1] = -45.0m;
        goto wait(for: 1cs) then goto report(log: log);
    }

    state report (log: Log) {
        $tests::set_raw(slot: 2, value: log.b1.p0[1] as int);
        done;
    }
}

state main () {
    $core::start(TRACKER);
    $core::start(RECORDER);
    $core::start(SURVEYOR);
    done;
}
