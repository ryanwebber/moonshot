// expect-alarm: 01406
// expect: TESTW0 = 600
// expect: TESTW1 = 1000
// expect: TESTW2 = 70
// expect: SELPROG = 0
// expect: MODREG = 0
//
// Programs: which jobs and tasks run together, selected one at a time, as P63 and P64 were.
//
// `program NAME (number: n, abort: A) { J, T, … }` declares one, listing jobs and tasks. Its
// number, 0 to 99, is what the DSKY's PROG shows while it's selected. `goto $program::select(next:
// P)` selects one with the state's save: it stops the jobs and disarms the tasks of the old program
// that `P` doesn't list, then starts and arms those it does. A root no program lists, as `MAIN`,
// goes on through every select. At a fresh start `P00`, the idle program, which lists nothing, is
// selected. The runtime does a select in steps, a row (a job or task) at a time with interrupts
// allowed between, so a program with many roots doesn't hold them off past the rupt lock: each row
// is stepped before that job is next dispatched or that task next runs, and a restart in the
// middle finishes it (docs/runtime.md).
//
// An abort (`goto abort(alarm: a)`, or a failed check under `OnError::Abort`) ends the root that
// failed and selects its program's `abort`, `P00` if it names none. An abort program makes the
// outputs safe, so the compiler holds its jobs to rules: each outranks every job outside the abort
// programs, and it doesn't wait, commit an action or reach a check that can fail, since a restart
// runs it again and an abort inside it has nowhere left to go. An output, such as the engine, has
// one writer in each program, and only roots a program lists command one: an abort stops the
// others.
//
// Here `main` selects P63, whose `BRAKING` lights the engine and brings the altitude down 500 m
// every 5 cs. Below 1500 m it selects P64, which stops it and starts `APPROACH`. `APPROACH` reads
// the last altitude `BRAKING` committed and steps it down, until a reading under its 800 m limit
// aborts with 01406. P64's abort is `SAFE`, so `SAFING` runs next, ahead of everything: it shuts
// the engine down, notes the altitude, and selects P00.
//
// Jobs of programs that never run together share erasable: a select stops the jobs the new
// program doesn't list before any of them runs again, and a job begins again at `start`, which reads
// nothing left in its workspace. So `APPROACH`'s and `SAFING`'s workspaces take `BRAKING`'s words,
// all but `APPROACH`'s `h`, which its wait's arm reads in place: a capture keeps words of its own.
// `MAIN`, which no program lists, runs beside them all and shares with none. `moonshot report
// examples/programs.moon` shows what each program's jobs take, and how much of it the others
// share:
//
//     Checks remaining: 0 (0 removed)
//     Returns: 1 state with exits; a `goto … then` saves only its site, 1 word
//       wait:
//         examples/programs.moon:72:9 in BRAKING.descend
//         examples/programs.moon:86:9 in APPROACH.step, reads `h` in place
//     Erasable: 79 of 592 words, 110 before overlay (−28%): 23 in workspaces, 51 for the scheduler, 2 for vars and their working copies, 3 for tests
//       MAIN: 11 words: 1 in workspaces (states 1 of 1), 10 for the scheduler, 0 for working copies
//       DSKY: 20 words: 11 in workspaces (states 6 of 6, subs 6 of 22), 9 for the scheduler, 0 for working copies
//       BRAKING: 21 words: 10 in workspaces (states 10 of 11, subs 1 of 1), 10 for the scheduler, 1 for working copies
//       APPROACH: 17 words: 8 in workspaces (states 8 of 10), 9 for the scheduler, 0 for working copies
//       SAFING: 12 words: 2 in workspaces (states 2 of 2, subs 1 of 1), 10 for the scheduler, 0 for working copies
//       program P63 (BRAKING): 10 words in workspaces, 12 before overlay (−17%), 7 of them shared with other programs' jobs
//       program P64 (APPROACH): 8 words in workspaces, 10 before overlay (−20%), 7 of them shared with other programs' jobs
//       program SAFE (SAFING): 2 words in workspaces, 3 before overlay (−33%), 2 of them shared with other programs' jobs
//     Fixed: 603 of 27966 words of code, in 1 bank (05 603); 53 in bank 03 for the tables (103 left), 38 in bank 02 (19 left)
//       bank 05: 603 of 1023: the fresh start 3, MAIN 64 (3 states), DSKY 176 (2 states, 7 subs), BRAKING 165 (5 states, 1 sub), APPROACH 109 (4 states), SAFING 60 (2 states, 1 sub), constants 9, CADRs 17

var altitude: int = 3000;               // BRAKING's

job BRAKING (priority: 25) {
    state start () {
        $dps::engine_on();
        goto descend();
    }

    state descend () {
        altitude = wrap(altitude - 500);
        if altitude < 1500 {
            goto $program::select(next: P64);
        }
        goto wait(for: 5cs) then goto descend;
    }
}

job APPROACH (priority: 25) {
    state start () {
        goto step(h: altitude);
    }

    state step (h: int) {
        $tests::set_raw(slot: 0, value: h);
        if h < 800 {
            goto abort(alarm: 0o1406);
        }
        goto wait(for: 5cs) then goto step(h: wrap(h - 200));
    }
}

job SAFING (priority: 30) {
    state start () {
        $dps::engine_off();
        $tests::set_raw(slot: 1, value: altitude);
        $tests::set_raw(slot: 2, value: 70);
        goto $program::select(next: P00);
    }
}

program P63 (number: 63, abort: SAFE) { BRAKING }

program P64 (number: 64, abort: SAFE) { APPROACH }

program SAFE (number: 70) { SAFING }

state main () {
    goto $program::select(next: P63);
}
