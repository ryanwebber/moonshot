// expect-alarm: 01406
// expect: TESTW0 = 1100
// expect: TESTW1 = 4
//
// Jobs: several state machines, each with a priority, that the scheduler runs one at a time.
//
// `job NAME (priority: p) { … }` declares one, with its own states and subs, and enters it at its
// `state start ()`. Every program starts in `MAIN`, at priority 20, which runs `state main`;
// `$core::start(J)` and `$core::stop(J)` ask for another job to start or stop, and the request
// takes effect with the state's save, like its `goto`. Each job ends with `done`.
//
// A job runs until it yields, at a state's entry or a loop's head, and then the highest-priority
// job that's ready runs: there's no pre-emption between jobs. A job that waits sleeps, and lets
// lower-priority jobs run until it wakes. Each job resumes from its own last save after a
// restart, and its `on_error` says what a failed check in its code does: here `DISPLAY` goes on
// with `OnError::Continue`, where the default, `Abort`, would end the program.
//
// A module-level `var` is how jobs share data. It has one writer (a second is an error): every
// reader sees what the writer's last save committed, and a restart drops what the writer stored
// since. A store waits for the save, which commits it; where it can't, as when the writer reads
// the `var` after storing to it, the writer works on a copy of its own. A `requires` can't read one. A `var` may be a
// record, as `descent` is, a `vec` or an `Option`, and starts at its first value.
//
// Here `GUIDANCE` brings the altitude down in four steps of `descent.rate`, one every 12 cs, and
// `DISPLAY`, at a lower priority, polls it every 4 cs until it reaches 1100. The last reading is below the
// low-altitude limit, so `DISPLAY`'s check raises 01406, and the job goes on to report it.
//
// `moonshot report examples/jobs.moon` shows each job's part of erasable: its workspaces, its
// scheduler words (resume word, save-pending word, restart count, slot, and the words its requests
// take), and its working copies:
//
//     Checks remaining: 2 (1 removed)
//       examples/jobs.moon:59:5 in advise: check in `check(h >= 1200, alarm: ALM_LOW_ALTITUDE)` (alarm 01406)
//         range analysis can't prove the condition holds
//       examples/jobs.moon:69:39 in GUIDANCE.descend: overflow in `d.altitude + d.rate` (alarm 03001)
//         it can be -32766..32766, and `int` holds -16383..16383
//     Returns: 1 state with exits; a `goto … then` saves only its site, 1 word
//       wait:
//         examples/jobs.moon:71:13 in GUIDANCE.descend, reads `step` in place
//         examples/jobs.moon:86:13 in DISPLAY.show
//     Erasable: 77 of 595 words, 96 before overlay (−20%): 33 in workspaces, 40 for the scheduler, 2 for vars and their working copies, 2 for tests
//       MAIN: 10 words: 0 in workspaces, 10 for the scheduler, 0 for working copies
//       DSKY: 20 words: 11 in workspaces (states 6 of 6, subs 6 of 22), 9 for the scheduler, 0 for working copies
//       GUIDANCE: 21 words: 12 in workspaces (states 12 of 13), 9 for the scheduler, 0 for working copies
//       DISPLAY: 19 words: 10 in workspaces (states 10 of 10, subs 1 of 1), 9 for the scheduler, 0 for working copies
//     Fixed: 507 of 27972 words of code, in 1 bank (05 507); 36 in bank 03 for the tables (102 left), 38 in bank 02 (25 left)
//       bank 05: 507 of 1023: the fresh start 4, MAIN 58 (2 states), DSKY 176 (2 states, 7 subs), GUIDANCE 134 (4 states), DISPLAY 113 (4 states, 1 sub), constants 9, CADRs 13
//
// The examples test checks this report is still what the compiler says.

const ALM_LOW_ALTITUDE: int = 0o1406;

// The lander's descent, which GUIDANCE writes: a record, which starts at its first value.
type Descent = { altitude: int, rate: int };
var descent: Descent = Descent { altitude: 1500, rate: -100 };

// The low-altitude advisory: an alarm, which the job's `on_error` decides about.
sub advise(h: int) {
    check(h >= 1200, alarm: ALM_LOW_ALTITUDE);
}

job GUIDANCE (priority: 25) {
    state start () {
        goto descend(step: 1);
    }

    state descend (step: int) {
        let d = descent;
        descent = Descent { altitude: d.altitude + d.rate, rate: d.rate };
        if step < 4 {
            goto wait(for: 12cs) then goto descend(step: step + 1);
        }
        $tests::set_raw(slot: 1, value: step);
        done;
    }
}

job DISPLAY (priority: 10, on_error: OnError::Continue) {
    state start () {
        goto show;
    }

    state show () {
        let h = descent.altitude;
        if h > 1100 {
            goto wait(for: 4cs) then goto show;
        }
        advise(h: h);
        $tests::set_raw(slot: 0, value: h);
        done;
    }
}

state main () {
    $core::start(GUIDANCE);
    $core::start(DISPLAY);
    done;
}
