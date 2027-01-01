// Tasks: short pieces of code the timer runs, between jobs' instructions, when they're due.
//
// `task NAME (every: p) { sub run() { … } }` declares a periodic task, and without `every` it's
// one-shot. Its block holds subs, and T3RUPT calls its `sub run()`, which takes nothing and
// returns nothing. A task has no states: it can't wait or `goto`, and it can't commit an action,
// since a restart in it runs `run` again from the top. Its stores are staged, like a job's, and
// its end commits them, so a restart before that drops them and its rerun starts from the same
// values.
//
// A job arms one: `$core::arm(T, at: t)` makes it due at `t`, and `$core::disarm(T)` takes that
// back, both with the job's next save. A periodic task stays on its grid, `t` and then every `p`
// on from it, until it's disarmed; a one-shot one runs once and is disarmed by its end.
// `$task::schedule_at(which: T, time: t)` (re)schedules a one-shot task. A task is a writer of its
// own: the module-level `var`s it stores to are its, and jobs only read them. A `var` can be a
// record, `vec` or `Option`, with a first value built of literals and `const`s, but one a task
// writes is at most two words (E0919 otherwise), which a job reads with one `DCA`: no interrupt
// comes between its words, so the job never sees half of a task's end.
//
// Here `SAMPLE` counts every 8 cs into `samples`, from when `main` arms it, and disarms itself at
// 5. `MARK`, scheduled 20 cs on, notes the count in `mark` when it runs: `Some(3)`, for the runs
// due at 0, 8 and 16 cs, since the timer runs whatever is due in order of due time, however late it runs them.
// `main` waits until both are done, and checks.
//
// `@budget(13ms)` before `SAMPLE`'s `run` claims each run's WCET is at most 13 ms, and the build
// fails (E1002) if it isn't. A run's WCET counts the runtime's calls too, at this program's sizes:
// `TASKNEXT` putting the task back on its grid and `TASKAT` arming its timer are most of `SAMPLE`'s
// 1092 mct, against the 1109 its budget allows. `moonshot report` lists each task's WCET.
//
// `moonshot report examples/tasks.moon` shows the tasks' part of erasable on one line, since they
// share one interrupt context: one workspace for the code they reach, whichever task reaches it,
// beside each one's scheduler words (its timer entry and the words its requests take) and the
// working copies of the `var`s they write.
//
//     Checks remaining: 2 (0 removed)
//       examples/tasks.moon:59:29 in SAMPLE.run: overflow in `samples + 1` (alarm 03001)
//         it can be -16382..16384, and `int` holds -16383..16383
//       examples/tasks.moon:75:43 in main: overflow in `now + 20cs` (alarm 03001)
//         it can be 20..268435475, and `dp<B28>` holds -268435455..268435455
//     Returns: 1 state with exits; a `goto … then` saves only its site, 1 word
//       wait:
//         examples/tasks.moon:76:5 in main
//     Erasable: 72 of 592 words, 97 before overlay (−26%): 26 in workspaces, 38 for the scheduler, 4 for vars and their working copies, 4 for tests
//       MAIN: 26 words: 11 in workspaces (states 11 of 15, subs 2 of 2), 15 for the scheduler, 0 for working copies
//       DSKY: 20 words: 11 in workspaces (states 6 of 6, subs 6 of 22), 9 for the scheduler, 0 for working copies
//       tasks (SAMPLE, MARK): 16 words: 4 in workspaces (runs 4 of 6), 11 for the scheduler, 1 for working copies
//     Fixed: 552 of 27966 words of code, in 1 bank (05 552); 32 in bank 03 for the tables (123 left), 38 in bank 02 (19 left)
//       bank 05: 552 of 1023: the fresh start 6, MAIN 264 (5 states, 1 sub), DSKY 176 (2 states, 7 subs), the tasks 81 (2 states), constants 15, CADRs 10
//
// The examples test checks this report is still what the compiler says.

type Count = int in 0 .. 100;

var samples: Count = 0;     // SAMPLE's
var mark: Option<Count> = None;    // MARK's: `None` until it runs

task SAMPLE (every: 8cs) {
    @budget(13ms)
    sub run() {
        samples = saturate((samples + 1) as Count);
        if samples == 5 {
            $core::disarm(SAMPLE);
        }
    }
}

task MARK {
    sub run() {
        mark = Some(samples);
    }
}

state main () {
    let now = $clock::now();
    $core::arm(SAMPLE, at: now);
    $task::schedule_at(which: MARK, time: now + 20cs);
    goto wait(for: 40cs) then goto check;
}

state check () {
    let n = samples;
    $tests::set_raw(slot: 0, value: n as int);
    match mark {
        Some(m) => {
            $tests::set_raw(slot: 1, value: m as int);
            if n == 5 and m == 3 {
                goto $tests::pass;
            }
        }
        None => {}
    }
    goto $tests::fail(code: 1);
}
