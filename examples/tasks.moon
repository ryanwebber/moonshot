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
// own: the module-level `var`s it stores to are its, and jobs only read them.
//
// Here `SAMPLE` counts every 2 cs into `samples`, from when `main` arms it, and disarms itself at
// 5. `MARK`, scheduled 5 cs on, notes the count when it runs: 3, for the runs due at 0, 2 and
// 4 cs, since the timer runs whatever is due in order of due time, however late it runs them.
// `main` waits until both are done, and checks.
//
// `moonshot report examples/tasks.moon` shows the tasks' part of erasable on one line, since they
// share one interrupt context: one workspace for the code they reach, whichever task reaches it,
// beside each one's scheduler words (its timer entry and the words its requests take) and the
// working copies of the `var`s they write.
//
//     Checks remaining: 2 (0 removed)
//       examples/tasks.moon:48:29 in SAMPLE.run: overflow in `samples + 1` (alarm 03001)
//         it can be -16382..16384, and `int` holds -16383..16383
//       examples/tasks.moon:64:43 in main: overflow in `now + 5cs` (alarm 03001)
//         it can be 5..268435460, and `dp<B28>` holds -268435455..268435455
//     Returns: 1 state with exits; a `goto … then` saves only its site, 1 word
//       wait:
//         examples/tasks.moon:65:5 in main
//     Erasable: 83 of 626 words: 23 in workspaces, 37 for the scheduler, 4 for vars and their working copies, 19 for tests
//       MAIN: 43 words: 18 in workspaces, 25 for the scheduler, 0 for working copies
//       tasks (SAMPLE, MARK): 18 words: 5 in workspaces, 11 for the scheduler, 2 for working copies
//     Fixed: 510 of 29058 words of code, in 1 bank (05 510); 21 in bank 03 for the tables, 38 in bank 02
//
// The examples test checks this report is still what the compiler says.

type Count = int in 0 .. 100;

var samples: Count = 0;     // SAMPLE's
var at_mark: Count = 0;     // MARK's

task SAMPLE (every: 2cs) {
    sub run() {
        samples = saturate((samples + 1) as Count);
        if samples == 5 {
            $core::disarm(SAMPLE);
        }
    }
}

task MARK {
    sub run() {
        at_mark = samples;
    }
}

state main () {
    let now = $clock::now();
    $core::arm(SAMPLE, at: now);
    $task::schedule_at(which: MARK, time: now + 5cs);
    goto wait(for: 12cs) then goto check;
}

state check () {
    let n = samples;
    $tests::set_raw(slot: 0, value: n as int);
    $tests::set_raw(slot: 1, value: at_mark as int);
    if n != 5 or at_mark != 3 {
        goto $tests::fail(code: 1);
    }
    goto $tests::pass;
}
