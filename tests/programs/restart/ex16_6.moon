// semantics.md 16.6, Testing restarts, in its phase-3 form. Only MAIN runs, with no shared data,
// so against 16.6 this:
//   - drops `shared ticks_seen: int = 0;` and carries the count in a parameter of the state,
//     `seen`, given by the `goto`. It's transactional the same way (rule 3): a restart runs the
//     body again from the parameters, throwing away its count until the `goto` saves it, so
//     without rule 3 the test still reads 4.
//   - drops `job T(priority: 10, on_error: OnError::Restart) { … }`, and has `main`, which MAIN's
//     start goes to, do what T's `start` does: `goto countdown(remaining: 3, seen: 0)`. Its error
//     policy is MAIN's, abort.
//   - counts down from 3, not 10, so that the sweep, a run for every cycle, stays short. Three
//     ticks are a first, a middle and a last one: the others run the same code.
// Phase 4 step 2 (starting jobs, shared data, `OnError::Restart`) restores the rest line for line.
// (This is the countdown the sweep is shown to catch a broken save with: programs.rs.)
// expect: ASSRTVAL = 3
// restart-at: wait.entry, hit 2, after 200 cycles    # waiting the second time: the wait is re-armed
// restart-at: countdown.body,  hit 3    # the third goto's arguments worked out, not yet saved
// restart-at: countdown.save,  hit 3    # at the start of the second arm's save
// The rest aren't 16.6's: a GOJAM at each other kind of point, and inside the waits and saves.
// restart-at: T3WAKE, hit 2    # the wake is due, the job not run
// restart-at: countdown.save, hit 3, after 5 cycles    # remaining copied, seen not yet
// restart-at: countdown.entry, hit 1
// restart-at: main.body, hit 1
// expect-timing: E1006

state main () {
    goto countdown(remaining: 3, seen: 0);
}

state countdown (remaining: int, seen: int) {
    let ticks_seen = seen + 1;                 // transactional (rule 3): saved only by the goto
    if remaining <= 0 {
        $tests::exit_with(value: ticks_seen - 1);
        done;
    }
    goto wait(for: 10ms) then goto countdown(remaining: remaining - 1, seen: ticks_seen);
}
