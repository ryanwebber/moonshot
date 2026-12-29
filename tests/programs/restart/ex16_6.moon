// semantics.md 16.6, Testing restarts, in its phase-3 form. Phase 3 has one implicit job and no
// shared data, so against 16.6 this:
//   - drops `shared ticks_seen: int = 0;` and carries the count in a parameter of the state,
//     `seen`, given by the `goto`. It's transactional the same way (rule 3): a restart runs the
//     body again from the parameters, throwing away its count until the `goto` saves it, so
//     without rule 3 the test still reads 11.
//   - drops `job t { priority: 10, start: countdown(remaining: 10, seen: 0), on_error: restart }`,
//     and adds the state `main` that starts the job instead: `goto countdown(remaining: 10,
//     seen: 0)`. Its error policy is the test default, abort.
// Phases 4 (jobs, shared data) and 7 (`on_error: restart`) restore the rest line for line.
// (This is the countdown the sweep is shown to catch a broken save with: programs.rs.)
// expect: ASSRTVAL = 10
// restart-at: wait.entry, hit 3, after 200 cycles    # waiting the third time: the wait is re-armed
// restart-at: countdown.body,  hit 5    # the fifth goto's arguments worked out, not yet saved
// restart-at: countdown.save,  hit 7    # at the start of the sixth goto's save
// The rest aren't 16.6's: a GOJAM at each other kind of point, and inside the waits and saves.
// restart-at: T3WAKE, hit 4    # the wake is due, the job not run
// restart-at: countdown.save, hit 7, after 5 cycles    # remaining copied, seen not yet
// restart-at: countdown.entry, hit 1
// restart-at: main.body, hit 1

state main () {
    goto countdown(remaining: 10, seen: 0);
}

state countdown (remaining: int, seen: int) {
    let ticks_seen = seen + 1;                 // transactional (rule 3): saved only by the goto
    if remaining <= 0 {
        $tests::exit_with(value: ticks_seen - 1);
        done;
    }
    goto wait(for: 10ms) then goto countdown(remaining: remaining - 1, seen: ticks_seen);
}
