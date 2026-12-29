// `$task::schedule_at` moves a one-shot task. A periodic task is armed once to start it and
// disarmed to stop it; the scheduler re-arms it on its grid, which a second arming would move.
// expect-error: error[E0908]: `TICK` is periodic, so the scheduler arms it itself
task TICK(every: 10cs) {
    sub run() {}
}

state main () {
    $task::schedule_at(which: TICK, time: $clock::now() + 5cs);
    done;
}
