// A save applies its disarms before its arms, so a disarm written after an arm of the same task,
// before the same save, would leave the task armed. Disarm then arm, as `$task::schedule_at` does,
// is the order the save runs.
// expect-error: error[E0910]
task BEEP {
    sub run () {}
}

sub cancel (which: Task) {
    $core::disarm(which);
}

state main () {
    $task::schedule_at(which: BEEP, time: $clock::now() + 10cs);
    $task::schedule_at(which: BEEP, time: $clock::now() + 20cs);
    cancel(which: BEEP);
    done;
}
