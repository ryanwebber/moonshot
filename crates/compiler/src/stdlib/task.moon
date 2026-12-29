// What a program does with tasks (proposal jobs-and-scheduler, section 1.4), built from the
// `$core::` intrinsics, whose requests take effect at the caller's next save.

// Run `which` once at `time`. Scheduling it again before it runs moves it: the last one wins.
// The scheduler re-arms a periodic task on its grid, so naming one here is an error (E0908).
sub schedule_at(which: Task, time: time) {
    $core::disarm(which);
    $core::arm(which, at: time);
}
