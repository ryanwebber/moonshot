// Changing program (proposal jobs-and-scheduler, sections 1.4 and 3.2), built from the `$core::`
// intrinsic, whose request takes effect at the caller's next save.

// Select `next`: the save stops what `next` doesn't list and starts what it does, and a job or
// task in both goes on. The caller's own job ends, and starts again from its `start` if `next`
// lists it.
state select (next: Program) {
    $core::select(next);
    done;
}
