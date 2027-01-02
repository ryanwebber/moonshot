// T5RUPT runs its tasks one a slot, in a round each `every` (semantics.md 8.2): a T5 task has an
// `every`, the T5 tasks share one, and there are no more of them than it has centiseconds.
// LOOSE has none, SLOW's isn't A's, and C is a third in A's 2 cs.
// expect-error: 7:20 error[E0924]: `LOOSE` is on T5 with no `every`
// expect-error: 15:19 error[E0924]: `SLOW` is on T5 every 4cs, but `A` every 2cs
// expect-error: 23:28 error[E0924]: `C` is task 3 on T5, over one a centisecond of its 2cs
task LOOSE (timer: Timer::T5) {
    sub run () { $tests::set_raw(slot: 0, value: 1); }
}

task A (every: 2cs, timer: Timer::T5) {
    sub run () { $tests::set_raw(slot: 1, value: 1); }
}

task SLOW (every: 4cs, timer: Timer::T5) {
    sub run () { $tests::set_raw(slot: 2, value: 1); }
}

task B (every: 2cs, timer: Timer::T5) {
    sub run () { $tests::set_raw(slot: 3, value: 1); }
}

task C (every: 2cs, timer: Timer::T5) {
    sub run () { $tests::set_raw(slot: 4, value: 1); }
}

state main () {
    $core::arm(LOOSE, at: $clock::now());
    $core::arm(A, at: $clock::now());
    $core::arm(SLOW, at: $clock::now());
    $core::arm(B, at: $clock::now());
    $core::arm(C, at: $clock::now());
    done;
}
