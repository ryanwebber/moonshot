// T5RUPT runs one task every period (semantics.md 8.2): a T5 task has an `every`, and a build
// has at most one. LOOSE has none, and DAP is a second.
// expect-error: 5:20 error[E0924]: `LOOSE` is on T5 with no `every`
// expect-error: 9:31 error[E0924]: `DAP` is a second task on T5
task LOOSE (timer: Timer::T5) {
    sub run () { $tests::set_raw(slot: 0, value: 1); }
}

task DAP (every: 10cs, timer: Timer::T5) {
    sub run () { $tests::set_raw(slot: 1, value: 1); }
}

state main () {
    $core::arm(LOOSE, at: $clock::now());
    $core::arm(DAP, at: $clock::now());
    done;
}
