// A T5 task runs at least every 10 cs: T5RUPT comes that often, which the Rupt Lock check
// counts on (semantics.md 8.2). SLOW's 20 cs is too long; `Timer::T3` runs it.
// expect-error: 4:19 error[E0924]: `SLOW` is on T5 every 20cs, over T5's 10cs
task SLOW (every: 20cs, timer: Timer::T5) {
    sub run () { $tests::set_raw(slot: 0, value: 1); }
}

state main () {
    $core::arm(SLOW, at: $clock::now());
    done;
}
