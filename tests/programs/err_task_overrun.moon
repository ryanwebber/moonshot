// A task's run must end within its `every` of its due tick: FAST is due every 5 cs, and SLOW's
// long run, due at the same tick, can run first.
// expect-error: 4:1 error[E1008]: task FAST's response is over its every of 5 cs by at least 1365 mct
task FAST (every: 5cs) {
    sub run () {
        $tests::set_raw(slot: 0, value: 1);
    }
}

task SLOW (every: 50cs) {
    sub run () {
        for i in 1..100 {
            $tests::set_raw(slot: 1, value: i);
        }
    }
}

program P1(number: 1) { FAST, SLOW }

state main () {
    $core::arm(FAST, at: $clock::now());
    $core::arm(SLOW, at: $clock::now());
    goto $program::select(next: P1);
}
