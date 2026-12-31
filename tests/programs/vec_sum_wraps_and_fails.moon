// A `vec<dp>` sum or difference runs on the interpreter (`VAD`, `VSU`). It overflows when a
// component's does: the check fails 03001, and under continue that component is what `VAD` left,
// the exact sum less one (here 1.25 at B0 leaves 0.25, and -1.25 leaves -0.25); the others are exact.
// expect-alarm: 03001 03001
// expect: TESTW0 = 4096
// expect: TESTW1 = 0
// expect: TESTW2 = -4096
// expect: TESTW3 = 0
job TEST (priority: 10, on_error: OnError::Continue) {
    state start () {
        let a: vec<dp<B0>> = [0.75, 0.25, -0.5];
        let b: vec<dp<B0>> = [0.5, 0.25, -0.25];
        let sum = a + b;
        if sum[1] != 0.5 or sum[2] != -0.75 { alarm(0o1); }
        $tests::set_raw(slot: 0, value: sum[0]);
        let difference = -a - b;
        if difference[1] != -0.5 or difference[2] != 0.75 { alarm(0o2); }
        $tests::set_raw(slot: 2, value: difference[0]);
        done;
    }
}

state main () {
    $core::start(TEST);
    done;
}
