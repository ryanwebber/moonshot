// A task can't use the interpreter, which is the interrupted job's: there a `vec<dp>` sum or
// difference runs in basic code, a component at a time. It gives what `VAD` and `VSU` give in a
// job, overflow too: the same values, and a component that overflows fails 03001 in each and,
// under continue, is wrapped the same way (1.25 at B0 leaves 0.25). The task's results are in
// TESTW0-7 and the job's in TESTW8-15.
// expect-alarm: 03001 03001
// expect: TESTW0 = 4096
// expect: TESTW2 = 8192
// expect: TESTW4 = -12288
// expect: TESTW6 = -4096
// expect: TESTW8 = 4096
// expect: TESTW10 = 8192
// expect: TESTW12 = -12288
// expect: TESTW14 = -4096
task SUMS (on_error: OnError::Continue) {
    sub run() {
        let a: vec<dp<B0>> = [0.75, 0.25, -0.5];
        let b: vec<dp<B0>> = [0.5, 0.25, -0.25];
        let sum = a + b;
        let difference = a - b;
        $tests::set_raw(slot: 0, value: sum[0]);
        $tests::set_raw(slot: 2, value: sum[1]);
        $tests::set_raw(slot: 4, value: sum[2]);
        $tests::set_raw(slot: 6, value: difference[2]);
    }
}

job SAME (priority: 10, on_error: OnError::Continue) {
    state start () {
        let a: vec<dp<B0>> = [0.75, 0.25, -0.5];
        let b: vec<dp<B0>> = [0.5, 0.25, -0.25];
        let sum = a + b;
        let difference = a - b;
        $tests::set_raw(slot: 8, value: sum[0]);
        $tests::set_raw(slot: 10, value: sum[1]);
        $tests::set_raw(slot: 12, value: sum[2]);
        $tests::set_raw(slot: 14, value: difference[2]);
        done;
    }
}

state main () {
    $task::schedule_at(which: SUMS, time: $clock::now());
    $core::start(SAME);
    goto wait(for: 3cs) then goto finish;
}

state finish () {
    done;
}
