// A failed check in a task follows the task's `on_error`, not the job's it interrupted: under
// `OnError::Abort`, the default, it aborts the task, though `WATCH`, which it interrupts, would
// carry on. The abort ends the failing root only, here with nothing to select, so nothing after
// the check runs in the task, and `WATCH`, in no program, goes on to the end.
// expect-alarm: 05001
// expect: TESTW0 = 0
// expect: TESTW1 = 2
task CHECK {
    sub run() {
        let a: int = 3;
        check(a > 4, alarm: 0o5001);
        $tests::set_raw(slot: 0, value: 1);
    }
}

job WATCH (priority: 10, on_error: OnError::Continue) {
    state start () {
        $task::schedule_at(which: CHECK, time: $clock::now());
        goto wait(for: 3cs) then goto finish;
    }

    state finish () {
        $tests::set_raw(slot: 1, value: 2);
        done;
    }
}

state main () {
    $core::start(WATCH);
    done;
}
