// A failed check in a task follows the task's `on_error`, not the job's it interrupted: under
// `OnError::Continue` it records its code and the task goes on after it, while `MAIN`, which
// would abort, carries on too.
// expect-alarm: 05001
// expect: TESTW0 = 1
// expect: TESTW1 = 2
task CHECK (on_error: OnError::Continue) {
    sub run() {
        let a: int = 3;
        check(a > 4, alarm: 0o5001);
        $tests::set_raw(slot: 0, value: 1);
    }
}

state main () {
    $task::schedule_at(which: CHECK, time: $clock::now());
    goto wait(for: 3cs) then goto finish;
}

state finish () {
    $tests::set_raw(slot: 1, value: 2);
    done;
}
