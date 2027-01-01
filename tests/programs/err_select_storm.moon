// A task that selects more often than a select's walk can end (load.md 5.5): a select that lands
// mid-walk starts the walk again, so CHANJOB would never dispatch a job. The walk is its steps, a
// row each, with the interrupts that come while they run, PICK's own among them.
// select_task_every.moon is the same with PICK every 12 cs, which compiles and runs.
// expect-error: 6:1 error[E1005]: task PICK can select again before its select's walk ends: it can run 2 times in a walk of 12354 mct
task PICK (every: 11cs) {
    sub run () {
        $core::select(P1);
    }
}

job SHOW(priority: 10) {
    state start () {
        goto $tests::pass;
    }
}

program P1(number: 1) { SHOW }

state main () {
    $core::arm(PICK, at: $clock::now() + 1cs);
    done;
}
