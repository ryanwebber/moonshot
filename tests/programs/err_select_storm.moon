// A task that selects more often than a select's walk can end (load.md 5.5): a select that lands
// mid-walk starts the walk again, so CHANJOB would never dispatch a job. The walk is its steps, a
// row each, with the interrupts that come while they run, PICK's own among them. A select every
// 5 cs is also more than the CPU has, so P1's load is over too (E1006), and P00's, with the DSKY
// job's PROG for each select.
// select_task_every.moon is the same with PICK every 16 cs, which compiles and runs.
// expect-error: 10:1 error[E1005]: task PICK can select again before its select's walk ends: it can run 2 times in a walk of 7600 mct
// expect-error: 22:1 error[E1006]: program P1's load is 145.4%, over its load_limit of 100% by 45.4%
// expect-error: error[E1006]: program P00's load is 132.5%, over its load_limit of 100% by 32.5%
task PICK (every: 5cs) {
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
