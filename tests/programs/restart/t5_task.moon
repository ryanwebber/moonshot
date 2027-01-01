// A T5 task stays armed across a restart, and T5RUPT comes back to run it: DAP counts two runs
// and disarms itself, whatever restarts come. Its stores are staged, so a restart in a run drops
// them and its rerun, at the next T5RUPT, counts from the same `runs`; a restart after the save
// that disarms it leaves it unarmed, so it never counts a third. A restart while MAIN sleeps
// keeps DAP's armed word, and only T5RUPT, not the T3 list, runs it.
// restart-at: DAP.run.entry, hit 1    # due, not yet counted
// restart-at: DAP.run.body, hit 1    # counted, not yet saved
// restart-at: DAP.run.save, hit 1, after 4 cycles    # mid end save
// restart-at: DAP.run.save, hit 2, after 12 cycles    # mid the save that disarms it
// restart-at: wait.entry, hit 1, after 200 cycles    # armed, MAIN asleep

type Runs = int in 0 .. 10;

var runs: Runs = 0;  // DAP's

task DAP (every: 10cs, timer: Timer::T5) {
    sub run() {
        runs = saturate((runs + 1) as Runs);
        if runs == 2 {
            $core::disarm(DAP);
        }
    }
}

state main () {
    $core::arm(DAP, at: $clock::now());
    goto wait(for: 35cs) then goto check;
}

state check () {
    $tests::set_raw(slot: 0, value: runs as int);
    if runs != 2 {
        goto $tests::fail(code: 1);
    }
    goto $tests::pass;
}
