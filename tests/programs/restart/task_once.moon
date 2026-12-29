// A one-shot task scheduled from a job runs once, and a restart doesn't make it run twice. Its
// stores are staged until its end save, so a restart before that drops them and its rerun counts
// from the same `runs`; the end save disarms it, so a restart after that leaves it unarmed.
// restart-at: STAMP.run.entry, hit 1    # due, not yet counted
// restart-at: STAMP.run.body, hit 1    # counted, not yet saved
// restart-at: STAMP.run.save, hit 1, after 4 cycles    # mid end save
// restart-at: STAMP.run.save, hit 1, after 12 cycles
// restart-at: wait.entry, hit 1, after 200 cycles    # armed, MAIN asleep

type Runs = int in 0 .. 10;

var runs: Runs = 0;  // STAMP's

task STAMP {
    sub run() {
        runs = saturate((runs + 1) as Runs);
    }
}

state main () {
    $task::schedule_at(which: STAMP, time: $clock::now() + 1cs);
    goto wait(for: 4cs) then goto check;
}

state check () {
    if runs != 1 {
        goto $tests::fail(code: 1);
    }
    goto $tests::pass;
}
