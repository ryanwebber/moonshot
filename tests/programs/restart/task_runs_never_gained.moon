// A restart can lose a periodic task's run but never gain one: the end save publishes the count
// with the entry's next due time, so a run redone after a restart is one whose save didn't land.
// TICK runs every 2 cs from t0, so after `elapsed` it has run at most elapsed / 2 cs + 1 times.
// expect: TESTW0 = 1
// restart-at: TICK.run.save, hit 3
// restart-at: TICK.run.body, hit 5
// expect-timing: E1008
type Count = int in 0 .. 200;

var runs: Count = 0;     // TICK's

task TICK (every: 2cs) {
    sub run() {
        runs = saturate((runs + 1) as Count);
    }
}

state main () {
    let t0: time = $clock::now();
    $core::arm(TICK, at: t0);
    goto wait(for: 10cs) then goto check(t0: t0);
}

state check (t0: time) {
    let n = runs;
    let elapsed = $clock::now() - t0;
    $core::disarm(TICK);
    if (((n - 1) * 2cs) as time) > elapsed {
        goto $tests::fail(code: 1);
    }
    $tests::set_raw(slot: 0, value: 1);
    $tests::set_raw(slot: 1, value: n);
    done;
}
