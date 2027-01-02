// A task armed for a time already past is armed for now: a periodic one's grid starts there, so
// its runs don't catch up the periods before it, one at a time in T3RUPT, which would hold the
// interrupt past rupt lock. Here a 1 cs task armed 300 s back runs as if armed at now. (`TASKNEXT`
// also gives up catching up after 4 periods, for a restart's outage, so either keeps this green;
// with neither, the program restarts in T3RUPT until it aborts.) A run takes about half of each cs
// here, so MAIN wakes from its wait a few cs late (T4RUPT is blanking the DSKY too, one row every
// 20 ms after the fresh start), and sees 12 runs, 14 spread over the banks; allow 15.
// expect: TESTW0 = 1
// expect-timing: E1006 E1011
type Count = int in 0 .. 100;

var runs: Count = 0;     // TICK's

task TICK (every: 1cs) {
    sub run() {
        runs = saturate((runs + 1) as Count);
    }
}

state main () {
    $core::arm(TICK, at: $clock::now() - 30000cs);
    goto wait(for: 6cs) then goto check;
}

state check () {
    let n = runs;
    $core::disarm(TICK);
    if n < 4 or n > 15 {
        goto $tests::fail(code: 1);
    }
    $tests::set_raw(slot: 0, value: 1);
    done;
}
