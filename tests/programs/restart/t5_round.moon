// A T5 round goes on across a restart: A and B share T5's 4 cs, and each counts three runs
// and disarms itself, whatever restarts come. A restart keeps both armed, and T5 comes back to
// run the round from its next slot; a restart in a run drops its stores, so its rerun, a round
// later, counts from the same value.
// restart-at: A.run.body, hit 1    # counted, not yet saved
// restart-at: B.run.save, hit 1, after 4 cycles    # mid end save
// restart-at: B.run.entry, hit 2    # A ran this round, B not yet
// restart-at: wait.entry, hit 1, after 200 cycles    # both armed, MAIN asleep

type Runs = int in 0 .. 10;

var a: Runs = 0;  // A's
var b: Runs = 0;  // B's

task A (every: 4cs, timer: Timer::T5) {
    sub run() {
        a = saturate((a + 1) as Runs);
        if a == 3 {
            $core::disarm(A);
        }
    }
}

task B (every: 4cs, timer: Timer::T5) {
    sub run() {
        b = saturate((b + 1) as Runs);
        if b == 3 {
            $core::disarm(B);
        }
    }
}

state main () {
    $core::arm(A, at: $clock::now());
    goto arm_b;
}

state arm_b () {
    $core::arm(B, at: $clock::now());
    goto wait(for: 30cs) then goto check;
}

state check () {
    $tests::set_raw(slot: 0, value: a as int);
    $tests::set_raw(slot: 1, value: b as int);
    if a != 3 or b != 3 {
        goto $tests::fail(code: 1);
    }
    goto $tests::pass;
}
