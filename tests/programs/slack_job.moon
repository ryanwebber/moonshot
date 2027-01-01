// The strictly lowest job may go round its code without sleeping: it takes the slack, and no job
// is below it to starve. SLACK counts to 50 in a loop with no sleep while TICK, above it, polls
// every 10 cs.
// expect: TESTW0 = 50
type Count = int in 0 .. 50;

job TICK(priority: 12) {
    state start () {
        goto wait(for: 10cs) then goto start;
    }
}

job SLACK(priority: 5) {
    state start () {
        goto count(n: 1);
    }

    state count (n: Count) {
        $tests::set_raw(slot: 0, value: n);
        if n < 50 {
            goto count(n: saturate((n + 1) as Count));
        }
        $core::stop(TICK);
        goto $tests::pass;
    }
}

state main () {
    $core::start(TICK);
    $core::start(SLACK);
    done;
}
