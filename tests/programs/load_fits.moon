// A program within its load limit: a task every 10 cs and a job that polls every 5 cs, with the
// DSKY, come to under 97%. POLL passes on its fifth wake.
// expect: TESTW0 = 5
type Count = int in 0 .. 5;

var ticks: Count = 0;    // TICK's

task TICK (every: 10cs) {
    sub run () {
        ticks = saturate((ticks + 1) as Count);
    }
}

job POLL(priority: 12) {
    state start () {
        goto wait(for: 5cs) then goto look(n: 1);
    }

    state look (n: Count) {
        $tests::set_raw(slot: 0, value: n);
        if n == 5 {
            $core::disarm(TICK);
            goto $tests::pass;
        }
        goto wait(for: 5cs) then goto look(n: saturate((n + 1) as Count));
    }
}

program P1(number: 1, load_limit: 97) { TICK, POLL }

state main () {
    $core::arm(TICK, at: $clock::now());
    goto $program::select(next: P1);
}
