// Two tasks in programs that never run together both store to `ticks`: TICK in P1, TOCK in P2.
// The select disarms TICK and arms TOCK, which counts on from what TICK's last run committed.
type Ticks = int in 0 .. 100;

var ticks: Ticks = 0;    // TICK's in P1, TOCK's in P2

task TICK (every: 10cs) {
    sub run() {
        ticks = saturate((ticks + 1) as Ticks);
    }
}

task TOCK (every: 10cs) {
    sub run() {
        ticks = saturate((ticks + 10) as Ticks);
        if ticks >= 20 {
            $core::disarm(TOCK);
        }
    }
}

job SWITCH (priority: 10) {
    state start () {
        goto look(k: 0);
    }

    state look (k: int) {
        if ticks >= 3 {
            goto $program::select(next: P2);
        }
        if k < 20 {
            goto wait(for: 10cs) then goto look(k: k + 1);
        }
        goto $tests::fail(code: 1);
    }
}

job CHECK (priority: 5) {
    state start () {
        goto look(k: 0);
    }

    state look (k: int) {
        let t = ticks;
        if t >= 20 {
            // TICK ran 3 to 5 times before the select took (the DSKY job, showing PROG 01, can
            // hold SWITCH up past a tick), then TOCK twice: 10s on top.
            if t < 23 or t > 25 {
                goto $tests::fail(code: 2);
            }
            goto $tests::pass;
        }
        if k < 40 {
            goto wait(for: 11cs) then goto look(k: k + 1);
        }
        goto $tests::fail(code: 3);
    }
}

program P1 (number: 1) { TICK, SWITCH }

program P2 (number: 2) { TOCK }

state main () {
    $core::start(CHECK);
    goto $program::select(next: P1);
}
