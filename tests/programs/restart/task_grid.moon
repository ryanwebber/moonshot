// A periodic task keeps its grid across a restart: it's due every 4 cs from when MAIN arms it,
// and each run checks it isn't early, or as late as a period, which a lost run would be. T3
// counts whole centiseconds, and the clock reads in them, so a run on time reads up to 2 cs past
// its due; a restart just before it adds one more. The first run is due as soon as it's armed, so
// a restart before it delays it by the whole outage, however long that is. MAIN measures the
// outage with a wait of its own: it sleeps 2 cs from the arm, and a restart in the meantime
// wakes it at the outage's end. Its wake comes after TICK's first run (TICK is due first), so
// the first run is late by at most 2 cs or the outage, whichever is longer; a lost one comes a
// period on, after MAIN's wake. A restart mid-run reruns that run from its staged stores, so it
// counts once; a restart between runs relinks it at the due it had. Its third run disarms it,
// so MAIN, waiting well past that, sees three runs.
// restart-at: wait.entry, hit 1, after 20 cycles    # MAIN asleep, TICK not yet run: the outage delays both
// restart-at: TICK.run.entry, hit 1    # the first run, due, nothing stored
// restart-at: TICK.run.entry, hit 2    # due, nothing stored
// restart-at: TICK.run.body, hit 2    # counted, not yet saved
// restart-at: TICK.run.save, hit 2, after 4 cycles    # mid end save, the next due not yet set
// restart-at: TICK.run.save, hit 3, after 4 cycles    # mid the save that disarms it
// restart-at: wait.entry, hit 2, after 1500 cycles    # between runs, MAIN asleep

type Runs = int in 0 .. 10;

var t0: time = 0cs;   // MAIN's
var runs: Runs = 0;   // TICK's
var next: time = 0cs; // TICK's: when its next run is due
var off: Runs = 0;    // TICK's: runs off the grid

task TICK(every: 4cs) {
    sub run() {
        var due = next;
        if runs == 0 {
            due = t0;
        }
        let now = $clock::now();
        if now < due or (runs != 0 and now >= due + 4cs) {
            off = saturate((off + 1) as Runs);
        }
        next = due + 4cs;
        runs = saturate((runs + 1) as Runs);
        if runs == 3 {
            $core::disarm(TICK);
        }
    }
}

state main () {
    let now = $clock::now();
    t0 = now;
    $core::arm(TICK, at: now);
    goto wait(for: 2cs) then goto woken;
}

// The first run's bound: MAIN's wake, 2 cs on or the outage's end.
state woken () {
    if runs == 0 {
        goto $tests::fail(code: 3);
    }
    goto wait(for: 10cs) then goto check;
}

state check () {
    if off != 0 {
        goto $tests::fail(code: 1);
    }
    if runs != 3 {
        goto $tests::fail(code: 2);
    }
    goto $tests::pass;
}
